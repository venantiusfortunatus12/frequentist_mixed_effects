import io
import json
import shutil
import subprocess
import tempfile
import zipfile
from pathlib import Path

import pandas as pd
import streamlit as st

st.set_page_config(page_title='Mixed Model Lab', layout='wide')
st.title('L1 Mixed Model Lab')
st.caption('Excel/CSV → R lmerTest + emmeans + ggplot2')


def split_names(text: str):
    return [x.strip() for x in text.split(',') if x.strip()]


def q(name: str) -> str:
    return f"`{name.replace('`', '')}`"


def validate_names(names, columns, label):
    missing = [x for x in names if x not in columns]
    if missing:
        st.error(f"{label}에서 엑셀 컬럼과 정확히 일치하지 않는 이름: {', '.join(missing)}")
        return False
    return True


def parse_interactions(text: str):
    terms = [t.strip() for t in text.split(';') if t.strip()]
    parsed = []
    for term in terms:
        vars_ = [v.strip() for v in term.split('*') if v.strip()]
        if len(vars_) < 2:
            raise ValueError(f"interaction은 A*B 형태로 입력: {term}")
        parsed.append(vars_)
    return parsed


def make_formula(y, fixed, interactions, random_group, random_intercept, random_slope, slope_vars):
    fixed_terms = [q(x) for x in fixed]
    for vars_ in interactions:
        fixed_terms.append('*'.join(q(x) for x in vars_))
    fixed_terms = list(dict.fromkeys(fixed_terms))
    rhs = ' + '.join(fixed_terms) if fixed_terms else '1'

    random_term = ''
    if random_group:
        if random_slope and slope_vars:
            slope = ' + '.join(q(x) for x in slope_vars)
            if random_intercept:
                random_term = f"(1 + {slope} | {q(random_group)})"
            else:
                random_term = f"(0 + {slope} | {q(random_group)})"
        elif random_intercept:
            random_term = f"(1 | {q(random_group)})"

    if random_term:
        rhs += ' + ' + random_term
    return f"{q(y)} ~ {rhs}"


def load_table(uploaded):
    raw = uploaded.getvalue()
    suffix = Path(uploaded.name).suffix.lower()
    if suffix in ['.xlsx', '.xls']:
        return pd.read_excel(io.BytesIO(raw))
    if suffix == '.csv':
        return pd.read_csv(io.BytesIO(raw))
    raise ValueError('xlsx, xls, csv만 지원함.')


def run_r_analysis(df, config):
    rscript = shutil.which('Rscript')
    if not rscript:
        raise RuntimeError('Rscript를 찾지 못했음. R 설치 또는 배포 환경의 packages.txt/Docker 설정을 확인해라.')

    project_dir = Path(__file__).resolve().parent
    analysis_r = project_dir / 'analysis.R'
    work = Path(tempfile.mkdtemp(prefix='l1mixed_'))
    data_path = work / 'data.csv'
    config_path = work / 'config.json'
    out_dir = work / 'output'
    out_dir.mkdir()

    df.to_csv(data_path, index=False)
    config['data_path'] = str(data_path)
    config['out_dir'] = str(out_dir)
    config_path.write_text(json.dumps(config, ensure_ascii=False), encoding='utf-8')

    proc = subprocess.run(
        [rscript, str(analysis_r), str(config_path)],
        capture_output=True,
        text=True,
        timeout=600,
    )
    if proc.returncode != 0:
        raise RuntimeError(proc.stderr or proc.stdout)

    zip_buffer = io.BytesIO()
    with zipfile.ZipFile(zip_buffer, 'w', zipfile.ZIP_DEFLATED) as zf:
        for p in out_dir.rglob('*'):
            if p.is_file():
                zf.write(p, p.relative_to(out_dir))
    zip_buffer.seek(0)
    return out_dir, proc.stdout, zip_buffer


uploaded = st.file_uploader('Excel 또는 CSV 업로드', type=['xlsx', 'xls', 'csv'])
if uploaded is None:
    st.info('데이터 파일을 올리면 변수명을 읽어서 분석 UI가 열림.')
    st.stop()

try:
    df = load_table(uploaded)
except Exception as e:
    st.error(f'파일 읽기 실패: {e}')
    st.stop()

columns = list(df.columns.astype(str))
st.success(f'{len(df):,}행 × {len(columns)}열 로드됨')
with st.expander('컬럼 / 데이터 미리보기', expanded=False):
    st.write(columns)
    st.dataframe(df.head(20), use_container_width=True)

left, right = st.columns(2)
with left:
    y = st.selectbox('종속변수 (Y)', columns)
    fixed_text = st.text_input('독립변수 / fixed effects (쉼표 구분)', placeholder='Stress, ProsodicPosition, SocialProfile')
    interaction_text = st.text_input('interaction (세미콜론으로 여러 개 구분)', placeholder='Stress*ProsodicPosition; Stress*SocialProfile', help='A*B는 A + B + A:B를 포함함.')
    factor_text = st.text_input('범주형으로 처리할 변수 (쉼표 구분)', placeholder='Stress, ProsodicPosition, SocialProfile, Speaker', help='숫자 코드(0/1 등)를 범주형으로 쓸 때 명시해라.')

with right:
    random_group = st.text_input('랜덤 효과 grouping 변수', placeholder='Speaker')
    random_intercept = st.checkbox('랜덤 인터셉트', value=True)
    random_slope = st.checkbox('랜덤 슬로프', value=False)
    slope_text = st.text_input('랜덤 슬로프 변수 (쉼표 구분)', placeholder='Stress', disabled=not random_slope)
    anova_type = st.selectbox('F-test ANOVA type', ['III', 'II', 'I'], index=0)
    ddf = st.selectbox('분모 자유도 방법', ['Satterthwaite', 'Kenward-Roger'], index=0)
    pairwise_adjust = st.selectbox('pairwise t-test 보정', ['tukey', 'holm', 'bonferroni', 'none'], index=0)

fixed = split_names(fixed_text)
factors = split_names(factor_text)
slope_vars = split_names(slope_text)
try:
    interactions = parse_interactions(interaction_text)
except Exception as e:
    st.error(str(e))
    interactions = []

interaction_vars = [x for term in interactions for x in term]
valid = True
valid &= validate_names([y], columns, '종속변수')
valid &= validate_names(fixed, columns, '독립변수')
valid &= validate_names(interaction_vars, columns, 'interaction')
valid &= validate_names(factors, columns, '범주형 변수')
if random_group:
    valid &= validate_names([random_group], columns, '랜덤 효과')
if random_slope:
    valid &= validate_names(slope_vars, columns, '랜덤 슬로프')

formula = make_formula(y, fixed, interactions, random_group.strip(), random_intercept, random_slope, slope_vars)
st.subheader('Acoustic preprocessing')

prep_enabled = st.checkbox('Acoustic cue 자동 전처리 사용', value=False)
prep_rules = []
norm_scope = 'Global'
prep_speaker = ''

if prep_enabled:
    st.caption('각 cue의 엑셀 컬럼명을 정확히 입력하고 변환 방식을 선택해라.')
    norm_scope = st.radio('Z-score 범위', ['Global', 'Speaker-wise'], horizontal=True)
    prep_speaker = st.text_input(
        'Speaker-wise normalization용 speaker 컬럼',
        value=random_group.strip() if random_group.strip() else '',
        disabled=(norm_scope != 'Speaker-wise'),
        placeholder='Speaker',
    )

    st.markdown('**Duration**')
    duration_cols = st.text_input('Duration column(s), 쉼표 구분', placeholder='Duration')
    duration_mode = st.selectbox('Duration transform', ['None', 'Z-score only', 'log + Z-score'], index=2)

    st.markdown('**Pitch / F0**')
    pitch_cols = st.text_input('Pitch/F0 column(s), 쉼표 구분', placeholder='F0')
    pitch_mode = st.selectbox('Pitch transform', ['None', 'Z-score only', 'Semitone + Z-score'], index=2)
    pitch_ref_hz = st.number_input('Semitone reference Hz', min_value=1.0, value=1.0, step=1.0)

    st.markdown('**Intensity**')
    intensity_cols = st.text_input('Intensity/dB column(s), 쉼표 구분', placeholder='Intensity')
    intensity_mode = st.selectbox('Intensity transform', ['None', 'Z-score only'], index=1)

    st.markdown('**Formants**')
    formant_cols = st.text_input('Formant column(s), 쉼표 구분', placeholder='F1, F2')
    formant_mode = st.selectbox('Formant transform', ['None', 'Lobanov'], index=1)

    for col in split_names(duration_cols):
        prep_rules.append({'column': col, 'kind': 'duration', 'mode': duration_mode})
    for col in split_names(pitch_cols):
        prep_rules.append({'column': col, 'kind': 'pitch', 'mode': pitch_mode, 'pitch_ref_hz': float(pitch_ref_hz)})
    for col in split_names(intensity_cols):
        prep_rules.append({'column': col, 'kind': 'intensity', 'mode': intensity_mode})
    for col in split_names(formant_cols):
        prep_rules.append({'column': col, 'kind': 'formant', 'mode': formant_mode})

    if prep_rules:
        preview_rows = []
        for rule in prep_rules:
            if 'Z-score' in rule['mode']:
                scope_show = norm_scope
            elif rule['mode'] == 'Lobanov':
                scope_show = 'Speaker-wise'
            else:
                scope_show = '-'
            preview_rows.append({'column': rule['column'], 'cue': rule['kind'], 'transform': rule['mode'], 'scope': scope_show})
        st.dataframe(pd.DataFrame(preview_rows), use_container_width=True)
        valid &= validate_names([x['column'] for x in prep_rules], columns, '전처리 변수')

    needs_speaker = (norm_scope == 'Speaker-wise') or any(x['mode'] == 'Lobanov' for x in prep_rules)
    if needs_speaker:
        if not prep_speaker:
            st.error('Speaker-wise 또는 Lobanov를 쓰려면 speaker 컬럼을 지정해야 함.')
            valid = False
        else:
            valid &= validate_names([prep_speaker], columns, '전처리 speaker')

st.subheader('분석 전 모델 수식')
st.code(formula, language='r')

if random_slope and not slope_vars:
    st.warning('랜덤 슬로프를 켰지만 slope 변수가 비어 있음.')
    valid = False
if not fixed and not interactions:
    st.warning('fixed effect가 없음. 최소 하나는 입력하는 걸 권장함.')

run = st.button('R로 분석 실행', type='primary', disabled=not valid)
if run:
    config = {
        'response': y,
        'formula': formula,
        'fixed_vars': fixed,
        'interaction_terms': interactions,
        'factor_vars': factors,
        'random_group': random_group.strip(),
        'anova_type': anova_type,
        'ddf': ddf,
        'pairwise_adjust': pairwise_adjust,
        'preprocess': {
            'enabled': prep_enabled,
            'scope': norm_scope,
            'speaker_col': prep_speaker,
            'rules': prep_rules,
        },
    }
    try:
        with st.spinner('R mixed model / emmeans / ggplot2 실행 중...'):
            out_dir, log, zip_buffer = run_r_analysis(df, config)
    except Exception as e:
        st.exception(e)
        st.stop()

    st.success('분석 완료')
    diagnostics_path = out_dir / 'model_diagnostics.txt'
    if diagnostics_path.exists():
        st.subheader('모델 진단')
        st.text(diagnostics_path.read_text(encoding='utf-8'))

    formula_path = out_dir / 'model_formula.txt'
    if formula_path.exists():
        st.subheader('실제로 적합한 모델')
        st.code(formula_path.read_text(encoding='utf-8'), language='r')

    tabs = st.tabs(['F-test', 't-test / coefficients', 'EMMs & pairwise', 'Plots', 'R output'])
    with tabs[0]:
        p = out_dir / 'anova_F_tests.csv'
        st.dataframe(pd.read_csv(p), use_container_width=True) if p.exists() else st.info('F-test 결과가 없음.')
    with tabs[1]:
        p = out_dir / 'fixed_effect_t_tests.csv'
        st.dataframe(pd.read_csv(p), use_container_width=True) if p.exists() else st.info('coefficient t-test 결과가 없음.')
    with tabs[2]:
        emm_files = sorted(out_dir.glob('emmeans_*.csv'))
        contrast_files = sorted(out_dir.glob('pairwise_*.csv'))
        if not emm_files and not contrast_files:
            st.info('EMM/pairwise 결과가 없음. 범주형 fixed effect를 확인해라.')
        for p in emm_files + contrast_files:
            st.markdown(f'**{p.stem}**')
            st.dataframe(pd.read_csv(p), use_container_width=True)
    with tabs[3]:
        plot_files = sorted(out_dir.glob('*.png'))
        if not plot_files:
            st.info('생성된 플롯이 없음.')
        for p in plot_files:
            st.markdown(f'**{p.stem}**')
            st.image(str(p), use_container_width=True)
    with tabs[4]:
        st.text(log[-12000:] if len(log) > 12000 else log)

    st.download_button('결과 전체 ZIP 다운로드', data=zip_buffer.getvalue(), file_name='l1_mixed_model_results.zip', mime='application/zip', use_container_width=True)
