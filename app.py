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
st.title('Mixed Model Lab')
st.caption('Excel/CSV → R lmerTest + emmeans + ggplot2')


def split_names(text: str):
    return [x.strip() for x in text.split(',') if x.strip()]


def q(name: str) -> str:
    return f"`{name.replace('`', '')}`"


def validate_names(names, columns, label):
    missing = [x for x in names if x not in columns]
    if missing:
        st.error(f"{label}: names that do not exactly match spreadsheet columns: {', '.join(missing)}")
        return False
    return True


def parse_interactions(text: str):
    terms = [t.strip() for t in text.split(';') if t.strip()]
    parsed = []
    for term in terms:
        vars_ = [v.strip() for v in term.split('*') if v.strip()]
        if len(vars_) < 2:
            raise ValueError(f"Enter interactions in A*B format: {term}")
        parsed.append(vars_)
    return parsed


def make_formula(y, fixed, interactions, random_groups, random_intercept, random_slope, slope_vars, slope_groups):
    fixed_terms = [q(x) for x in fixed]
    for vars_ in interactions:
        fixed_terms.append('*'.join(q(x) for x in vars_))
    fixed_terms = list(dict.fromkeys(fixed_terms))
    rhs = ' + '.join(fixed_terms) if fixed_terms else '1'

    random_terms = []
    slope = ' + '.join(q(x) for x in slope_vars)
    slope_group_set = set(slope_groups)

    for group in random_groups:
        use_slope = random_slope and bool(slope_vars) and group in slope_group_set
        if use_slope:
            if random_intercept:
                random_terms.append(f"(1 + {slope} | {q(group)})")
            else:
                random_terms.append(f"(0 + {slope} | {q(group)})")
        elif random_intercept:
            random_terms.append(f"(1 | {q(group)})")

    if random_terms:
        rhs += ' + ' + ' + '.join(random_terms)
    return f"{q(y)} ~ {rhs}"


def load_table(uploaded):
    raw = uploaded.getvalue()
    suffix = Path(uploaded.name).suffix.lower()
    if suffix in ['.xlsx', '.xls']:
        return pd.read_excel(io.BytesIO(raw))
    if suffix == '.csv':
        return pd.read_csv(io.BytesIO(raw))
    raise ValueError('Only xlsx, xls, and csv files are supported.')


def run_r_analysis(df, config):
    rscript = shutil.which('Rscript')
    if not rscript:
        raise RuntimeError('Rscript was not found. Install R or check packages.txt / Docker configuration in the deployment environment.')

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


uploaded = st.file_uploader('Upload Excel or CSV', type=['xlsx', 'xls', 'csv'])
if uploaded is None:
    st.info('Upload a data file to load column names and open the analysis interface.')
    st.stop()

try:
    df = load_table(uploaded)
except Exception as e:
    st.error(f'Failed to read file: {e}')
    st.stop()

columns = list(df.columns.astype(str))
st.success(f'Loaded {len(df):,} rows × {len(columns)} columns')
with st.expander('Columns / data preview', expanded=False):
    st.write(columns)
    st.dataframe(df.head(20), use_container_width=True)

left, right = st.columns(2)
with left:
    y = st.selectbox('Dependent variable (Y)', columns)
    fixed_text = st.text_input('Independent variables / fixed effects (comma-separated)', placeholder='Stress, ProsodicPosition, SocialProfile')
    interaction_text = st.text_input('Interactions (separate multiple terms with semicolons)', placeholder='Stress*ProsodicPosition; Stress*SocialProfile', help='A*B expands to A + B + A:B.')
    factor_text = st.text_input('Variables to treat as categorical (comma-separated)', placeholder='Stress, ProsodicPosition, SocialProfile, Speaker', help='Specify numeric codes (e.g., 0/1) here if they should be treated as categorical.')

with right:
    random_group_text = st.text_input('Random-effects grouping variables (comma-separated)', placeholder='Speaker, Item')
    random_intercept = st.checkbox('Random intercept', value=True)
    random_slope = st.checkbox('Random slope', value=False)
    slope_text = st.text_input('Random-slope variable(s) (comma-separated)', placeholder='Stress', disabled=not random_slope)
    slope_group_text = st.text_input('Random-slope grouping variable(s) (comma-separated)', placeholder='Speaker', disabled=not random_slope, help='Example: with Speaker, Item and slope variable Stress, entering Speaker gives (1 + Stress | Speaker) + (1 | Item).')
    anova_type = st.selectbox('F-test ANOVA type', ['III', 'II', 'I'], index=0)
    ddf = st.selectbox('Denominator degrees-of-freedom method', ['Satterthwaite', 'Kenward-Roger'], index=0)
    pairwise_adjust = st.selectbox('Pairwise t-test adjustment', ['tukey', 'holm', 'bonferroni', 'none'], index=0)

fixed = split_names(fixed_text)
factors = split_names(factor_text)
slope_vars = split_names(slope_text)
random_groups = split_names(random_group_text)
slope_groups = split_names(slope_group_text) if random_slope else []
try:
    interactions = parse_interactions(interaction_text)
except Exception as e:
    st.error(str(e))
    interactions = []

interaction_vars = [x for term in interactions for x in term]
valid = True
valid &= validate_names([y], columns, 'Dependent variable')
valid &= validate_names(fixed, columns, 'Independent variables')
valid &= validate_names(interaction_vars, columns, 'interaction')
valid &= validate_names(factors, columns, 'Categorical variables')
if random_groups:
    valid &= validate_names(random_groups, columns, 'Random effects')
if random_slope and slope_groups:
    valid &= validate_names(slope_groups, columns, 'Random-slope grouping variables')
    missing_slope_groups = [g for g in slope_groups if g not in random_groups]
    if missing_slope_groups:
        st.error('Random-slope grouping variables must also be listed under random-effects grouping variables: ' + ', '.join(missing_slope_groups))
        valid = False
if random_slope:
    valid &= validate_names(slope_vars, columns, 'Random slope')

formula = make_formula(y, fixed, interactions, random_groups, random_intercept, random_slope, slope_vars, slope_groups)
st.subheader('Acoustic preprocessing')

prep_enabled = st.checkbox('Enable automatic acoustic-cue preprocessing', value=False)
prep_rules = []
norm_scope = 'Global'
prep_speaker = ''

if prep_enabled:
    st.caption('Enter the exact spreadsheet column name(s) for each acoustic cue and choose the transformation.')
    norm_scope = st.radio('Z-score scope', ['Global', 'Speaker-wise'], horizontal=True)
    prep_speaker = st.text_input(
        'Speaker column for speaker-wise normalization',
        value=random_groups[0] if random_groups else '',
        disabled=(norm_scope != 'Speaker-wise'),
        placeholder='Speaker',
    )

    st.markdown('**Duration**')
    duration_cols = st.text_input('Duration column(s), comma-separated', placeholder='Duration')
    duration_mode = st.selectbox('Duration transform', ['None', 'Z-score only', 'log + Z-score'], index=2)

    st.markdown('**Pitch / F0**')
    pitch_cols = st.text_input('Pitch/F0 column(s), comma-separated', placeholder='F0')
    pitch_mode = st.selectbox('Pitch transform', ['None', 'Z-score only', 'Semitone + Z-score'], index=2)
    pitch_ref_hz = st.number_input('Semitone reference Hz', min_value=1.0, value=1.0, step=1.0)

    st.markdown('**Intensity**')
    intensity_cols = st.text_input('Intensity/dB column(s), comma-separated', placeholder='Intensity')
    intensity_mode = st.selectbox('Intensity transform', ['None', 'Z-score only'], index=1)

    st.markdown('**Formants**')
    formant_cols = st.text_input('Formant column(s), comma-separated', placeholder='F1, F2')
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
        valid &= validate_names([x['column'] for x in prep_rules], columns, 'Preprocessing variables')

    needs_speaker = (norm_scope == 'Speaker-wise') or any(x['mode'] == 'Lobanov' for x in prep_rules)
    if needs_speaker:
        if not prep_speaker:
            st.error('Speaker-wise normalization or Lobanov normalization requires a speaker column.')
            valid = False
        else:
            valid &= validate_names([prep_speaker], columns, 'Preprocessing speaker column')

st.subheader('Model formula preview')
st.code(formula, language='r')

if random_slope and not slope_vars:
    st.warning('Random slope is enabled, but no slope variable was specified.')
    valid = False
if random_slope and not slope_groups:
    st.warning('Random slope is enabled, but no random-slope grouping variable was specified.')
    valid = False
if not fixed and not interactions:
    st.warning('No fixed effects were specified. At least one fixed effect is recommended.')

run = st.button('Run analysis in R', type='primary', disabled=not valid)
if run:
    config = {
        'response': y,
        'formula': formula,
        'fixed_vars': fixed,
        'interaction_terms': interactions,
        'factor_vars': factors,
        'random_groups': random_groups,
        'random_group': random_groups[0] if random_groups else '',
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
        with st.spinner('Running R mixed model / emmeans / ggplot2...'):
            out_dir, log, zip_buffer = run_r_analysis(df, config)
    except Exception as e:
        st.exception(e)
        st.stop()

    st.success('Analysis complete')
    diagnostics_path = out_dir / 'model_diagnostics.txt'
    if diagnostics_path.exists():
        st.subheader('Model diagnostics')
        st.text(diagnostics_path.read_text(encoding='utf-8'))

    formula_path = out_dir / 'model_formula.txt'
    if formula_path.exists():
        st.subheader('Fitted model')
        st.code(formula_path.read_text(encoding='utf-8'), language='r')

    tabs = st.tabs(['F-test', 't-test / coefficients', 'EMMs & interaction follow-ups', 'Plots', 'R output'])

    with tabs[0]:
        st.markdown('**What this table asks**')
        st.caption('Each row tests a whole model term. For multi-level factors and interactions, the F-test combines the relevant coefficients into one term-level test.')
        p = out_dir / 'anova_F_tests.csv'
        if p.exists():
            fdf = pd.read_csv(p)
            st.dataframe(fdf, use_container_width=True)
            st.markdown('**How to read the numbers**')
            st.caption('Sum Sq = variation attributed to the term under this ANOVA decomposition; Mean Sq = Sum Sq / NumDF; NumDF = numerator degrees of freedom; DenDF = denominator degrees of freedom; F value = term test statistic; Pr(>F) = p-value for that F statistic.')
            explain_rows = []
            for _, r in fdf.iterrows():
                term = str(r.get('term', ''))
                fval = r.get('F value', float('nan'))
                numdf = r.get('NumDF', float('nan'))
                dendf = r.get('DenDF', float('nan'))
                pval = r.get('Pr(>F)', float('nan'))
                explain_rows.append({
                    'term': term,
                    'numeric description': f"F = {fval:.4g} with numerator df = {numdf:.4g}, denominator df = {dendf:.4g}; p = {pval:.4g}."
                })
            st.dataframe(pd.DataFrame(explain_rows), use_container_width=True, hide_index=True)
        else:
            st.info('No F-test results were produced.')

    with tabs[1]:
        st.markdown('**What this table asks**')
        st.caption('Each row is one model coefficient under the current contrast coding. In a model with interactions, these coefficients are not the same thing as simple effects or pairwise comparisons.')
        p = out_dir / 'fixed_effect_t_tests.csv'
        if p.exists():
            tdf = pd.read_csv(p)
            st.dataframe(tdf, use_container_width=True)
            st.markdown('**How to read the numbers**')
            st.caption('Estimate = coefficient on the model-coded outcome scale; Std. Error = estimated standard error of that coefficient; t value = Estimate / Std. Error; df = denominator degrees of freedom used for the t test; Pr(>|t|) = two-sided p-value.')
            explain_rows = []
            for _, r in tdf.iterrows():
                term = str(r.get('term', ''))
                est = r.get('Estimate', float('nan'))
                se = r.get('Std. Error', float('nan'))
                dfv = r.get('df', float('nan'))
                tv = r.get('t value', float('nan'))
                pv = r.get('Pr(>|t|)', float('nan'))
                role = 'interaction coefficient on the current contrast-coded scale' if ':' in term else ('intercept under the current contrast coding' if term == '(Intercept)' else 'coefficient on the current contrast-coded scale')
                explain_rows.append({
                    'term': term,
                    'numeric description': f"Estimate = {est:.4g}; SE = {se:.4g}; t({dfv:.4g}) = {tv:.4g}; p = {pv:.4g}. This row is an {role}."
                })
            st.dataframe(pd.DataFrame(explain_rows), use_container_width=True, hide_index=True)
        else:
            st.info('No coefficient-level t-test results were produced.')

    with tabs[2]:
        st.markdown('**1. Estimated marginal means (cell means)**')
        st.caption('Model-estimated means for the displayed factor levels or factor combinations. These are usually the easiest numbers to map back onto the design.')
        emm_files = sorted(out_dir.glob('emmeans_*.csv'))
        for p in emm_files:
            st.markdown(f'**{p.stem}**')
            st.dataframe(pd.read_csv(p), use_container_width=True)

        simple_files = sorted(out_dir.glob('simple_effects_*.csv'))
        st.markdown('**2. Simple effects**')
        st.caption('For an interaction A × B, these compare levels of A separately within each level of B, and levels of B separately within each level of A.')
        if not simple_files:
            st.info('No simple-effect tables were produced.')
        for p in simple_files:
            st.markdown(f'**{p.stem}**')
            st.dataframe(pd.read_csv(p), use_container_width=True)

        int_files = sorted(out_dir.glob('interaction_contrasts_*.csv'))
        st.markdown('**3. Interaction contrasts (difference of differences)**')
        st.caption('These compare one simple effect with another. Numerically, they answer how much an A-level difference changes across levels of B (and vice versa).')
        if not int_files:
            st.info('No interaction-contrast tables were produced.')
        for p in int_files:
            st.markdown(f'**{p.stem}**')
            st.dataframe(pd.read_csv(p), use_container_width=True)

        all_pair_files = sorted(out_dir.glob('pairwise_*.csv'))
        with st.expander('Advanced: all pairwise comparisons'):
            st.caption('This includes every pair requested from the EMM grid, including diagonal cell comparisons when factors interact. It is often more output than is needed for interpreting an interaction.')
            if not all_pair_files:
                st.info('No all-pairwise tables were produced.')
            for p in all_pair_files:
                st.markdown(f'**{p.stem}**')
                st.dataframe(pd.read_csv(p), use_container_width=True)

    with tabs[3]:
        plot_files = sorted(out_dir.glob('*.png'))
        if not plot_files:
            st.info('No plots were generated.')
        for p in plot_files:
            st.markdown(f'**{p.stem}**')
            st.image(str(p), use_container_width=True)

    with tabs[4]:
        st.text(log[-12000:] if len(log) > 12000 else log)

    st.download_button('Download all results as ZIP', data=zip_buffer.getvalue(), file_name='l1_mixed_model_results.zip', mime='application/zip', use_container_width=True)

