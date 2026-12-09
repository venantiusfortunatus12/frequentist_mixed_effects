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
