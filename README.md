# Mixed Model Lab

Streamlit UI + R backend for an introductory frequentist phonetics workflow.

## Features

- Upload `.xlsx`, `.xls`, or `.csv`
- Type fixed-effect column names exactly as they appear in the spreadsheet
- Type interactions such as `Stress*ProsodicPosition`
- Random intercept / random slope toggles
- Exact model formula preview before fitting
- R `lmerTest::lmer()` mixed model
- coefficient-level t tests
- omnibus F tests (Type I/II/III; Satterthwaite or Kenward-Roger for mixed models)
- `emmeans` and pairwise contrasts
- interaction plot: raw points + estimated marginal means + 95% CI
- violin + raw-point plot
- speaker-wise mean plot
- ZIP download of all outputs

## Example

Spreadsheet columns:

- `Speaker`
- `Stress`
- `ProsodicPosition`
- `Duration`

UI:

- Y: `Duration`
- fixed: `Stress, ProsodicPosition`
- interaction: `Stress*ProsodicPosition`
- categorical: `Stress, ProsodicPosition, Speaker`
- random grouping: `Speaker`
- random intercept: ON
- random slope: ON
- random slope variable: `Stress`

Formula preview:

```r
`Duration` ~ `Stress` * `ProsodicPosition` + (1 + `Stress` | `Speaker`)
```

## Run locally

```bash
python -m venv .venv
source .venv/bin/activate
pip install -r requirements.txt
Rscript install_packages.R
streamlit run app.py
```

## Deployment

`packages.txt` is included for hosts that install apt packages from a manifest. For the most reproducible public deployment, use the included `Dockerfile` on a Docker-capable host.

Streamlit Community Cloud can run the Python frontend, but R-system-package availability depends on its base image. If the R package install fails there, use the Dockerfile rather than rewriting the analysis in Python.


## Acoustic preprocessing

- Z-score scope: Global or Speaker-wise
- Duration: Z-score only or log + Z-score
- Pitch/F0: Z-score only or Semitone + Z-score
- Intensity: Z-score only
- Formants: Lobanov (speaker-wise standardization)

The exact preprocessing is exported as `preprocessing_log.txt`.
