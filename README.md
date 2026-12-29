# Long-term changes and seasonal variation in size selectivity of the industrial purse-seine fleet targeting Peruvian anchovy

**Andrea Gonzales · Elmer Quispe-Salazar**

Code associated with a manuscript prepared for the *Boletín del Instituto del Mar del Perú*.

## Overview

This study examines the temporal dynamics of population-level size selectivity in the industrial purse-seine fishery for Peruvian anchovy (*Engraulis ringens*) in the north-central Peruvian stock during 1996–2024.

Season-specific logistic selectivity curves are estimated by comparing acoustic survey length compositions with fishery length compositions at the onset of fishing seasons. The workflow addresses long-term trends, structural changes, seasonal differences, temporal correspondence with management interventions, and complementary spatial and demographic patterns.

## Workflow

| Step | Script | Purpose | Manuscript figures |
| --- | --- | --- | --- |
| 01 | [01_validate_inputs.R](R/01_validate_inputs.R) | Validate files, data structure and R dependencies | - |
| 02 | [02_project_survey.R](R/02_project_survey.R) | Project survey abundance-at-length to the onset of fishing | - |
| 03 | [03_join_surveys.R](R/03_join_surveys.R) | Combine observed and projected survey compositions | - |
| 04 | [04_prepare_compositions.R](R/04_prepare_compositions.R) | Prepare paired survey and fishery length compositions | - |
| 05 | [05_initial_parameters.R](R/05_initial_parameters.R) | Prepare initial values and search bounds | - |
| 06 | [06_linkage_figure.R](R/06_linkage_figure.R) | Summarize survey–fishing season matches | Figure 1 |
| 07 | [07_estimate_selectivity.R](R/07_estimate_selectivity.R) | Estimate selectivity, uncertainty and goodness of fit | Figures S1 and S4 |
| 08 | [08_temporal_trends.R](R/08_temporal_trends.R) | Estimate long-term trends using seasonal trend methods | Figure 2 |
| 09 | [09_structural_changes.R](R/09_structural_changes.R) | Detect structural changes and evaluate sensitivity | Figure 3 |
| 10 | [10_seasonal_variability.R](R/10_seasonal_variability.R) | Evaluate paired differences between fishing seasons | Figure 4 |
| 11 | [11_management.R](R/11_management.R) | Assess temporal correspondence with management interventions | Figures 5 and S6 |
| 12 | [12_selectivity_synthesis.R](R/12_selectivity_synthesis.R) | Synthesize selectivity, fleet distribution and juvenile abundance patterns | Figure 6 |
| 13 | [13_supplementary_selectivity_figures.R](R/13_supplementary_selectivity_figures.R) | Generate regime-specific curves, identifiability and sensitivity figures | Figures S2, S3 and S5 |

Shared analytical functions are defined in [functions.R](R/functions.R).

## Requirements

The required packages are checked by script 01. The survey projection step also requires the `popeProjection` package. Access to restricted dependencies, where applicable, must be arranged through authorized institutional channels.

### Input data

The following standardized files are required in the local `input/` directory:

| File | Description |
| --- | --- |
| `survey_length.csv` | Survey abundance by length class |
| `catch_length.csv` | Fishery composition by length class |
| `survey_projection.csv` | Survey projection specifications |
| `survey_fishery_match.xlsx` | Survey–fishing season correspondence |
| `fishing_seasons.csv` | Fishing season dates |
| `fleet_spatial_indicators.csv` | Fleet spatial indicators |

The historical reference estimates used for manuscript reproduction are required locally at `output/07_selectivity_estimates.xlsx`. The supplementary analyses may also use files in `output/archive/` when available.

## Reproducibility and data availability

The repository provides the code. Original research data, derived tabular outputs, bootstrap objects and historical reference files are not publicly distributed here. Access to those materials is subject to institutional authorization and applicable data-use conditions.

The workflow distinguishes fresh parameter estimates (`v0`) from historical reference estimates (`v1`). Script 07 uses `v0` for the main analytical outputs, including point estimates, confidence intervals, fit diagnostics and selectivity curves; `v1` is retained for comparison with historical point estimates. Diagnostic fields carried into `v1` belong to the `v0` fit and are not diagnostics of the historical point estimates.

The submitted manuscript and distributed figures reflect the historical analysis outputs. The updated `v0` workflow has not been rerun or numerically reconciled with those outputs. Exact reproduction of the submitted values requires the original reference files, analysis settings and output versions. Running the updated code may yield different estimates, bootstrap intervals, diagnostics and downstream results.

Generated tables and diagnostic outputs are saved locally under `output/`. Final manuscript figures are intended for distribution as PNG files separately from the underlying data.

## Citation

Gonzales, A., & Quispe-Salazar, E. *Long-term changes and seasonal variation in size selectivity of the industrial purse-seine fleet targeting Peruvian anchovy*. Manuscript prepared for the *Boletín del Instituto del Mar del Perú*.

Repository: [DIPEL-IMARPE/ancNC-selectivity-length-paper](https://github.com/DIPEL-IMARPE/ancNC-selectivity-length-paper).

The full publication citation and DOI should be added once assigned.

## Affiliations

- Universidad Nacional Mayor de San Marcos, Facultad de Ciencias Biológicas, Lima, Peru.
- Instituto del Mar del Perú (IMARPE), Dirección General de Investigaciones de Recursos Pelágicos, Callao, Peru.

