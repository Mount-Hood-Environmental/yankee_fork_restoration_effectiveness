# Yankee Fork Restoration Effectiveness

This repository contains data and R scripts supporting the evaluation of stream habitat restoration effectiveness in the Yankee Fork Salmon River watershed, Idaho, using quantile random forest (QRF) habitat capacity models and before-after control-impact (BACI) and multiple-control BACI (mBACI) analyses for Chinook Salmon and steelhead.

## Associated Manuscript

Oldemeyer et al. (in preparation). *Integrating habitat capacity models into before-after control-impact designs to evaluate stream restoration effectiveness.* North American Journal of Fisheries Management.

## Repository Structure

- `data/` — Analysis-ready habitat capacity estimates and associated physical habitat characteristics.
- `scripts/` — R scripts used to conduct statistical analyses, evaluate model assumptions, and generate manuscript figures.
- `outputs/` — Statistical results, physical habitat summaries, manuscript figures, and model diagnostic plots.

## Data

The following files are provided in the `data/` directory:

- `Capacity_BACI.csv` — Habitat capacity estimates and physical habitat characteristics for treatment sites evaluated using single-control BACI analyses.
- `Capacity_mBACI.csv` — Habitat capacity estimates and physical habitat characteristics for treatment sites evaluated using multiple-control BACI analyses.
- `Data_Dictionary.csv` — Variable definitions, measurement units, and descriptions of the fields included in both habitat capacity datasets.

Datasets are organized in long format, with individual records representing species- and life-stage-specific habitat capacity estimates for each monitoring site and survey year within the corresponding treatment site analysis. Control site observations may occur in multiple treatment site analyses.

Habitat capacity is expressed as fish/m for juvenile summer and winter rearing and redds/km for spawning. Missing habitat capacity estimates are excluded from statistical analyses.

## Reproducing the Analyses

Clone or download this repository and open the associated RStudio project (`yankee_fork_restoration_effectiveness.Rproj`).

Install the required R packages:

```r
install.packages(c(
  "tidyverse",
  "here",
  "lme4",
  "emmeans",
  "pbkrtest",
  "ggh4x"
))
```

Run the R scripts in numerical order:

| Script | Description |
| --- | --- |
| `01_BACI_mBACI.R` | Primary BACI and mBACI restoration effectiveness analyses |
| `02_Sensitivity_Analysis.R` | Sensitivity analyses for mixed-effects models exhibiting singular fits |
| `03_Model_Diagnostics.R` | Model diagnostics and evaluation of statistical model assumptions |
| `04_Figures.R` | Manuscript figures and supporting results tables |

All scripts use relative file paths through the `here` package. Generated results are saved in the `outputs/` directory.

## Outputs

The `outputs/` directory contains:

- BACI and mBACI restoration effect estimates, standard errors, confidence intervals, and p-values.
- Mixed-effects model sensitivity analysis results.
- Model diagnostic plots.
- Descriptive summaries of pre- and post-restoration physical habitat conditions.
- Manuscript figures illustrating estimated restoration effects and physical habitat changes.
- Supplemental figures illustrating temporal variation in modeled habitat capacity at treatment and control sites.

## Scope and Limitations

This repository provides the derived habitat capacity estimates and associated physical habitat characteristics used to reproduce the restoration effectiveness analyses presented in the manuscript. It does not reproduce the original development, fitting, or application of the QRF habitat capacity models.

Modeled habitat capacity represents the potential of habitat to support fish under specified environmental conditions rather than realized fish abundance or population productivity.

## Citation

If using data, code, or results from this repository, please cite the associated manuscript. Complete citation information will be provided upon publication.

## Contact

Bryce Oldemeyer  
Mount Hood Environmental  
Bryce.Oldemeyer@mthoodenvironmental.com

https://www.mthoodenvironmental.com/
