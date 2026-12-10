# Street tree planting, stewardship, and arrest outcomes in New York City

This repository provides the matched-pair file, block-face–year analysis panels, and R and Stata scripts for the study of street tree planting, stewardship, and arrest outcomes in New York City. The analyses use the supplied matched sample.

## Repository contents

| File or folder | Purpose |
| --- | --- |
| [panel_data/](panel_data/) | Contains the matched-pair file and the panels used in the analyses. |
| [street_tree_analysis.R](street_tree_analysis.R) | Main R script for the primary regressions, exploratory analyses, robustness checks, and associated figures. |
| [event_study_analysis.do](event_study_analysis.do) | Stata do-file for the event-study regressions and coefficient plot. |

There is no separate function file.

## How to reproduce the analyses

Download and extract the repository. In each program, set the working directory to the repository root, the folder containing `panel_data/` and the two scripts. Install the packages listed under [Software requirements](#software-requirements).

The R and Stata analyses can be run independently, in either order.

### Main regressions, exploratory analyses, and robustness checks in R

From the repository root, run:

```r
source("street_tree_analysis.R")
```

The script uses `panel_data/final_panel.csv` for the main regressions and the analysis-specific panels listed below for the exploratory regressions. It also runs the robustness checks and generates the associated figures.

### Event-study analysis in Stata

From the repository root, load the event-study panel and run the do-file:

```stata
import delimited "panel_data/final_panel_para.csv", clear varnames(1) case(lower)
do "event_study_analysis.do"
```

The do-file estimates separate event-study models for total, violent, and property arrests, using the year before planting as the reference period. The coefficient plot displays 99% confidence intervals.

## Analysis data

All CSV files are in the [panel_data/](panel_data/) folder.

| File | Purpose |
| --- | --- |
| [finalmatch.csv](panel_data/finalmatch.csv) | Identifies the matched pairs of treated and control block faces. |
| [final_panel.csv](panel_data/final_panel.csv) | Block-face–year panel for the main regressions in R. |
| [final_panel_para.csv](panel_data/final_panel_para.csv) | Block-face–year panel for the event-study regressions in Stata. |

### Panels for exploratory analyses

| Analysis | Files in `panel_data/` |
| --- | --- |
| Income | `final_panel_low.csv`, `final_panel_med.csv`, `final_panel_high.csv` |
| Racial composition | `final_panel_White.csv`, `final_panel_Black.csv`, `final_panel_Asian.csv`, `final_panel_Mixed.csv` |
| Baseline tree scarcity | `final_panel_lscar.csv`, `final_panel_mscar.csv`, `final_panel_hscar.csv` |
| Baseline arrest levels | `final_panel_lc.csv`, `final_panel_mc.csv`, `final_panel_hc.csv` |
| Realized net change in tree counts | `fp_intensity.csv` |
| Stewardship intensity | `fp_stewardship.csv` |

## Software requirements

### R

**R version used:** 4.4.2

**Packages used by `street_tree_analysis.R`**

`broom`, `broom.mixed`, `car`, `CARBayes`, `cobalt`, `corrplot`, `cowplot`,
`data.table`, `dplyr`, `e1071`, `fixest`, `geosphere`, `ggeffects`, `ggplot2`,
`ggtext`, `gridExtra`, `lfe`, `lme4`, `MASS`, `MatchIt`, `Matrix`, `ngspatial`,
`nycflights13`, `openxlsx`, `patchwork`, `pscl`, `psych`, `reshape2`, `sf`,
`spatialreg`, `spdep`, `stringr`, `tidycensus`, `tidyr`, `tidyverse`, `tmap`,
`units`.

The script also uses `grid` and `splines`, both of which are included with R.

### Stata

The event-study analysis uses the built-in `xtreg` command to fit the models and the `coefplot` package to plot the estimates. If `coefplot` is not already installed, run:

```stata
ssc install coefplot
```
