# Street tree planting, stewardship, and arrest outcomes in New York City

This repository contains the raw data, analysis panels, R scripts, and Stata do-file for the study of street tree planting, stewardship, and arrest outcomes in New York City.

## Reproduce the results using the supplied analysis panels

Download and extract the repository. In R or Stata, set the working directory to the repository root, the folder containing `raw_data/`, `panel_data/`, and the three scripts. The R analyses and the Stata event study can be run independently using the supplied panels.

### Main analyses in R

Install the R packages listed under [Software requirements](#software-requirements), then run:

```r
source("street_tree_analysis.R")
```

The script uses the files in `panel_data/` to run the main regressions, exploratory regressions, and robustness checks and to generate the associated figures.

### Event-study analysis in Stata

The event study uses `panel_data/final_panel_para.csv` to estimate event-time coefficients for total, violent, and property arrests. The year before planting is the reference period.

With the repository root as the Stata working directory, load the panel and run the do-file:

```stata
import delimited "panel_data/final_panel_para.csv", clear varnames(1) case(lower)
do "event_study_analysis.do"
```

The do-file uses `coefplot` to plot coefficient estimates with 99% confidence intervals. Installation instructions are provided under [Software requirements](#software-requirements).

## Rebuild the analysis panels from raw data

To reconstruct the panels, run the following script in R from the repository root:

```r
source("panel_data_construction.R")
```

The script reads the inputs from `raw_data/`, processes the raw data, matches treated and control block faces, and exports the main and analysis-specific panels to `panel_data/`. To analyze the rebuilt panels, follow the R or Stata instructions above.

## Scripts

| File | Purpose |
| --- | --- |
| [street_tree_analysis.R](street_tree_analysis.R) | Runs the main regressions, exploratory regressions, and robustness checks and generates the associated figures. |
| [panel_data_construction.R](panel_data_construction.R) | Processes the raw data, matches treated and control block faces, and constructs and exports the analysis panels. |
| [event_study_analysis.do](event_study_analysis.do) | Runs the event-study regressions in Stata and plots the coefficient estimates. |

There is no separate function file.

## Supplied data

The [raw_data/](raw_data/) folder contains the inputs used to construct the matched sample and analysis panels. The [panel_data/](panel_data/) folder contains the matched-pair file and the analysis panels listed below.

| File | Purpose |
| --- | --- |
| [finalmatch.csv](panel_data/finalmatch.csv) | Final matched pairs of treated and control block faces. |
| [final_panel.csv](panel_data/final_panel.csv) | Block-face–year panel used in the main regressions. |
| [final_panel_para.csv](panel_data/final_panel_para.csv) | Block-face–year panel used in the Stata event-study analysis. |

### Panels for exploratory regressions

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

**Tested R version:** R 4.4.2

**Packages used by `street_tree_analysis.R`**

`broom`, `broom.mixed`, `car`, `CARBayes`, `cobalt`, `corrplot`, `cowplot`,
`data.table`, `dplyr`, `e1071`, `fixest`, `geosphere`, `ggeffects`, `ggplot2`,
`ggtext`, `gridExtra`, `lfe`, `lme4`, `MASS`, `MatchIt`, `Matrix`, `ngspatial`,
`nycflights13`, `openxlsx`, `patchwork`, `pscl`, `psych`, `reshape2`, `sf`,
`spatialreg`, `spdep`, `stringr`, `tidycensus`, `tidyr`, `tidyverse`, `tmap`,
`units`.

The script also uses `grid` and `splines`, both of which are included with R.

The panel construction script (`panel_data_construction.R`) uses `dplyr`.

### Stata

The event-study do-file uses `xtreg` to fit the models and `coefplot` to generate the coefficient plot. If `coefplot` is not already installed, run the following command in Stata:

```stata
ssc install coefplot
```
