library(sf)
library(openxlsx)
library(tidyverse)
library(data.table)
library(nycflights13)
library(stringr)
library(dplyr)
library(tidyr)
library(MatchIt)
library(cobalt)
library(geosphere)
library(units)
library(lfe)
library(Matrix)
library(car)
library(MASS)
library(fixest)
library(broom)
library(spdep)
library(tmap)
library(ggplot2)
library(psych)
library(corrplot)
library(reshape2)
library(pscl)
library(ngspatial)
library(CARBayes)
library(spatialreg)
library(ggeffects)
library(patchwork)
library(ggtext)
library(grid)
library(cowplot)
library(gridExtra)
library(e1071)
library(tidycensus)
library(splines)
library(lme4)
library(broom.mixed)

#Regression----------------------------------------------------------------------

#No controlled variables
mod_did_nb_v_non <- glmer.nb(
  violent_count ~ treated + post + did 
  + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_v_non)
exp(cbind(
  IRR = fixef(mod_did_nb_v_non),
  confint(mod_did_nb_v_non, parm = "beta_", method = "Wald")
))

mod_did_nb_p_non <- glmer.nb(
  property_count ~ treated + post + did 
  + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_p_non)
exp(cbind(
  IRR = fixef(mod_did_nb_p_non),
  confint(mod_did_nb_p_non, parm = "beta_", method = "Wald")
))

mod_did_nb_a_non <- glmer.nb(
  allcrime_count ~ treated + post + did 
  + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_a_non)
exp(cbind(
  IRR = fixef(mod_did_nb_a_non),
  confint(mod_did_nb_a_non, parm = "beta_", method = "Wald")
))


#Controlled variables
mod_did_nb_v <- glmer.nb(
  violent_count ~ treated + post + did 
  + White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_v)
exp(cbind(
  IRR = fixef(mod_did_nb_v),
  confint(mod_did_nb_v, parm = "beta_", method = "Wald")
))

mod_did_nb_p <- glmer.nb(
  property_count ~ treated + post + did 
  + White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_p)
exp(cbind(
  IRR = fixef(mod_did_nb_p),
  confint(mod_did_nb_p, parm = "beta_", method = "Wald")
))

mod_did_nb_a <- glmer.nb(
  allcrime_count ~ treated + post + did 
  + White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_a)
exp(cbind(
  IRR = fixef(mod_did_nb_a),
  confint(mod_did_nb_a, parm = "beta_", method = "Wald")
))

#Stewardship grouping------------------------------------------------------------

#tertile
mod_did_nb_stew_v2 <- glmer.nb(
  violent_count ~ treated + post + did31 + did32+ did33 + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = fp_stewardship,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_stew_v2)
exp(cbind(
  IRR = fixef(mod_did_nb_stew_v2),
  confint(mod_did_nb_stew_v2, parm = "beta_", method = "Wald")
))

mod_did_nb_stew_p2 <- glmer.nb(
  property_count ~ treated + post + did31 + did32+ did33 + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = fp_stewardship,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_stew_p2)
exp(cbind(
  IRR = fixef(mod_did_nb_stew_p2),
  confint(mod_did_nb_stew_p2, parm = "beta_", method = "Wald")
))

mod_did_nb_stew_a2 <- glmer.nb(
  allcrime_count ~ treated + post + did31 + did32+ did33 + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = fp_stewardship,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_stew_a2)
exp(cbind(
  IRR = fixef(mod_did_nb_stew_a2),
  confint(mod_did_nb_stew_a2, parm = "beta_", method = "Wald")
))

#quartile
mod_did_nb_stew_v3 <- glmer.nb(
  violent_count ~ treated + post + did41 + did42+ did43 + did44 +
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = fp_stewardship,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_stew_v3)
exp(cbind(
  IRR = fixef(mod_did_nb_stew_v3),
  confint(mod_did_nb_stew_v3, parm = "beta_", method = "Wald")
))

mod_did_nb_stew_p3 <- glmer.nb(
  property_count ~ treated + post + did41 + did42+ did43 + did44 +
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = fp_stewardship,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_stew_p3)
exp(cbind(
  IRR = fixef(mod_did_nb_stew_p3),
  confint(mod_did_nb_stew_p3, parm = "beta_", method = "Wald")
))

mod_did_nb_stew_a3 <- glmer.nb(
  allcrime_count ~ treated + post + did41 + did42+ did43 + did44 +
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = fp_stewardship,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_stew_a3)
exp(cbind(
  IRR = fixef(mod_did_nb_stew_a3),
  confint(mod_did_nb_stew_a3, parm = "beta_", method = "Wald")
))
#Intensity grouping--------------------------------------------------------------

#tertile
mod_did_nb_inten_v2 <- glmer.nb(
  violent_count ~ treated + post + did31 + did32+ did33 + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = fp_intensity,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_inten_v2)
exp(cbind(
  IRR = fixef(mod_did_nb_inten_v2),
  confint(mod_did_nb_inten_v2, parm = "beta_", method = "Wald")
))

mod_did_nb_inten_p2 <- glmer.nb(
  property_count ~ treated + post + did31 + did32+ did33 + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = fp_intensity,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_inten_p2)
exp(cbind(
  IRR = fixef(mod_did_nb_inten_p2),
  confint(mod_did_nb_inten_p2, parm = "beta_", method = "Wald")
))

mod_did_nb_inten_a2 <- glmer.nb(
  allcrime_count ~ treated + post + did31 + did32+ did33 + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = fp_intensity,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_inten_a2)
exp(cbind(
  IRR = fixef(mod_did_nb_inten_a2),
  confint(mod_did_nb_inten_a2, parm = "beta_", method = "Wald")
))

#quartile
mod_did_nb_inten_v3 <- glmer.nb(
  violent_count ~ treated + post + did41 + did42+ did43 + did44 +
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = fp_intensity,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_inten_v3)
exp(cbind(
  IRR = fixef(mod_did_nb_inten_v3),
  confint(mod_did_nb_inten_v3, parm = "beta_", method = "Wald")
))

mod_did_nb_inten_p3 <- glmer.nb(
  property_count ~ treated + post + did41 + did42+ did43 + did44 +
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = fp_intensity,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_inten_p3)
exp(cbind(
  IRR = fixef(mod_did_nb_inten_p3),
  confint(mod_did_nb_inten_p3, parm = "beta_", method = "Wald")
))

mod_did_nb_inten_a3 <- glmer.nb(
  allcrime_count ~ treated + post + did41 + did42+ did43 + did44 +
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = fp_intensity,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_inten_a3)
exp(cbind(
  IRR = fixef(mod_did_nb_inten_a3),
  confint(mod_did_nb_inten_a3, parm = "beta_", method = "Wald")
))


#baseline tree measure ----------------------------------------------------------
#low scarity
mod_did_nb_lscar_v <- glmer.nb(
  violent_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_lscar,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_lscar_v)
exp(cbind(
  IRR = fixef(mod_did_nb_lscar_v),
  confint(mod_did_nb_lscar_v, parm = "beta_", method = "Wald")
))

mod_did_nb_lscar_p <- glmer.nb(
  property_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_lscar,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_lscar_p)
exp(cbind(
  IRR = fixef(mod_did_nb_lscar_p),
  confint(mod_did_nb_lscar_p, parm = "beta_", method = "Wald")
))

mod_did_nb_lscar_a <- glmer.nb(
  allcrime_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_lscar,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_lscar_a)
exp(cbind(
  IRR = fixef(mod_did_nb_lscar_a),
  confint(mod_did_nb_lscar_a, parm = "beta_", method = "Wald")
))

#middle scarity
mod_did_nb_mscar_v <- glmer.nb(
  violent_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_mscar,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_mscar_v)
exp(cbind(
  IRR = fixef(mod_did_nb_mscar_v),
  confint(mod_did_nb_mscar_v, parm = "beta_", method = "Wald")
))

mod_did_nb_mscar_p <- glmer.nb(
  property_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_mscar,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_mscar_p)
exp(cbind(
  IRR = fixef(mod_did_nb_mscar_p),
  confint(mod_did_nb_mscar_p, parm = "beta_", method = "Wald")
))

mod_did_nb_mscar_a <- glmer.nb(
  allcrime_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_mscar,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_mscar_a)
exp(cbind(
  IRR = fixef(mod_did_nb_mscar_a),
  confint(mod_did_nb_mscar_a, parm = "beta_", method = "Wald")
))

#high scarity
mod_did_nb_hscar_v <- glmer.nb(
  violent_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_hscar,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_hscar_v)
exp(cbind(
  IRR = fixef(mod_did_nb_hscar_v),
  confint(mod_did_nb_hscar_v, parm = "beta_", method = "Wald")
))

mod_did_nb_hscar_p <- glmer.nb(
  property_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_hscar,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_hscar_p)
exp(cbind(
  IRR = fixef(mod_did_nb_hscar_p),
  confint(mod_did_nb_hscar_p, parm = "beta_", method = "Wald")
))

mod_did_nb_hscar_a <- glmer.nb(
  allcrime_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_hscar,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_hscar_a)
exp(cbind(
  IRR = fixef(mod_did_nb_hscar_a),
  confint(mod_did_nb_hscar_a, parm = "beta_", method = "Wald")
))

#Income grouping-----------------------------------------------------------------
#high
mod_did_nb_high_v <- glmer.nb(
  violent_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_high,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_high_v)
exp(cbind(
  IRR = fixef(mod_did_nb_high_v),
  confint(mod_did_nb_high_v, parm = "beta_", method = "Wald")
))

mod_did_nb_high_p <- glmer.nb(
  property_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_high,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_high_p)
exp(cbind(
  IRR = fixef(mod_did_nb_high_p),
  confint(mod_did_nb_high_p, parm = "beta_", method = "Wald")
))

mod_did_nb_high_a <- glmer.nb(
  allcrime_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_high,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_high_a)
exp(cbind(
  IRR = fixef(mod_did_nb_high_a),
  confint(mod_did_nb_high_a, parm = "beta_", method = "Wald")
))

#middle
mod_did_nb_med_v <- glmer.nb(
  violent_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_med,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_med_v)
exp(cbind(
  IRR = fixef(mod_did_nb_med_v),
  confint(mod_did_nb_med_v, parm = "beta_", method = "Wald")
))

mod_did_nb_med_p <- glmer.nb(
  property_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_med,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_med_p)
exp(cbind(
  IRR = fixef(mod_did_nb_med_p),
  confint(mod_did_nb_med_p, parm = "beta_", method = "Wald")
))

mod_did_nb_med_a <- glmer.nb(
  allcrime_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_med,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_med_a)
exp(cbind(
  IRR = fixef(mod_did_nb_med_a),
  confint(mod_did_nb_med_a, parm = "beta_", method = "Wald")
))

#low
mod_did_nb_low_v <- glmer.nb(
  violent_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_low,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_low_v)
exp(cbind(
  IRR = fixef(mod_did_nb_low_v),
  confint(mod_did_nb_low_v, parm = "beta_", method = "Wald")
))

mod_did_nb_low_p <- glmer.nb(
  property_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_low,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_low_p)
exp(cbind(
  IRR = fixef(mod_did_nb_low_p),
  confint(mod_did_nb_low_p, parm = "beta_", method = "Wald")
))

mod_did_nb_low_a <- glmer.nb(
  allcrime_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_low,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_low_a)
exp(cbind(
  IRR = fixef(mod_did_nb_low_a),
  confint(mod_did_nb_low_a, parm = "beta_", method = "Wald")
))

#Racial grouping-----------------------------------------------------------------
#White
mod_did_nb_White_v <- glmer.nb(
  violent_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_White,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_White_v)
exp(cbind(
  IRR = fixef(mod_did_nb_White_v),
  confint(mod_did_nb_White_v, parm = "beta_", method = "Wald")
))

mod_did_nb_White_p <- glmer.nb(
  property_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_White,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_White_p)
exp(cbind(
  IRR = fixef(mod_did_nb_White_p),
  confint(mod_did_nb_White_p, parm = "beta_", method = "Wald")
))

mod_did_nb_White_a <- glmer.nb(
  allcrime_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_White,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_White_a)
exp(cbind(
  IRR = fixef(mod_did_nb_White_a),
  confint(mod_did_nb_White_a, parm = "beta_", method = "Wald")
))

#Black
mod_did_nb_Black_v <- glmer.nb(
  violent_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_Black,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_Black_v)
exp(cbind(
  IRR = fixef(mod_did_nb_Black_v),
  confint(mod_did_nb_Black_v, parm = "beta_", method = "Wald")
))

mod_did_nb_Black_p <- glmer.nb(
  property_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_Black,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_Black_p)
exp(cbind(
  IRR = fixef(mod_did_nb_Black_p),
  confint(mod_did_nb_Black_p, parm = "beta_", method = "Wald")
))

mod_did_nb_Black_a <- glmer.nb(
  allcrime_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_Black,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_Black_a)
exp(cbind(
  IRR = fixef(mod_did_nb_Black_a),
  confint(mod_did_nb_Black_a, parm = "beta_", method = "Wald")
))

#Asian
mod_did_nb_Asian_v <- glmer.nb(
  violent_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_Asian,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_Asian_v)
exp(cbind(
  IRR = fixef(mod_did_nb_Asian_v),
  confint(mod_did_nb_Asian_v, parm = "beta_", method = "Wald")
))

mod_did_nb_Asian_p <- glmer.nb(
  property_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_Asian,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_Asian_p)
exp(cbind(
  IRR = fixef(mod_did_nb_Asian_p),
  confint(mod_did_nb_Asian_p, parm = "beta_", method = "Wald")
))

mod_did_nb_Asian_a <- glmer.nb(
  allcrime_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_Asian,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_Asian_a)
exp(cbind(
  IRR = fixef(mod_did_nb_Asian_a),
  confint(mod_did_nb_Asian_a, parm = "beta_", method = "Wald")
))

#Mixed
mod_did_nb_Mixed_v <- glmer.nb(
  violent_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_Mixed,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_Mixed_v)
exp(cbind(
  IRR = fixef(mod_did_nb_Mixed_v),
  confint(mod_did_nb_Mixed_v, parm = "beta_", method = "Wald")
))

mod_did_nb_Mixed_p <- glmer.nb(
  property_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_Mixed,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_Mixed_p)
exp(cbind(
  IRR = fixef(mod_did_nb_Mixed_p),
  confint(mod_did_nb_Mixed_p, parm = "beta_", method = "Wald")
))

mod_did_nb_Mixed_a <- glmer.nb(
  allcrime_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_Mixed,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_Mixed_a)
exp(cbind(
  IRR = fixef(mod_did_nb_Mixed_a),
  confint(mod_did_nb_Mixed_a, parm = "beta_", method = "Wald")
))

#Crime grouping------------------------------------------------------------------
#low crime
mod_did_nb_lc_v <- glmer.nb(
  violent_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_lc,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_lc_v)
exp(cbind(
  IRR = fixef(mod_did_nb_lc_v),
  confint(mod_did_nb_lc_v, parm = "beta_", method = "Wald")
))

mod_did_nb_lc_p <- glmer.nb(
  property_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_lc,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_lc_p)
exp(cbind(
  IRR = fixef(mod_did_nb_lc_p),
  confint(mod_did_nb_lc_p, parm = "beta_", method = "Wald")
))

mod_did_nb_lc_a <- glmer.nb(
  allcrime_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_lc,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_lc_a)
exp(cbind(
  IRR = fixef(mod_did_nb_lc_a),
  confint(mod_did_nb_lc_a, parm = "beta_", method = "Wald")
))

#middle crime
mod_did_nb_mc_v <- glmer.nb(
  violent_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_mc,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_mc_v)
exp(cbind(
  IRR = fixef(mod_did_nb_mc_v),
  confint(mod_did_nb_mc_v, parm = "beta_", method = "Wald")
))

mod_did_nb_mc_p <- glmer.nb(
  property_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_mc,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_mc_p)
exp(cbind(
  IRR = fixef(mod_did_nb_mc_p),
  confint(mod_did_nb_mc_p, parm = "beta_", method = "Wald")
))

mod_did_nb_mc_a <- glmer.nb(
  allcrime_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_mc,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_mc_a)
exp(cbind(
  IRR = fixef(mod_did_nb_mc_a),
  confint(mod_did_nb_mc_a, parm = "beta_", method = "Wald")
))

#high crime
mod_did_nb_hc_v <- glmer.nb(
  violent_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_hc,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_hc_v)
exp(cbind(
  IRR = fixef(mod_did_nb_hc_v),
  confint(mod_did_nb_hc_v, parm = "beta_", method = "Wald")
))

mod_did_nb_hc_p <- glmer.nb(
  property_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_hc,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_hc_p)
exp(cbind(
  IRR = fixef(mod_did_nb_hc_p),
  confint(mod_did_nb_hc_p, parm = "beta_", method = "Wald")
))

mod_did_nb_hc_a <- glmer.nb(
  allcrime_count ~ treated + post + did + 
    White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = final_panel_hc,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_hc_a)
exp(cbind(
  IRR = fixef(mod_did_nb_hc_a),
  confint(mod_did_nb_hc_a, parm = "beta_", method = "Wald")
))

#statistic analysis--------------------------------------------------------------

fp <- final_panel%>%
  mutate(
    PlntYears_fake = ifelse(is.na(PlntYears_fake), PlntYear, PlntYears_fake),
    lagged_year_fake = as.numeric(Years) - as.numeric(PlntYears_fake),
    lagged_year_fake = pmax(pmin(lagged_year_fake, 5), -5)
  )


sta_total <- fp%>%
  summarise(
    violent_mean = mean(violent_count, na.rm = TRUE),
    violent_sd = sd(violent_count, na.rm = TRUE),
    violent_min = min(violent_count, na.rm = TRUE),
    violent_max = max(violent_count, na.rm = TRUE),
    property_mean = mean(property_count, na.rm = TRUE),
    property_sd = sd(property_count, na.rm = TRUE),
    property_min = min(property_count, na.rm = TRUE),
    property_max = max(property_count, na.rm = TRUE),
    allcrime_mean = mean(allcrime_count, na.rm = TRUE),
    allcrime_sd = sd(allcrime_count, na.rm = TRUE),
    allcrime_min = min(allcrime_count, na.rm = TRUE),
    allcrime_max = max(allcrime_count, na.rm = TRUE),
    White_mean = mean(White_value, na.rm = TRUE),
    White_sd = sd(White_value, na.rm = TRUE),
    White_min = min(White_value, na.rm = TRUE),
    White_max = max(White_value, na.rm = TRUE),
    owner_mean = mean(owner_value, na.rm = TRUE),
    owner_sd = sd(owner_value, na.rm = TRUE),
    owner_min = min(owner_value, na.rm = TRUE),
    owner_max = max(owner_value, na.rm = TRUE),
    vacancy_mean = mean(vacancy_value, na.rm = TRUE),
    vacancy_sd = sd(vacancy_value, na.rm = TRUE),
    vacancy_min = min(vacancy_value, na.rm = TRUE),
    vacancy_max = max(vacancy_value, na.rm = TRUE),
    edu_mean = mean(pct_education_2013, na.rm = TRUE),
    edu_sd = sd(pct_education_2013, na.rm =  TRUE),
    edu_min = min(pct_education_2013, na.rm = TRUE),
    edu_max = max(pct_education_2013, na.rm = TRUE),
    income_mean = mean(income_2013, na.rm = TRUE),
    income_sd = sd(income_2013, na.rm = TRUE),
    income_min = min(income_2013, na.rm = TRUE),
    income_max = max(income_2013, na.rm = TRUE),
  )

#control pre
control_pre <- fp%>%filter(
    treated == 0 & lagged_year_fake < 0
  )%>%
  summarise(
    violent_mean = mean(violent_count, na.rm = TRUE),
    violent_sd = sd(violent_count, na.rm = TRUE),
    property_mean = mean(property_count, na.rm = TRUE),
    property_sd = sd(property_count, na.rm = TRUE),
    allcrime_mean = mean(allcrime_count, na.rm = TRUE),
    allcrime_sd = sd(allcrime_count, na.rm = TRUE)
  )

#control post
control_post <- fp%>%filter(
  treated == 0 & lagged_year_fake >= 0
)%>%
  summarise(
    violent_mean = mean(violent_count, na.rm = TRUE),
    violent_sd = sd(violent_count, na.rm = TRUE),
    property_mean = mean(property_count, na.rm = TRUE),
    property_sd = sd(property_count, na.rm = TRUE),
    allcrime_mean = mean(allcrime_count, na.rm = TRUE),
    allcrime_sd = sd(allcrime_count, na.rm = TRUE)
  )

#treatment pre
treatment_pre <- fp%>%filter(
  treated == 1 & lagged_year_fake < 0
)%>%
  summarise(
    violent_mean = mean(violent_count, na.rm = TRUE),
    violent_sd = sd(violent_count, na.rm = TRUE),
    property_mean = mean(property_count, na.rm = TRUE),
    property_sd = sd(property_count, na.rm = TRUE),
    allcrime_mean = mean(allcrime_count, na.rm = TRUE),
    allcrime_sd = sd(allcrime_count, na.rm = TRUE)
  )

#treatment post
treatment_post <- fp%>%filter(
  treated == 1 & lagged_year_fake >= 0
)%>%
  summarise(
    violent_mean = mean(violent_count, na.rm = TRUE),
    violent_sd = sd(violent_count, na.rm = TRUE),
    property_mean = mean(property_count, na.rm = TRUE),
    property_sd = sd(property_count, na.rm = TRUE),
    allcrime_mean = mean(allcrime_count, na.rm = TRUE),
    allcrime_sd = sd(allcrime_count, na.rm = TRUE)
  )

#covariates
control_cov <- fp%>%filter(
  treated == 0
)%>%
  summarise(
    White_mean = mean(White_value, na.rm = TRUE),
    White_sd = sd(White_value, na.rm = TRUE),
    owner_mean = mean(owner_value, na.rm = TRUE),
    owner_sd = sd(owner_value, na.rm = TRUE),
    vacancy_mean = mean(vacancy_value, na.rm = TRUE),
    vacancy_sd = sd(vacancy_value, na.rm = TRUE),
    edu_mean = mean(pct_education_2013, na.rm = TRUE),
    edu_sd = sd(pct_education_2013, na.rm =  TRUE),
    income_mean = mean(income_2013, na.rm = TRUE),
    income_sd = sd(income_2013, na.rm = TRUE)
    )

treatment_cov <- fp%>%filter(
  treated == 1
)%>%
  summarise(
    White_mean = mean(White_value, na.rm = TRUE),
    White_sd = sd(White_value, na.rm = TRUE),
    owner_mean = mean(owner_value, na.rm = TRUE),
    owner_sd = sd(owner_value, na.rm = TRUE),
    vacancy_mean = mean(vacancy_value, na.rm = TRUE),
    vacancy_sd = sd(vacancy_value, na.rm = TRUE),
    edu_mean = mean(pct_education_2013, na.rm = TRUE),
    edu_sd = sd(pct_education_2013, na.rm =  TRUE),
    income_mean = mean(income_2013, na.rm = TRUE),
    income_sd = sd(income_2013, na.rm = TRUE),
    tree05_mean = mean(tree_count05, na.rm = TRUE),
    tree05_sd = sd(tree_count05, na.rm = TRUE),
    tree05_min = min(tree_count05, na.rm = TRUE),
    tree05_max = max(tree_count05, na.rm = TRUE)
  )

treated_basecrime <- fp%>%
  left_join(
  dplyr::select(finalmatch_tree, treat_id, allcrime_count06), by = c("OBJECTID_1" = "treat_id")
)%>%
  filter(
  treated == 1
)%>%
  summarise(
    crime06_mean = mean(allcrime_count06, na.rm = TRUE),
    crime06_sd = sd(allcrime_count06, na.rm = TRUE),
    crime06_min = min(allcrime_count06, na.rm = TRUE),
    crime06_max = max(allcrime_count06, na.rm = TRUE)
  )

#Income grouping
fp_low <- final_panel_low%>%
  summarise(
    income_mean = mean(income_2013, na.rm = TRUE),
    income_sd = sd(income_2013, na.rm = TRUE),
    income_min = min(income_2013, na.rm = TRUE),
    income_max = max(income_2013, na.rm = TRUE)
  )
fp_med <- final_panel_med%>%
  summarise(
    income_mean = mean(income_2013, na.rm = TRUE),
    income_sd = sd(income_2013, na.rm = TRUE),
    income_min = min(income_2013, na.rm = TRUE),
    income_max = max(income_2013, na.rm = TRUE)
  )
fp_high <- final_panel_high%>%
  summarise(
    income_mean = mean(income_2013, na.rm = TRUE),
    income_sd = sd(income_2013, na.rm = TRUE),
    income_min = min(income_2013, na.rm = TRUE),
    income_max = max(income_2013, na.rm = TRUE)
  )

#Racial grouping
fp_White <- final_panel_White%>%
  summarise(
    White_mean = mean(White_value, na.rm = TRUE),
    White_sd = sd(White_value, na.rm = TRUE),
    White_min = min(White_value, na.rm = TRUE),
    White_max = max(White_value, na.rm = TRUE)
  )
fp_Black <- final_panel_Black%>%
  summarise(
    Black_mean = mean(Black_value, na.rm = TRUE),
    Black_sd = sd(Black_value, na.rm = TRUE),
    Black_min = min(Black_value, na.rm = TRUE),
    Black_max = max(Black_value, na.rm = TRUE)
  )
fp_Asian <- final_panel_Asian%>%
  summarise(
    Asian_mean = mean(Asian_value, na.rm = TRUE),
    Asian_sd = sd(Asian_value, na.rm = TRUE),
    Asian_min = min(Asian_value, na.rm = TRUE),
    Asian_max = max(Asian_value, na.rm = TRUE)
  )

#baseline tree
fp_lscar <- final_panel_lscar%>%
  filter(treated == 1)%>%
  summarise(
    tree05_mean = mean(tree_count05, na.rm = TRUE),
    tree05_sd = sd(tree_count05, na.rm = TRUE),
    tree05_min = min(tree_count05, na.rm = TRUE),
    tree05_max = max(tree_count05, na.rm = TRUE)
  )
fp_mscar <- final_panel_mscar%>%
  filter(treated == 1)%>%
  summarise(
    tree05_mean = mean(tree_count05, na.rm = TRUE),
    tree05_sd = sd(tree_count05, na.rm = TRUE),
    tree05_min = min(tree_count05, na.rm = TRUE),
    tree05_max = max(tree_count05, na.rm = TRUE)
  )
fp_hscar <- final_panel_hscar%>%
  filter(treated == 1)%>%
  summarise(
    tree05_mean = mean(tree_count05, na.rm = TRUE),
    tree05_sd = sd(tree_count05, na.rm = TRUE),
    tree05_min = min(tree_count05, na.rm = TRUE),
    tree05_max = max(tree_count05, na.rm = TRUE)
  )

#baseline crime
bp_lc <- bfccs_panel_lc%>%
  filter(candidate_treated == 1)%>%
  summarise(
    crime06_mean = mean(allcrime_count06, na.rm = TRUE),
    crime06_sd = sd(allcrime_count06, na.rm = TRUE),
    crime06_min = min(allcrime_count06, na.rm = TRUE),
    crime06_max = max(allcrime_count06, na.rm = TRUE)
  )
bp_mc <- bfccs_panel_mc%>%
  filter(candidate_treated == 1)%>%
  summarise(
    crime06_mean = mean(allcrime_count06, na.rm = TRUE),
    crime06_sd = sd(allcrime_count06, na.rm = TRUE),
    crime06_min = min(allcrime_count06, na.rm = TRUE),
    crime06_max = max(allcrime_count06, na.rm = TRUE)
  )
bp_hc <- bfccs_panel_hc%>%
  filter(candidate_treated == 1)%>%
  summarise(
    crime06_mean = mean(allcrime_count06, na.rm = TRUE),
    crime06_sd = sd(allcrime_count06, na.rm = TRUE),
    crime06_min = min(allcrime_count06, na.rm = TRUE),
    crime06_max = max(allcrime_count06, na.rm = TRUE)
  )
  
print(sta_total, width = Inf)
print(control_pre, width = Inf)
print(control_post, width = Inf)
print(treatment_pre, width = Inf)
print(treatment_post, width = Inf)
print(control_cov, width = Inf)
print(treatment_cov, width = Inf)
print(treated_basecrime, width = Inf)
print(fp_low, width = Inf)
print(fp_med, width = Inf)
print(fp_high, width = Inf)
print(fp_White, width = Inf)
print(fp_Black, width = Inf)
print(fp_Asian, width = Inf)
print(fp_lscar, width = Inf)
print(fp_mscar, width = Inf)
print(fp_hscar, width = Inf)
print(bp_lc, width = Inf)
print(bp_mc, width = Inf)
print(bp_hc, width = Inf)

#Robustness test ----------------------------------------------------------------
#balance test--------------------------------------------------------------------

vars <- c("violent_count", "property_count", "allcrime_count", "White_value", "owner_value",
          "vacancy_value", "pct_education_2013", "income_2013")

result <- lapply(vars, function(v){
  
  # control mean
  mean_c <- mean(
    fp %>%
      filter(treated == 0, lagged_year_fake < 0) %>%
      pull(all_of(v)),
    na.rm = TRUE
  )
  
  sd_c <- sd(
    fp %>%
      filter(treated == 0, lagged_year_fake < 0) %>%
      pull(all_of(v)),
    na.rm = TRUE
  )
  
  # treatment mean
  mean_t <- mean(
    fp %>%
      filter(treated == 1, lagged_year_fake < 0) %>%
      pull(all_of(v)),
    na.rm = TRUE
  )
  
  sd_t <- sd(
    fp %>%
      filter(treated == 1, lagged_year_fake < 0) %>%
      pull(all_of(v)),
    na.rm = TRUE
  )
  
  # raw mean difference
  diff <- mean_t - mean_c
  
  # standardized mean difference (SMD)
  smd <- (mean_t - mean_c) /
    sqrt((sd_t^2 + sd_c^2) / 2)
  
  # t test
  ttest <- t.test(fp[[v]] ~ fp$treated)
  
  pvalue <- ttest$p.value
  
  data.frame(
    Variable = v,
    Mean_Control = mean_c,
    SD_Control = sd_c,
    Mean_Treatment = mean_t,
    SD_Treatment = sd_t,
    Difference = diff,
    SMD = smd,
    P_value = pvalue
  )
  
})

balance_table <- bind_rows(result)

balance_table
#placebo test--------------------------------------------------------------------
#lagged year + 3
fp_3placebo <- final_panel%>%
  mutate(
    pair_treat_year = coalesce(as.numeric(PlntYear), as.numeric(PlntYears_fake)),
    placebo_treat_year = pair_treat_year - 3,
  )%>%
  filter(Years < pair_treat_year)%>%
  mutate(
    placebo_post = ifelse(Years >= placebo_treat_year, 1, 0),
    placebo_did = treated * placebo_post
  )

#Regression
mod_did_nb_3pla_v <- glmer.nb(
  violent_count ~ treated + placebo_post + placebo_did 
  + White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = fp_3placebo,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_3pla_v)
exp(cbind(
  IRR = fixef(mod_did_nb_3pla_v),
  confint(mod_did_nb_3pla_v, parm = "beta_", method = "Wald")
))

mod_did_nb_3pla_p <- glmer.nb(
  property_count ~ treated + placebo_post + placebo_did 
  + White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = fp_3placebo,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_3pla_p)
exp(cbind(
  IRR = fixef(mod_did_nb_3pla_p),
  confint(mod_did_nb_3pla_p, parm = "beta_", method = "Wald")
))

mod_did_nb_3pla_a <- glmer.nb(
  allcrime_count ~ treated + placebo_post + placebo_did 
  + White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = fp_3placebo,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_3pla_a)
exp(cbind(
  IRR = fixef(mod_did_nb_3pla_a),
  confint(mod_did_nb_3pla_a, parm = "beta_", method = "Wald")
))

#lagged year + 2
fp_2placebo <- final_panel%>%
  mutate(
    pair_treat_year = coalesce(as.numeric(PlntYear), as.numeric(PlntYears_fake)),
    placebo_treat_year = pair_treat_year - 2,
  )%>%
  filter(Years < pair_treat_year)%>%
  mutate(
    placebo_post = ifelse(Years >= placebo_treat_year, 1, 0),
    placebo_did = treated * placebo_post
  )


#Regression
mod_did_nb_2pla_v <- glmer.nb(
  violent_count ~ treated + placebo_post + placebo_did 
  + White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = fp_2placebo,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_2pla_v)
exp(cbind(
  IRR = fixef(mod_did_nb_2pla_v),
  confint(mod_did_nb_2pla_v, parm = "beta_", method = "Wald")
))

mod_did_nb_2pla_p <- glmer.nb(
  property_count ~ treated + placebo_post + placebo_did 
  + White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = fp_2placebo,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_2pla_p)
exp(cbind(
  IRR = fixef(mod_did_nb_2pla_p),
  confint(mod_did_nb_2pla_p, parm = "beta_", method = "Wald")
))

mod_did_nb_2pla_a <- glmer.nb(
  allcrime_count ~ treated + placebo_post + placebo_did 
  + White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = fp_2placebo,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_2pla_a)
exp(cbind(
  IRR = fixef(mod_did_nb_2pla_a),
  confint(mod_did_nb_2pla_a, parm = "beta_", method = "Wald")
))

#lagged year + 1
fp_1placebo <- final_panel%>%
  mutate(
    pair_treat_year = coalesce(as.numeric(PlntYear), as.numeric(PlntYears_fake)),
    placebo_treat_year = pair_treat_year - 1,
  )%>%
  filter(Years < pair_treat_year)%>%
  mutate(
    placebo_post = ifelse(Years >= placebo_treat_year, 1, 0),
    placebo_did = treated * placebo_post
  )

#Regression
mod_did_nb_1pla_v <- glmer.nb(
  violent_count ~ treated + placebo_post + placebo_did 
  + White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = fp_1placebo,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_1pla_v)
exp(cbind(
  IRR = fixef(mod_did_nb_1pla_v),
  confint(mod_did_nb_1pla_v, parm = "beta_", method = "Wald")
))

mod_did_nb_1pla_p <- glmer.nb(
  property_count ~ treated + placebo_post + placebo_did 
  + White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = fp_1placebo,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_1pla_p)
exp(cbind(
  IRR = fixef(mod_did_nb_1pla_p),
  confint(mod_did_nb_1pla_p, parm = "beta_", method = "Wald")
))

mod_did_nb_1pla_a <- glmer.nb(
  allcrime_count ~ treated + placebo_post + placebo_did 
  + White_value + owner_value + vacancy_value + offset(log(Shape_Length))
  + (1|OBJECTID_1) + (1|Years),
  data = fp_1placebo,
  control = glmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 2e5)
  )
)

summary(mod_did_nb_1pla_a)
exp(cbind(
  IRR = fixef(mod_did_nb_1pla_a),
  confint(mod_did_nb_1pla_a, parm = "beta_", method = "Wald")
))


#Complete block planning bar chart--------------------------------------------------------
treatment <- treatment%>%
  mutate(
    PlntYears = as.numeric(substring(treatment$PlntSeas, first = nchar(treatment$PlntSeas)-1)),
    PlntYears = case_when(
      PlntYears == 7 ~ 2007,
      PlntYears == 8 ~ 2008,
      PlntYears == 9 ~ 2009,
      PlntYears == 10 ~ 2010,
      PlntYears == 11 ~ 2011,
      PlntYears == 12 ~ 2012,
      PlntYears == 13 ~ 2013,
      PlntYears == 14 ~ 2014,
      PlntYears == 15 ~ 2015
    )
  )

bar_finish <- treatment %>%
  count(PlntYears) %>%
  complete(PlntYears = seq(min(PlntYears), max(PlntYears), by = 1), fill = list(n = 0)) %>%
  ggplot(aes(x = factor(PlntYears), y = n)) +
  geom_col(
    fill = "grey73",
    color = "black",
    width = 0.5
  ) +
  scale_x_discrete(
    expand = expansion(mult = c(0,0))
  ) +
  scale_y_continuous(expand = c(0, 0)) +
  labs(
    x = "Year of block planting completion",
    y = "Number of segments"
  ) +
  theme(
    axis.title.x = element_text(size = 18),
    axis.title.y = element_text(size = 18),
    axis.text.x = element_text(size = 14),
    axis.text.y = element_text(size = 14),
    axis.line = element_line(linewidth = 0.8),
    panel.grid.major.y = element_line(color = "grey90", linewidth = 0.5),
    panel.background = element_rect(fill = "white")
  )

ggsave("E:/did_process/revise/figures/bar_finish.png",plot = bar_finish,width = 5,height = 4,dpi = 300)

#Stewardship grouping coefficient Images-----------------------------------------
#tertile-------------------------------------------------------------------------
coef_nb_stew_v2 <- as.data.frame(coef(summary(mod_did_nb_stew_v2))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_stew_v2_var <- coef_nb_stew_v2%>%
  filter(
    term == "did31" | term == "did32" | term == "did33"
  )%>%
  mutate(
    crime_type = "violent",
    model = "nb_stew_v2",
    signif = cut(
      p.value, 
      breaks = c(0, 0.01, 0.05, 0.1, 1), 
      labels = c("*\n*\n*", "*\n*", "*", "")
    )
  )


coef_nb_stew_p2 <- as.data.frame(coef(summary(mod_did_nb_stew_p2))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_stew_p2_var <- coef_nb_stew_p2%>%
  filter(
    term == "did31" | term == "did32" | term == "did33"
  )%>%
  mutate(
    crime_type = "property",
    model = "nb_stew_p2",
    signif = cut(
      p.value, 
      breaks = c(0, 0.01, 0.05, 0.1, 1), 
      labels = c("*\n*\n*", "*\n*", "*", "")
    )
  )

coef_nb_stew_a2 <- as.data.frame(coef(summary(mod_did_nb_stew_a2))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_stew_a2_var <- coef_nb_stew_a2%>%
  filter(
    term == "did31" | term == "did32" | term == "did33"
  )%>%
  mutate(
    crime_type = "total crime",
    model = "nb_stew_a2",
    signif = cut(
      p.value, 
      breaks = c(0, 0.01, 0.05, 0.1, 1), 
      labels = c("*\n*\n*", "*\n*", "*", "")
    )
  )

#quartile------------------------------------------------------------------------
coef_nb_stew_v3 <- as.data.frame(coef(summary(mod_did_nb_stew_v3))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_stew_v3_var <- coef_nb_stew_v3%>%
  filter(
    term == "did41" | term == "did42" | term == "did43" | term == "did44"
  )%>%
  mutate(
    crime_type = "violent",
    model = "nb_stew_v3",
    signif = cut(
      p.value, 
      breaks = c(0, 0.01, 0.05, 0.1, 1), 
      labels = c("*\n*\n*", "*\n*", "*", "")
    )
  )

coef_nb_stew_p3 <- as.data.frame(coef(summary(mod_did_nb_stew_p3))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_stew_p3_var <- coef_nb_stew_p3%>%
  filter(
    term == "did41" | term == "did42" | term == "did43" | term == "did44"
  )%>%
  mutate(
    crime_type = "property",
    model = "nb_stew_p3",
    signif = cut(
      p.value, 
      breaks = c(0, 0.01, 0.05, 0.1, 1), 
      labels = c("*\n*\n*", "*\n*", "*", "")
    )
  )

coef_nb_stew_a3 <- as.data.frame(coef(summary(mod_did_nb_stew_a3))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_stew_a3_var <- coef_nb_stew_a3%>%
  filter(
    term == "did41" | term == "did42" | term == "did43" | term == "did44"
  )%>%
  mutate(
    crime_type = "total crime",
    model = "nb_stew_a3",
    signif = cut(
      p.value, 
      breaks = c(0, 0.01, 0.05, 0.1, 1), 
      labels = c("*\n*\n*", "*\n*", "*", "")
    )
  )

#Draw----------------------------------------------------------------------------
#tertile-------------------------------------------------------------------------
coef_steward2 <- rbind(
  coef_nb_stew_v2_var,
  coef_nb_stew_p2_var,
  coef_nb_stew_a2_var
)

coef_steward2 <- coef_steward2%>%mutate(
  crime_type = factor(crime_type, levels = c("violent", "property", "total crime")),
  term = factor(term, levels = c("did31", "did32", "did33")),
)

p_steward2 <- ggplot(coef_steward2, aes(x = term, y = estimate, color = crime_type)) +
  geom_point(
    position = position_dodge(width = 0.6),
    size = 4
  ) +
  geom_errorbar(
    aes(ymin = conf.low, ymax = conf.high),
    position = position_dodge(width = 0.6),
    width = 0.1,
    linewidth = 1
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dotted"
  ) +
  geom_text(
    aes(
      x = as.numeric(factor(term)) - 0.05,
      y = (conf.high + conf.low) / 2 + 0.06,    
      label = signif
    ),
    position = position_dodge(width = 0.6),
    size = 10,
    show.legend = FALSE,
    lineheight = 0.3
  ) +
  labs(
    x = "DID × Three-category Stewardship",
    y = "Coefficients",
    color = "",
    # shape = "Significance"
  ) +
  scale_x_discrete(
    limits = c("did31", "did32", "did33"),
    labels = c(
      "did31" = "1/3",
      "did32" = "2/3",
      "did33" = "3/3"
    )
  ) +
  scale_y_continuous(limits = c(-1.2, 1.2)) +
  annotate(
    "text",
    x = Inf,
    y = -Inf,
    label = "Observations: 24426",
    hjust = 1.02,
    vjust = -0.8,
    size = 5
  ) +
  scale_color_manual(values = c(
    "violent" = "#4E79A7",
    "property" = "#B07AA1",
    "total crime" = "#9CBA43"
  )) +
  # guides(
  #   color = guide_legend(order = 1),
  #   shape = guide_legend(order = 2)
  # ) +
  theme(
    axis.text = element_text(size = 16),
    axis.title = element_text(size = 18),
    axis.line = element_line(linewidth = 0.8),
    axis.ticks = element_line(linewidth = 1),
    panel.background = element_rect(fill = "white"),
    panel.grid = element_blank(),
    legend.position = c(0.25, 0.05),
    legend.text = element_text(size = 16),
    legend.direction = "horizontal"
    # legend.title = element_text(size = 16)
  )


ggsave("E:/did_process/figures/p_steward2.png",plot = p_steward2, width = 9, height = 7, dpi = 300)

#quartile------------------------------------------------------------------------

coef_steward3 <- rbind(
  coef_nb_stew_v3_var,
  coef_nb_stew_p3_var,
  coef_nb_stew_a3_var
)

coef_steward3 <- coef_steward3%>%mutate(
  crime_type = factor(crime_type, levels = c("violent", "property", "total crime")),
  term = factor(term, levels = c("did41", "did42", "did43", "did44")),
)

p_steward3 <- ggplot(coef_steward3, aes(x = term, y = estimate, color = crime_type)) +
  geom_point(
    position = position_dodge(width = 0.6),
    size = 4
  ) +
  geom_errorbar(
    aes(ymin = conf.low, ymax = conf.high),
    position = position_dodge(width = 0.6),
    width = 0.1,
    linewidth = 1
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dotted"
  ) +
  geom_text(
    aes(
      x = as.numeric(factor(term)) - 0.05,
      y = (conf.high + conf.low) / 2 + 0.06,    
      label = signif
    ),
    position = position_dodge(width = 0.6),
    size = 10,
    show.legend = FALSE,
    lineheight = 0.3
  ) +
  labs(
    x = "DID × Four-category Stewardship",
    y = "Coefficients",
    color = "",
    # shape = "Significance"
  ) +
  scale_x_discrete(
    limits = c("did41", "did42", "did43", "did44"),
    labels = c(
      "did41" = "1/4",
      "did42" = "2/4",
      "did43" = "3/4",
      "did44" = "4/4"
    )
  ) +
  scale_y_continuous(limits = c(-1.2, 1.2)) +
  annotate(
    "text",
    x = Inf,
    y = -Inf,
    label = "Observations: 24426",
    hjust = 1.02,
    vjust = -0.8,
    size = 5
  ) +
  scale_color_manual(values = c(
    "violent" = "#4E79A7",
    "property" = "#B07AA1",
    "total crime" = "#9CBA43"
  )) +
  # guides(
  #   color = guide_legend(order = 1),
  #   shape = guide_legend(order = 2)
  # ) +
  theme(
    axis.text = element_text(size = 16),
    axis.title = element_text(size = 18),
    axis.line = element_line(linewidth = 0.8),
    axis.ticks = element_line(linewidth = 1),
    panel.background = element_rect(fill = "white"),
    panel.grid = element_blank(),
    legend.position = c(0.25, 0.05),
    legend.text = element_text(size = 16),
    legend.direction = "horizontal"
    # legend.title = element_text(size = 16)
  )


ggsave("E:/did_process/figures/p_steward3.png",plot = p_steward3, width = 9, height = 7, dpi = 300)

#Intensity grouping coefficient Images-------------------------------------------
#tertile-------------------------------------------------------------------------
coef_nb_inten_v2 <- as.data.frame(coef(summary(mod_did_nb_inten_v2))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_inten_v2_var <- coef_nb_inten_v2%>%
  filter(
    term == "did31" | term == "did32" | term == "did33"
  )%>%
  mutate(
    crime_type = "violent",
    model = "nb_inten_v2",
    signif = cut(
      p.value, 
      breaks = c(0, 0.01, 0.05, 0.1, 1), 
      labels = c("*\n*\n*", "*\n*", "*", "")
    )
  )

coef_nb_inten_p2 <- as.data.frame(coef(summary(mod_did_nb_inten_p2))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_inten_p2_var <- coef_nb_inten_p2%>%
  filter(
    term == "did31" | term == "did32" | term == "did33"
  )%>%
  mutate(
    crime_type = "property",
    model = "nb_inten_p2",
    signif = cut(
      p.value, 
      breaks = c(0, 0.01, 0.05, 0.1, 1), 
      labels = c("*\n*\n*", "*\n*", "*", "")
    )
  )

coef_nb_inten_a2 <- as.data.frame(coef(summary(mod_did_nb_inten_a2))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_inten_a2_var <- coef_nb_inten_a2%>%
  filter(
    term == "did31" | term == "did32" | term == "did33"
  )%>%
  mutate(
    crime_type = "total crime",
    model = "nb_inten_a2",
    signif = cut(
      p.value, 
      breaks = c(0, 0.01, 0.05, 0.1, 1), 
      labels = c("*\n*\n*", "*\n*", "*", "")
    )
  )

#quartile------------------------------------------------------------------------
coef_nb_inten_v3 <- as.data.frame(coef(summary(mod_did_nb_inten_v3))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_inten_v3_var <- coef_nb_inten_v3%>%
  filter(
    term == "did41" | term == "did42" | term == "did43" | term == "did44"
  )%>%
  mutate(
    crime_type = "violent",
    model = "nb_inten_v3",
    signif = cut(
      p.value, 
      breaks = c(0, 0.01, 0.05, 0.1, 1), 
      labels = c("*\n*\n*", "*\n*", "*", "")
    )
  )

coef_nb_inten_p3 <- as.data.frame(coef(summary(mod_did_nb_inten_p3))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_inten_p3_var <- coef_nb_inten_p3%>%
  filter(
    term == "did41" | term == "did42" | term == "did43" | term == "did44"
  )%>%
  mutate(
    crime_type = "property",
    model = "nb_inten_p3",
    signif = cut(
      p.value, 
      breaks = c(0, 0.01, 0.05, 0.1, 1), 
      labels = c("*\n*\n*", "*\n*", "*", "")
    )
  )

coef_nb_inten_a3 <- as.data.frame(coef(summary(mod_did_nb_inten_a3))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_inten_a3_var <- coef_nb_inten_a3%>%
  filter(
    term == "did41" | term == "did42" | term == "did43" | term == "did44"
  )%>%
  mutate(
    crime_type = "total crime",
    model = "nb_inten_a3",
    signif = cut(
      p.value, 
      breaks = c(0, 0.01, 0.05, 0.1, 1), 
      labels = c("*\n*\n*", "*\n*", "*", "")
    )
  )

#Draw----------------------------------------------------------------------------
#tertile-------------------------------------------------------------------------
coef_intensity2 <- rbind(
  coef_nb_inten_v2_var,
  coef_nb_inten_p2_var,
  coef_nb_inten_a2_var
)

coef_intensity2 <- coef_intensity2%>%mutate(
  crime_type = factor(crime_type, levels = c("violent", "property", "total crime")),
  term = factor(term, levels = c("did31", "did32", "did33")),
)

p_intensity2 <- ggplot(coef_intensity2, aes(x = term, y = estimate, color = crime_type)) +
  geom_point(
    position = position_dodge(width = 0.6),
    size = 4
  ) +
  geom_errorbar(
    aes(ymin = conf.low, ymax = conf.high),
    position = position_dodge(width = 0.6),
    width = 0.1,
    linewidth = 1
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dotted"
  ) +
  geom_text(
    aes(
      x = as.numeric(factor(term)) - 0.05,
      y = (conf.high + conf.low) / 2 + 0.06,   
      label = signif
    ),
    position = position_dodge(width = 0.6),
    size = 10,
    show.legend = FALSE,
    lineheight = 0.3
  ) +
  labs(
    x = "DID × Three-category Intensity",
    y = "Coefficients",
    color = "",
    # shape = "Significance"
  ) +
  scale_x_discrete(
    limits = c("did31", "did32", "did33"),
    labels = c(
      "did31" = "1/3",
      "did32" = "2/3",
      "did33" = "3/3"
    )
  ) +
  scale_y_continuous(limits = c(-1.2, 1.2)) +
  annotate(
    "text",
    x = Inf,
    y = -Inf,
    label = "Observations: 24426",
    hjust = 1.02,
    vjust = -0.8,
    size = 5
  ) +
  scale_color_manual(values = c(
    "violent" = "#4E79A7",
    "property" = "#B07AA1",
    "total crime" = "#9CBA43"
  )) +
  # guides(
  #   color = guide_legend(order = 1),
  #   shape = guide_legend(order = 2)
  # ) +
  theme(
    axis.text = element_text(size = 16),
    axis.title = element_text(size = 18),
    axis.line = element_line(linewidth = 0.8),
    axis.ticks = element_line(linewidth = 1),
    panel.background = element_rect(fill = "white"),
    panel.grid = element_blank(),
    legend.position = c(0.25, 0.05),
    legend.text = element_text(size = 16),
    legend.direction = "horizontal"
    # legend.title = element_text(size = 16)
  )

ggsave("E:/did_process/figures/p_intensity2.png",plot = p_intensity2, width = 9, height = 7, dpi = 300)

#quartile------------------------------------------------------------------------
coef_intensity3 <- rbind(
  coef_nb_inten_v3_var,
  coef_nb_inten_p3_var,
  coef_nb_inten_a3_var
)

coef_intensity3 <- coef_intensity3%>%mutate(
  crime_type = factor(crime_type, levels = c("violent", "property", "total crime")),
  term = factor(term, levels = c("did41", "did42", "did43", "did44")),
)

p_intensity3 <- ggplot(coef_intensity3, aes(x = term, y = estimate, color = crime_type)) +
  geom_point(
    position = position_dodge(width = 0.6),
    size = 4
  ) +
  geom_errorbar(
    aes(ymin = conf.low, ymax = conf.high),
    position = position_dodge(width = 0.6),
    width = 0.1,
    linewidth = 1
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dotted"
  ) +
  geom_text(
    aes(
      x = as.numeric(factor(term)) - 0.05,
      y = (conf.high + conf.low) / 2 + 0.06,    
      label = signif
    ),
    position = position_dodge(width = 0.6),
    size = 10,
    show.legend = FALSE,
    lineheight = 0.3
  ) +
  labs(
    x = "DID × Four-category Intensity",
    y = "Coefficients",
    color = "",
    # shape = "Significance"
  ) +
  scale_x_discrete(
    limits = c("did41", "did42", "did43", "did44"),
    labels = c(
      "did41" = "1/4",
      "did42" = "2/4",
      "did43" = "3/4",
      "did44" = "4/4"
    )
  ) +
  scale_y_continuous(limits = c(-1.2, 1.2)) +
  annotate(
    "text",
    x = Inf,
    y = -Inf,
    label = "Observations: 24426",
    hjust = 1.02,
    vjust = -0.8,
    size = 5
  ) +
  scale_color_manual(values = c(
    "violent" = "#4E79A7",
    "property" = "#B07AA1",
    "total crime" = "#9CBA43"
  )) +
  # guides(
  #   color = guide_legend(order = 1),
  #   shape = guide_legend(order = 2)
  # ) +
  theme(
    axis.text = element_text(size = 16),
    axis.title = element_text(size = 18),
    axis.line = element_line(linewidth = 0.8),
    axis.ticks = element_line(linewidth = 1),
    panel.background = element_rect(fill = "white"),
    panel.grid = element_blank(),
    legend.position = c(0.25, 0.05),
    legend.text = element_text(size = 16),
    legend.direction = "horizontal"
    # legend.title = element_text(size = 16)
  )

ggsave("E:/did_process/figures/p_intensity3.png",plot = p_intensity3, width = 9, height = 7, dpi = 300)

#Baseline tree measure coefficient Images----------------------------------------
#nb_hscar------------------------------------------------------------------------
coef_nb_hscar_v <- as.data.frame(coef(summary(mod_did_nb_hscar_v))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_hscar_v_var <- coef_nb_hscar_v%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "violent",
    model = "nb_hscar"
  )

coef_nb_hscar_p <- as.data.frame(coef(summary(mod_did_nb_hscar_p))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_hscar_p_var <- coef_nb_hscar_p%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "property",
    model = "nb_hscar"
  )

coef_nb_hscar_a <- as.data.frame(coef(summary(mod_did_nb_hscar_a))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_hscar_a_var <- coef_nb_hscar_a%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "total crime",
    model = "nb_hscar"
  )

#nb_mscar------------------------------------------------------------------------
coef_nb_mscar_v <- as.data.frame(coef(summary(mod_did_nb_mscar_v))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_mscar_v_var <- coef_nb_mscar_v%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "violent",
    model = "nb_mscar"
  )

coef_nb_mscar_p <- as.data.frame(coef(summary(mod_did_nb_mscar_p))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_mscar_p_var <- coef_nb_mscar_p%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "property",
    model = "nb_mscar"
  )

coef_nb_mscar_a <- as.data.frame(coef(summary(mod_did_nb_mscar_a))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_mscar_a_var <- coef_nb_mscar_a%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "total crime",
    model = "nb_mscar"
  )

#nb_lscar------------------------------------------------------------------------
coef_nb_lscar_v <- as.data.frame(coef(summary(mod_did_nb_lscar_v))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_lscar_v_var <- coef_nb_lscar_v%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "violent",
    model = "nb_lscar"
  )

coef_nb_lscar_p <- as.data.frame(coef(summary(mod_did_nb_lscar_p))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_lscar_p_var <- coef_nb_lscar_p%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "property",
    model = "nb_lscar"
  )

coef_nb_lscar_a <- as.data.frame(coef(summary(mod_did_nb_lscar_a))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_lscar_a_var <- coef_nb_lscar_a%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "total crime",
    model = "nb_lscar"
  )

#Draw----------------------------------------------------------------------------
coef_tree_scar <- rbind(
  coef_nb_hscar_v_var, coef_nb_hscar_p_var, coef_nb_hscar_a_var,
  coef_nb_mscar_v_var, coef_nb_mscar_p_var, coef_nb_mscar_a_var,
  coef_nb_lscar_v_var, coef_nb_lscar_p_var, coef_nb_lscar_a_var
)

coef_tree_scar <- coef_tree_scar%>%mutate(
  crime_type = factor(crime_type, levels = c("violent", "property", "total crime")),
  model = factor(model, levels = c("nb_lscar", "nb_mscar", "nb_hscar")),
  signif = cut(
    p.value, 
    breaks = c(0, 0.01, 0.05, 0.1, 1), 
    labels = c("*\n*\n*", "*\n*", "*", "")
  )
  # x_offset = c(0.8, 1, 1.2, 1.8, 2, 2.2, 2.8, 3, 3.2)
)


p_tree_scar <- ggplot(coef_tree_scar, aes(x = model, y = estimate, color = crime_type)) +
  geom_point(
    position = position_dodge(width = 0.6),
    size=4
  ) +
  geom_errorbar(
    aes(ymin = conf.low, ymax = conf.high),
    position = position_dodge(width = 0.6),
    width = 0.1, 
    linewidth = 1
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dotted"
  ) +
  geom_text(
    aes(
      x = as.numeric(factor(model)) - 0.05,
      y = (conf.high + conf.low) / 2 + 0.06,  
      label = signif,
    ),
    position = position_dodge(width = 0.6),
    size = 10,
    show.legend = FALSE,
    lineheight = 0.3
  ) +
  scale_color_manual(values = c(
    "violent" = "#4E79A7",
    "property" = "#B07AA1",
    "total crime" = "#9CBA43"
  )) +
  scale_x_discrete(
    limits = c(
      "nb_lscar", "nb_mscar", "nb_hscar"
    ),
    labels = c(
      "nb_lscar" = "Low Scarcity",
      "nb_mscar" = "Medium Scarcity",
      "nb_hscar" = "High Scarcity"
    )
  ) +
  scale_y_continuous(limits = c(-1.2, 1.2)) +
  annotate(
    "text",
    x = Inf,
    y = -Inf,
    label = "Observations: Low: 16,614    Middle: 2,358    High: 5,454",
    hjust = 1.02,
    vjust = -0.8,
    size = 5
  ) +
  labs(
    x = "Streets Classification",
    y = "Coefficient of Interaction Terms",
    color = ""
  ) +
  theme(
    axis.line = element_line(linewidth = 0.8),
    axis.text = element_text(size = 16),
    axis.title = element_text(size = 18),
    axis.ticks = element_line(linewidth = 1),
    panel.background = element_rect(fill = "white"),
    panel.grid = element_blank(),
    legend.position = c(0.25,0.05),
    legend.direction = "horizontal",
    # legend.title = element_text(size = 16),
    legend.text = element_text(size = 16)
  )

ggsave("E:/did_process/figures/p_tree_scar.png",plot = p_tree_scar, width = 9, height = 7, dpi = 300)




#Income grouping coefficient Images----------------------------------------------
#low-income----------------------------------------------------------------------
coef_nb_low_v <- as.data.frame(coef(summary(mod_did_nb_low_v))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_low_v_var <- coef_nb_low_v%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "violent",
    model = "nb_low"
  )

coef_nb_low_p <- as.data.frame(coef(summary(mod_did_nb_low_p))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_low_p_var <- coef_nb_low_p%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "property",
    model = "nb_low"
  )

coef_nb_low_a <- as.data.frame(coef(summary(mod_did_nb_low_a))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_low_a_var <- coef_nb_low_a%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "total crime",
    model = "nb_low"
  )

#medium-income-------------------------------------------------------------------
coef_nb_med_v <- as.data.frame(coef(summary(mod_did_nb_med_v))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_med_v_var <- coef_nb_med_v%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "violent",
    model = "nb_med"
  )

coef_nb_med_p <- as.data.frame(coef(summary(mod_did_nb_med_p))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_med_p_var <- coef_nb_med_p%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "property",
    model = "nb_med"
  )

coef_nb_med_a <- as.data.frame(coef(summary(mod_did_nb_med_a))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_med_a_var <- coef_nb_med_a%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "total crime",
    model = "nb_med"
  )

#high-income---------------------------------------------------------------------
coef_nb_high_v <- as.data.frame(coef(summary(mod_did_nb_high_v))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_high_v_var <- coef_nb_high_v%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "violent",
    model = "nb_high"
  )

coef_nb_high_p <- as.data.frame(coef(summary(mod_did_nb_high_p))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_high_p_var <- coef_nb_high_p%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "property",
    model = "nb_high"
  )

coef_nb_high_a <- as.data.frame(coef(summary(mod_did_nb_high_a))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_high_a_var <- coef_nb_high_a%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "total crime",
    model = "nb_high"
  )

#Draw----------------------------------------------------------------------------

coef_income <- rbind(
  coef_nb_low_v_var, coef_nb_low_p_var, coef_nb_low_a_var,
  coef_nb_med_v_var, coef_nb_med_p_var, coef_nb_med_a_var,
  coef_nb_high_v_var, coef_nb_high_p_var, coef_nb_high_a_var
)

coef_income <- coef_income%>%mutate(
  crime_type = factor(crime_type, levels = c("violent", "property", "total crime")),
  model = factor(model, levels = c("nb_low", "nb_med", "nb_high")),
  signif = cut(
    p.value, 
    breaks = c(0, 0.01, 0.05, 0.1, 1), 
    labels = c("*\n*\n*", "*\n*", "*", "")
  )
  # x_offset = c(0.8, 1, 1.2, 1.8, 2, 2.2, 2.8, 3, 3.2)
)

p_income <- ggplot(coef_income, aes(x = model, y = estimate, color = crime_type)) +
  geom_point(
    position = position_dodge(width = 0.6),
    size = 4
  ) +
  geom_errorbar(
    aes(ymin = conf.low, ymax = conf.high),
    position = position_dodge(width = 0.6),
    width = 0.1,
    linewidth = 1
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dotted"
  ) +
  geom_text(
    aes(
      x = as.numeric(factor(model)) - 0.05,
      y = (conf.high + conf.low) / 2 + 0.06,    
      label = signif
    ),
    position = position_dodge(width = 0.6),
    size = 10,
    show.legend = FALSE,
    lineheight = 0.3
  ) +
  labs(
    x = "Income Level",
    y = "Estimated DID Coefficient",
    color = "",
    # shape = "Significance"
  ) +
  scale_x_discrete(
    limits = c("nb_low", "nb_med", "nb_high"),
    labels = c(
      "nb_low" = "Low-income",
      "nb_med" = "Middle-income",
      "nb_high" = "High-income"
    )
  ) +
  scale_y_continuous(limits = c(-1.2, 1.2)) +
  scale_color_manual(values = c(
    "violent" = "#4E79A7",
    "property" = "#B07AA1",
    "total crime" = "#9CBA43"
  )) +
  # guides(
  #   color = guide_legend(order = 1),
  #   shape = guide_legend(order = 2)
  # ) +
  theme(
    axis.text = element_text(size = 16),
    axis.title = element_text(size = 18),
    axis.line = element_line(linewidth = 0.8),
    axis.ticks = element_line(linewidth = 1),
    panel.background = element_rect(fill = "white"),
    panel.grid = element_blank(),
    legend.position = c(0.25, 0.05),
    legend.text = element_text(size = 16),
    legend.direction = "horizontal"
    # legend.title = element_text(size = 16)
  )

ggsave("E:/did_process/figures/p_income.png",plot = p_income, width = 9, height = 7, dpi = 300)


#Racial grouping coefficient Images----------------------------------------------
#White---------------------------------------------------------------------------
coef_nb_White_v <- as.data.frame(coef(summary(mod_did_nb_White_v))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_White_v_var <- coef_nb_White_v%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "violent",
    model = "nb_W"
  )

coef_nb_White_p <- as.data.frame(coef(summary(mod_did_nb_White_p))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_White_p_var <- coef_nb_White_p%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "property",
    model = "nb_W"
  )

coef_nb_White_a <- as.data.frame(coef(summary(mod_did_nb_White_a))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_White_a_var <- coef_nb_White_a%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "total crime",
    model = "nb_W"
  )

#Black---------------------------------------------------------------------------
coef_nb_Black_v <- as.data.frame(coef(summary(mod_did_nb_Black_v))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_Black_v_var <- coef_nb_Black_v%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "violent",
    model = "nb_B"
  )

coef_nb_Black_p <- as.data.frame(coef(summary(mod_did_nb_Black_p))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_Black_p_var <- coef_nb_Black_p%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "property",
    model = "nb_B"
  )

coef_nb_Black_a <- as.data.frame(coef(summary(mod_did_nb_Black_a))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_Black_a_var <- coef_nb_Black_a%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "total crime",
    model = "nb_B"
  )


#Asian---------------------------------------------------------------------------
coef_nb_Asian_v <- as.data.frame(coef(summary(mod_did_nb_Asian_v))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_Asian_v_var <- coef_nb_Asian_v%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "violent",
    model = "nb_A"
  )

coef_nb_Asian_p <- as.data.frame(coef(summary(mod_did_nb_Asian_p))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_Asian_p_var <- coef_nb_Asian_p%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "property",
    model = "nb_A"
  )

coef_nb_Asian_a <- as.data.frame(coef(summary(mod_did_nb_Asian_a))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_Asian_a_var <- coef_nb_Asian_a%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "total crime",
    model = "nb_A"
  )

#Mixed---------------------------------------------------------------------------
coef_nb_Mixed_v <- as.data.frame(coef(summary(mod_did_nb_Mixed_v))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_Mixed_v_var <- coef_nb_Mixed_v%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "violent",
    model = "nb_M"
  )

coef_nb_Mixed_p <- as.data.frame(coef(summary(mod_did_nb_Mixed_p))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_Mixed_p_var <- coef_nb_Mixed_p%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "property",
    model = "nb_M"
  )

coef_nb_Mixed_a <- as.data.frame(coef(summary(mod_did_nb_Mixed_a))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_Mixed_a_var <- coef_nb_Mixed_a%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "total crime",
    model = "nb_M"
  )

#Draw----------------------------------------------------------------------------

coef_race <- rbind(
  coef_nb_White_v_var, coef_nb_White_p_var, coef_nb_White_a_var,
  coef_nb_Black_v_var, coef_nb_Black_p_var, coef_nb_Black_a_var,
  coef_nb_Asian_v_var, coef_nb_Asian_p_var, coef_nb_Asian_a_var,
  coef_nb_Mixed_v_var, coef_nb_Mixed_p_var, coef_nb_Mixed_a_var
)

coef_race <- coef_race%>%mutate(
  crime_type = factor(crime_type, levels = c("violent", "property", "total crime")),
  model = factor(model, levels = c("nb_W", "nb_B", "nb_A", "nb_M")),
  signif = cut(
    p.value, 
    breaks = c(0, 0.01, 0.05, 0.1, 1), 
    labels = c("*\n*\n*", "*\n*", "*", "")
  )
  # x_offset = c(0.8, 1, 1.2, 1.8, 2, 2.2, 2.8, 3, 3.2, 3.8, 4, 4.2)
)

p_race <- ggplot(coef_race, aes(x = model, y = estimate, color = crime_type)) +
  geom_point(
    position = position_dodge(width = 0.6),
    size = 4
  ) +
  geom_errorbar(
    aes(ymin = conf.low, ymax = conf.high),
    position = position_dodge(width = 0.6),
    width = 0.1,
    linewidth = 1
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dotted"
  ) +
  geom_text(
    aes(
      x = as.numeric(factor(model)) - 0.05,
      y = (conf.high + conf.low) / 2 + 0.06,   
      label = signif
    ),
    position = position_dodge(width = 0.6),
    size = 10,
    show.legend = FALSE,
    lineheight = 0.3
  ) +
  labs(
    x = "Race",
    y = "Coefficient of Interaction Terms",
    color = "",
    # shape = "Significance"
  ) +
  scale_x_discrete(
    limits = c("nb_W", "nb_B", "nb_A", "nb_M"),
    labels = c(
      "nb_W" = "White",
      "nb_B" = "Black",
      "nb_A" = "Asian",
      "nb_M" = "Mixed"
    )
  ) +
  scale_y_continuous(limits = c(-1.2, 1.2)) +
  annotate(
    "text",
    x = Inf,
    y = -Inf,
    label = "Observations: White: 9612    Black: 6624    Asian: 1566    Mixed: 6624",
    hjust = 1.02,
    vjust = -0.8,
    size = 5
  ) +
  scale_color_manual(values = c(
    "violent" = "#4E79A7",
    "property" = "#B07AA1",
    "total crime" = "#9CBA43"
  )) +
  # guides(
  #   color = guide_legend(order = 1),
  #   shape = guide_legend(order = 2)
  # ) +
  theme(
    axis.text = element_text(size = 16),
    axis.title = element_text(size = 18),
    axis.line = element_line(linewidth = 0.8),
    axis.ticks = element_line(linewidth = 1),
    panel.background = element_rect(fill = "white"),
    panel.grid = element_blank(),
    legend.position = c(0.25, 0.05),
    legend.text = element_text(size = 16),
    legend.direction = "horizontal"
    # legend.title = element_text(size = 16)
  )

ggsave("E:/did_process/figures/p_race.png",plot = p_race, width = 9, height = 7, dpi = 300)


#Crime grouping coefficient Images-----------------------------------------------
#low-crime-----------------------------------------------------------------------
coef_nb_lc_v <- as.data.frame(coef(summary(mod_did_nb_lc_v))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_lc_v_var <- coef_nb_lc_v%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "violent",
    model = "nb_lc"
  )

coef_nb_lc_p <- as.data.frame(coef(summary(mod_did_nb_lc_p))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_lc_p_var <- coef_nb_lc_p%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "property",
    model = "nb_lc"
  )

coef_nb_lc_a <- as.data.frame(coef(summary(mod_did_nb_lc_a))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_lc_a_var <- coef_nb_lc_a%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "total crime",
    model = "nb_lc"
  )

#medium-crime-----------------------------------------------------------------------
coef_nb_mc_v <- as.data.frame(coef(summary(mod_did_nb_mc_v))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_mc_v_var <- coef_nb_mc_v%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "violent",
    model = "nb_mc"
  )

coef_nb_mc_p <- as.data.frame(coef(summary(mod_did_nb_mc_p))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_mc_p_var <- coef_nb_mc_p%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "property",
    model = "nb_mc"
  )

coef_nb_mc_a <- as.data.frame(coef(summary(mod_did_nb_mc_a))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_mc_a_var <- coef_nb_mc_a%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "total crime",
    model = "nb_mc"
  )

#high-crime-----------------------------------------------------------------------
coef_nb_hc_v <- as.data.frame(coef(summary(mod_did_nb_hc_v))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_hc_v_var <- coef_nb_hc_v%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "violent",
    model = "nb_hc"
  )

coef_nb_hc_p <- as.data.frame(coef(summary(mod_did_nb_hc_p))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_hc_p_var <- coef_nb_hc_p%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "property",
    model = "nb_hc"
  )

coef_nb_hc_a <- as.data.frame(coef(summary(mod_did_nb_hc_a))) %>%
  mutate(
    term = rownames(.),
    conf.low = Estimate - 1.96 * `Std. Error`,
    conf.high = Estimate + 1.96 * `Std. Error`
  ) %>%
  rename(
    estimate = Estimate,
    std.error = `Std. Error`,
    statistic = `z value`,
    p.value = `Pr(>|z|)`
  )

coef_nb_hc_a_var <- coef_nb_hc_a%>%
  filter(term=="did")%>%
  mutate(
    crime_type = "total crime",
    model = "nb_hc"
  )

#Draw----------------------------------------------------------------------------

coef_crime <- rbind(
  coef_nb_hc_v_var, coef_nb_hc_p_var, coef_nb_hc_a_var,
  coef_nb_mc_v_var, coef_nb_mc_p_var, coef_nb_mc_a_var,
  coef_nb_lc_v_var, coef_nb_lc_p_var, coef_nb_lc_a_var
)

coef_crime <- coef_crime%>%mutate(
  crime_type = factor(crime_type, levels = c("violent", "property", "total crime")),
  model = factor(model, levels = c("nb_lc", "nb_mc", "nb_hc")),
  signif = cut(
    p.value, 
    breaks = c(0, 0.01, 0.05, 0.1, 1), 
    labels = c("*\n*\n*", "*\n*", "*", "")
  )
  # x_offset = c(0.8, 1, 1.2, 1.8, 2, 2.2, 2.8, 3, 3.2, 3.8, 4, 4.2)
)

p_crime <- ggplot(coef_crime, aes(x = model, y = estimate, color = crime_type)) +
  geom_point(
    position = position_dodge(width = 0.6),
    size = 4
  ) +
  geom_errorbar(
    aes(ymin = conf.low, ymax = conf.high),
    position = position_dodge(width = 0.6),
    width = 0.1,
    linewidth = 1
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dotted"
  ) +
  geom_text(
    aes(
      x = as.numeric(factor(model)) - 0.05,
      y = (conf.high + conf.low) / 2 + 0.06,   
      label = signif
    ),
    position = position_dodge(width = 0.6),
    size = 10,
    show.legend = FALSE,
    lineheight = 0.3
  ) +
  labs(
    x = "Streets Classification",
    y = "Coefficient of Interaction Terms",
    color = "",
    # shape = "Significance"
  ) +
  scale_x_discrete(
    limits = c("nb_lc", "nb_mc", "nb_hc"),
    labels = c(
      "nb_lc" = "Low baseline crime",
      "nb_mc" = "Medium baseline crime",
      "nb_hc" = "High baseline crime"
    )
  ) +
  scale_y_continuous(limits = c(-1.2, 1.2)) +
  annotate(
    "text",
    x = Inf,
    y = -Inf,
    label = "Observations: Low: 8136    Middle: 8136    HIgh: 8154",
    hjust = 1.02,
    vjust = -0.8,
    size = 5
  ) +
  scale_color_manual(values = c(
    "violent" = "#4E79A7",
    "property" = "#B07AA1",
    "total crime" = "#9CBA43"
  )) +
  # guides(
  #   color = guide_legend(order = 1),
  #   shape = guide_legend(order = 2)
  # ) +
  theme(
    axis.text = element_text(size = 16),
    axis.title = element_text(size = 18),
    axis.line = element_line(linewidth = 0.8),
    axis.ticks = element_line(linewidth = 1),
    panel.background = element_rect(fill = "white"),
    panel.grid = element_blank(),
    legend.position = c(0.25, 0.05),
    legend.text = element_text(size = 16),
    legend.direction = "horizontal"
    # legend.title = element_text(size = 16)
  )

ggsave("E:/did_process/figures/p_crime.png",plot = p_crime, width = 9, height = 7, dpi = 300)



#Heterogeneity+Intensity+Stewardship Analysis: Combining 6 Images----------------
coef_income <- coef_income %>%
  mutate(
    panel = "(A) Income level",
    subgroup = case_when(
      model == "nb_low"  ~ "low",
      model == "nb_med"  ~ "middle",
      model == "nb_high" ~ "high"
    ),
    subgroup = factor(
      subgroup,
      levels = c("low", "middle", "high")
    )
  )

coef_race <- coef_race %>%
  mutate(
    panel = "(B) Race composition",
    subgroup = case_when(
      model == "nb_W" ~ "White",
      model == "nb_B" ~ "Black",
      model == "nb_A" ~ "Asian",
      model == "nb_M" ~ "Mixed"
    ),
    subgroup = factor(
      subgroup,
      levels = c("White", "Black","Asian", "Mixed")
    )
  )

coef_tree_scar <- coef_tree_scar %>%
  mutate(
    panel = "(C) Baseline tree scarcity",
    subgroup = case_when(
      model == "nb_lscar" ~ "low",
      model == "nb_mscar" ~ "middle",
      model == "nb_hscar" ~ "high"
    ),
    subgroup = factor(
      subgroup,
      levels = c("low", "middle", "high")
    )
  )

coef_crime <- coef_crime %>%
  mutate(
    panel = "(D) Baseline arrests level",
    subgroup = case_when(
      model == "nb_lc" ~ "low",
      model == "nb_mc" ~ "middle",
      model == "nb_hc" ~ "high"
    ),
    subgroup = factor(
      subgroup,
      levels = c("low", "middle", "high")
    )
  )

coef_intensity2 <- coef_intensity2 %>%
  mutate(
    panel = "(E) Planting",
    subgroup = case_when(
      term == "did31" ~ "low",
      term == "did32" ~ "middle",
      term == "did33" ~ "high"
    ),
    subgroup = factor(
      subgroup,
      levels = c("low", "middle", "high")
    )
  )

coef_steward2 <- coef_steward2 %>%
  mutate(
    panel = "(F) Stewardship",
    subgroup = case_when(
      term == "did31" ~ "low",
      term == "did32" ~ "middle",
      term == "did33" ~ "high"
    ),
    subgroup = factor(
      subgroup,
      levels = c("low", "middle", "high")
    )
  )


coef_all <- bind_rows(
  coef_income,
  coef_race,
  coef_tree_scar,
  coef_crime,
  coef_intensity2,
  coef_steward2
)


coef_all$panel <- factor(
  coef_all$panel,
  levels = c(
    "(A) Income level",
    "(B) Race composition",
    "(C) Baseline tree scarcity",
    "(D) Baseline arrests level",
    "(E) Planting",
    "(F) Stewardship"
  )
)

sample_note <- data.frame(
  panel = c(
    "(A) Income level",
    "(B) Race composition",
    "(C) Baseline tree scarcity",
    "(D) Baseline arrests level",
    "(E) Planting",
    "(F) Stewardship"
  ),
  label = c(
    "OBS: Low = 8,136; Middle = 8,136; High = 8,154",
    "OBS: White = 9,612; Black = 6,624; Asian = 1,566; Mixed = 6,624",
    "OBS: Low = 16,614; Middle = 2,358; High = 5,454",
    "OBS: Low = 8,136; Middle = 8,136; High = 8,154",
    "OBS: 24,426",
    "OBS: 24,426"
  )
)


p_facet <- ggplot(coef_all, aes(x = subgroup, y = estimate, color = crime_type)) +
  geom_hline(
    yintercept = 0,
    linetype = "dotted",
    linewidth = 0.7,
    color = "grey"
  ) +
  geom_point(
    position = position_dodge(width = 0.6),
    size = 3
  ) +
  geom_errorbar(
    aes(
      ymin = conf.low,
      ymax = conf.high
    ),
    position = position_dodge(width = 0.6),
    width = 0.15,
    linewidth = 0.6
  ) +
  geom_text(
    aes(
      label = signif,
      # y = conf.high + 0.05
      y = (conf.high + conf.low) / 2 + 0.08
    ),
    position = position_dodge(width = 0.6),
    # nudge_x = -0.12,
    hjust = 1.4,
    size = 6,
    show.legend = FALSE,
    lineheight = 0.3
  ) +
  geom_text(
    data = sample_note,
    aes(
      x = Inf,
      y = -Inf,
      label = label
    ),
    inherit.aes = FALSE,
    hjust = 1.05,
    vjust = -0.8,
    size = 3.5,
    color = "black"
  ) +
  facet_wrap(~ panel, scales = "free_x", ncol = 2) +
  scale_y_continuous(limits = c(-1.2, 1.2)) +
  scale_color_manual(
    values = c(
      "violent" = "#4E79A7",
      "property" = "#B07AA1",
      "total crime" = "#9CBA43"
    )
  ) +
  labs(
    x = NULL,
    y = "Estimated DiD Coefficient",
    color = NULL
  ) +
  theme_bw() +
  theme(
    strip.background = element_blank(),
    strip.text = element_text(
      size = 13, 
      face = "bold", 
      hjust = 0, 
      vjust = 0.2, 
      # margin = margin(l = 5)
    ),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(size = 15),
    panel.grid = element_blank(),
    # panel.spacing = unit(1, "lines"),
    axis.line = element_line(linewidth = 0.8),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.text = element_text(size = 12)
  )

p_facet

ggsave("E:/did_process/revise/figures/p_facet.png",plot = p_facet, width = 10, height = 10, dpi = 600)


#intensity+steward: Combining 2 Images-------------------------------------------

coef_intensity3 <- coef_intensity3 %>%
  mutate(
    panel = "(A) DiD × Four-category Planting",
    subgroup = case_when(
      term == "did41" ~ "1/4",
      term == "did42" ~ "2/4",
      term == "did43" ~ "3/4",
      term == "did44" ~ "4/4"
    ),
    subgroup = factor(
      subgroup,
      levels = c("1/4", "2/4","3/4", "4/4")
    )
  )

coef_steward3 <- coef_steward3 %>%
  mutate(
    panel = "(B) DiD × Four-category Stewardship",
    subgroup = case_when(
      term == "did41" ~ "1/4",
      term == "did42" ~ "2/4",
      term == "did43" ~ "3/4",
      term == "did44" ~ "4/4"
    ),
    subgroup = factor(
      subgroup,
      levels = c("1/4", "2/4","3/4", "4/4")
    )
  )


coef_is <- bind_rows(
  coef_intensity3,
  coef_steward3
)


coef_is$panel <- factor(
  coef_is$panel,
  levels = c(
    "(A) DiD × Four-category Planting",
    "(B) DiD × Four-category Stewardship"
  )
)

sample_note_is <- data.frame(
  panel = c(
    "(A) DiD × Four-category Planting",
    "(B) DiD × Four-category Stewardship"
  ),
  label = c(
    "OBS: 24,426",
    "OBS: 24,426"
  )
)

p_combine <- ggplot(coef_is, aes(x = subgroup, y = estimate, color = crime_type)) +
  geom_hline(
    yintercept = 0,
    linetype = "dotted",
    linewidth = 0.7,
    color = "grey"
  ) +
  geom_point(
    position = position_dodge(width = 0.6),
    size = 3
  ) +
  geom_errorbar(
    aes(
      ymin = conf.low,
      ymax = conf.high
    ),
    position = position_dodge(width = 0.6),
    width = 0.15,
    linewidth = 0.6
  ) +
  geom_text(
    aes(
      label = signif,
      # y = conf.high + 0.05
      y = (conf.high + conf.low) / 2 + 0.06
    ),
    position = position_dodge(width = 0.6),
    # nudge_x = -0.12,
    hjust = 1.4,
    size = 6,
    show.legend = FALSE,
    lineheight = 0.3
  ) +
  geom_text(
    data = sample_note_is,
    aes(
      x = Inf,
      y = -Inf,
      label = label
    ),
    inherit.aes = FALSE,
    hjust = 1.05,
    vjust = -0.8,
    size = 3.5,
    color = "black"
  ) +
  facet_wrap(~ panel, scales = "free_x", ncol = 2) +
  scale_y_continuous(limits = c(-0.8, 0.8)) +
  scale_color_manual(
    values = c(
      "violent" = "#4E79A7",
      "property" = "#B07AA1",
      "total crime" = "#9CBA43"
    )
  ) +
  labs(
    x = NULL,
    y = "Estimated DiD Coefficient",
    color = NULL
  ) +
  theme_bw() +
  theme(
    strip.background = element_blank(),
    strip.text = element_text(
      size = 13, 
      face = "bold", 
      hjust = 0, 
      vjust = 0.2, 
      # margin = margin(l = 5)
    ),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(size = 15),
    panel.grid = element_blank(),
    # panel.spacing = unit(1, "lines"),
    axis.line = element_line(linewidth = 0.8),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.text = element_text(size = 12)
  )
              
p_combine

ggsave("E:/did_process/revise/figures/p_combine.png",plot = p_combine, width = 10, height = 4, dpi = 300)
