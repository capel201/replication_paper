# this script tests if the main result differs for Democrats and Republicans

# the plan, for each study:
## A. each policy vs. no policy: how much does the party effect drop when a policy is shown?
## B. branded vs. unbranded policy: does a branded policy make the party effect drop more?
### B is the paper's key comparison (e.g. "Difference = 6.03" in Study 2)

# how to read the models in this script:
## "match_partyYes" is the party effect in the reference condition (A: No Policy, B: unbranded)
## rows ending in ":respondent_partyRepublican" are the Republican minus Democrat difference

# load the relevant packages for this script
# install.packages(c("lme4", "tidyverse"))
library(lme4)
library(tidyverse)

# study 2 ----------------------------------------------------------------------
## load the clean data for study 2, created by 01_clean_data.R
load("output/data/study2_clean.RData")

## keeping only the vignettes where the party was shown, like the original models
### respondent_party (Democrat / Republican) was created in 01_clean_data.R
study2_party <- study2_clean %>% subset(party_pres == "Yes")
table(study2_party$respondent_party, useNA = "ifany")

## setting "No Policy" as the reference for party_branded (for the A models)
### party_branded has 3 groups: No Policy, No (unbranded policy), Yes (branded policy)
### with No Policy as reference, the interactions are the drop from the no-policy party effect
study2_party$party_branded <- study2_party$party_branded %>% relevel(ref = "No Policy")

## creating a copy of party_branded with the unbranded policy as the reference (for the B models)
### with "No" (unbranded) as reference, match_partyYes:party_branded_unbr_refYes is the
### difference between the branded and the unbranded policy, like the paper's 6.03
study2_party$party_branded_unbr_ref <- study2_party$party_branded %>% relevel(ref = "No")

## A. thermometer ratings as DV, each policy vs. no policy
### democrats only
#### result: party effect is 23.15, drops by 5.74 (25%) with an unbranded policy and by 15.03 (65%) with a branded one
study2_dem_therm_model <- lmer(therm ~ match_party * party_branded + vignette_num + (1|id),
                               data = study2_party %>% subset(respondent_party == "Democrat"))
study2_dem_therm_model %>% summary()

### republicans only
#### result: party effect is 17.64, drops by 7.06 (40%) with an unbranded policy and by 7.52 (43%) with a branded one
study2_rep_therm_model <- lmer(therm ~ match_party * party_branded + vignette_num + (1|id),
                               data = study2_party %>% subset(respondent_party == "Republican"))
study2_rep_therm_model %>% summary()

### testing the difference between Democrats and Republicans (3-way interaction)
#### result: with no policy, the party effect is 5.53 smaller for Republicans (t = -1.87, not significant)
study2_asym_therm_model <- lmer(therm ~ match_party * party_branded * respondent_party +
                                  vignette_num + (1|id),
                                data = study2_party)
study2_asym_therm_model %>% summary()

## A. social closeness as DV, each policy vs. no policy
### democrats only
#### result: party effect is 0.61, drops by 0.10 with an unbranded policy and by 0.34 with a branded one
study2_dem_social_close_model <- lmer(social_close ~ match_party * party_branded + vignette_num + (1|id),
                                     data = study2_party %>% subset(respondent_party == "Democrat"))
study2_dem_social_close_model %>% summary()

### republicans only
#### result: party effect is 0.38, drops by 0.11 with an unbranded policy and by 0.08 with a branded one
study2_rep_social_close_model <- lmer(social_close ~ match_party * party_branded + vignette_num + (1|id),
                                     data = study2_party %>% subset(respondent_party == "Republican"))
study2_rep_social_close_model %>% summary()

### testing the difference between Democrats and Republicans
#### result: with no policy, the party effect is 0.23 smaller for Republicans (t = -2.62)
study2_asym_social_close_model <- lmer(social_close ~ match_party * party_branded * respondent_party +
                                        vignette_num + (1|id),
                                      data = study2_party)
study2_asym_social_close_model %>% summary()

## B. thermometer ratings as DV, branded vs. unbranded
### democrats only
#### result: the party effect is 9.28 smaller with a branded policy than an unbranded one (t = -4.90)
study2_dem_therm_branded_gap_model <- lmer(therm ~ match_party * party_branded_unbr_ref + vignette_num + (1|id),
                                          data = study2_party %>% subset(respondent_party == "Democrat"))
study2_dem_therm_branded_gap_model %>% summary()

### republicans only
#### result: almost no difference between branded and unbranded policies (-0.46, t = -0.20)
study2_rep_therm_branded_gap_model <- lmer(therm ~ match_party * party_branded_unbr_ref + vignette_num + (1|id),
                                          data = study2_party %>% subset(respondent_party == "Republican"))
study2_rep_therm_branded_gap_model %>% summary()

### testing the difference between Democrats and Republicans
#### result: the branded vs. unbranded gap is 8.84 points smaller for Republicans (t = 2.88), this is beta_7 in the paper
study2_asym_therm_branded_gap_model <- lmer(therm ~ match_party * party_branded_unbr_ref * respondent_party +
                                             vignette_num + (1|id),
                                           data = study2_party)
study2_asym_therm_branded_gap_model %>% summary()

## B. social closeness as DV, branded vs. unbranded
### democrats only
#### result: the party effect is 0.24 smaller with a branded policy than an unbranded one (t = -4.36)
study2_dem_social_close_branded_gap_model <- lmer(social_close ~ match_party * party_branded_unbr_ref + vignette_num + (1|id),
                                                data = study2_party %>% subset(respondent_party == "Democrat"))
study2_dem_social_close_branded_gap_model %>% summary()

### republicans only
#### result: no difference between branded and unbranded policies (0.03, t = 0.45)
study2_rep_social_close_branded_gap_model <- lmer(social_close ~ match_party * party_branded_unbr_ref + vignette_num + (1|id),
                                                data = study2_party %>% subset(respondent_party == "Republican"))
study2_rep_social_close_branded_gap_model %>% summary()

### testing the difference between Democrats and Republicans
#### result: the branded vs. unbranded gap is 0.27 smaller for Republicans (t = 3.02)
study2_asym_social_close_branded_gap_model <- lmer(social_close ~ match_party * party_branded_unbr_ref * respondent_party +
                                                   vignette_num + (1|id),
                                                 data = study2_party)
study2_asym_social_close_branded_gap_model %>% summary()

# study 3 ----------------------------------------------------------------------
## load the clean data for study 3, created by 01_clean_data.R
### no subset needed, the party was always shown in study 3
### in study 3, all issues are unbranded, but some respondents were TOLD where the parties stand
### party_branded = Yes means the issue was branded this way, No means it was not
load("output/data/study3_clean.RData")
table(study3_clean$respondent_party, useNA = "ifany")

## setting "No Policy" as the reference (for the A models)
study3_clean$party_branded <- study3_clean$party_branded %>% relevel(ref = "No Policy")

## creating a copy with the unbranded policy as the reference (for the B models)
study3_clean$party_branded_unbr_ref <- study3_clean$party_branded %>% relevel(ref = "No")

## A. thermometer ratings as DV (study 3 only has the thermometer), each policy vs. no policy
### democrats only
#### result: party effect is 21.46, drops by 9.81 (46%) with an unbranded policy and by 13.85 (65%) with a branded one
study3_dem_therm_model <- lmer(therm ~ match_party * party_branded + vignette_num + (1|id),
                               data = study3_clean %>% subset(respondent_party == "Democrat"))
study3_dem_therm_model %>% summary()

### republicans only
#### result: party effect is 11.42, drops by 2.31 (20%) with an unbranded policy and by 4.24 (37%) with a branded one
study3_rep_therm_model <- lmer(therm ~ match_party * party_branded + vignette_num + (1|id),
                               data = study3_clean %>% subset(respondent_party == "Republican"))
study3_rep_therm_model %>% summary()

### testing the difference between Democrats and Republicans
#### result: with no policy, the party effect is 9.97 smaller for Republicans (t = -3.81)
study3_asym_therm_model <- lmer(therm ~ match_party * party_branded * respondent_party +
                                  vignette_num + (1|id),
                                data = study3_clean)
study3_asym_therm_model %>% summary()

## B. thermometer ratings as DV, branded vs. unbranded
### democrats only
#### result: the party effect is 4.04 smaller with a branded policy than an unbranded one (t = -1.82, p = 0.07)
study3_dem_therm_branded_gap_model <- lmer(therm ~ match_party * party_branded_unbr_ref + vignette_num + (1|id),
                                          data = study3_clean %>% subset(respondent_party == "Democrat"))
study3_dem_therm_branded_gap_model %>% summary()

### republicans only
#### result: the party effect is 1.93 smaller with a branded policy (t = -0.65, not significant)
study3_rep_therm_branded_gap_model <- lmer(therm ~ match_party * party_branded_unbr_ref + vignette_num + (1|id),
                                          data = study3_clean %>% subset(respondent_party == "Republican"))
study3_rep_therm_branded_gap_model %>% summary()

### testing the difference between Democrats and Republicans
#### result: the gap is 2.03 points smaller for Republicans (t = 0.55, not significant)
study3_asym_therm_branded_gap_model <- lmer(therm ~ match_party * party_branded_unbr_ref * respondent_party +
                                             vignette_num + (1|id),
                                           data = study3_clean)
study3_asym_therm_branded_gap_model %>% summary()

# saving the models for the tables and figures ---------------------------------
## A models: each policy vs. no policy, used by 05_tables_party_asymmetry.R and 08_figures_party_asymmetry.R
save(study2_dem_therm_model, study2_rep_therm_model, study2_asym_therm_model,
     study2_dem_social_close_model, study2_rep_social_close_model, study2_asym_social_close_model,
     study3_dem_therm_model, study3_rep_therm_model, study3_asym_therm_model,
     file = "output/models/party_asymmetry_models.RData")

## B models: branded vs. unbranded, used by 05_tables_party_asymmetry.R (beta_7 table) and 08_figures_party_asymmetry.R
save(study2_dem_therm_branded_gap_model, study2_rep_therm_branded_gap_model, study2_asym_therm_branded_gap_model,
     study2_dem_social_close_branded_gap_model, study2_rep_social_close_branded_gap_model,
     study2_asym_social_close_branded_gap_model,
     study3_dem_therm_branded_gap_model, study3_rep_therm_branded_gap_model, study3_asym_therm_branded_gap_model,
     file = "output/models/party_asymmetry_branded_gap_models.RData")
