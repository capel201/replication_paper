# this script tests if the main result differs for Democrats and Republicans

# the question: does the paper's evidence hold for both Democratic and Republican respondents?
## the paper argues that party-branded policies shrink the party effect MORE than
## unbranded policies, because branded policies signal partisan identity

# this script runs two kinds of comparisons for each study:
## A. each policy condition vs. no policy: how much does the party effect shrink when a policy is shown?
## B. branded vs. unbranded policy: does a branded policy shrink the party effect more than
##    an unbranded one? (this is the paper's key comparison, e.g. "Difference = 6.03" in Study 2)

# how to read the models in this script:
## match_party = Yes means the person in the vignette is from the respondent's party
## the "match_partyYes" row is the party effect in the reference policy condition
### in A models the reference is No Policy, in B models the reference is the unbranded policy
## the "match_partyYes:..." rows are how much that party effect changes in the other conditions
## in the 3-way models, the rows ending in ":respondent_partyRepublican" are the
## difference between Republicans and Democrats (Democrats are the reference group)
## lme4 does not print p-values: a t value above 1.96 (or below -1.96) means p < .05

# load packages for this script
# install.packages(c("lme4", "tidyverse"))
library(lme4)
library(tidyverse)

# study 2 ----------------------------------------------------------------------
## load the data for study 2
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
study2_dem_therm_model <- lmer(therm ~ match_party * party_branded + vignette_num + (1|id),
                               data = study2_party %>% subset(respondent_party == "Democrat"))
study2_dem_therm_model %>% summary()

### republicans only
study2_rep_therm_model <- lmer(therm ~ match_party * party_branded + vignette_num + (1|id),
                               data = study2_party %>% subset(respondent_party == "Republican"))
study2_rep_therm_model %>% summary()

### testing the difference between Democrats and Republicans (3-way interaction)
study2_asym_therm_model <- lmer(therm ~ match_party * party_branded * respondent_party +
                                  vignette_num + (1|id),
                                data = study2_party)
study2_asym_therm_model %>% summary()

## A. social closeness as DV, each policy vs. no policy
### democrats only
study2_dem_social_close_model <- lmer(social_close ~ match_party * party_branded + vignette_num + (1|id),
                                     data = study2_party %>% subset(respondent_party == "Democrat"))
study2_dem_social_close_model %>% summary()

### republicans only
study2_rep_social_close_model <- lmer(social_close ~ match_party * party_branded + vignette_num + (1|id),
                                     data = study2_party %>% subset(respondent_party == "Republican"))
study2_rep_social_close_model %>% summary()

### testing the difference between Democrats and Republicans
study2_asym_social_close_model <- lmer(social_close ~ match_party * party_branded * respondent_party +
                                        vignette_num + (1|id),
                                      data = study2_party)
study2_asym_social_close_model %>% summary()

## B. thermometer ratings as DV, branded vs. unbranded
### democrats only
study2_dem_therm_branded_gap_model <- lmer(therm ~ match_party * party_branded_unbr_ref + vignette_num + (1|id),
                                          data = study2_party %>% subset(respondent_party == "Democrat"))
study2_dem_therm_branded_gap_model %>% summary()

### republicans only
study2_rep_therm_branded_gap_model <- lmer(therm ~ match_party * party_branded_unbr_ref + vignette_num + (1|id),
                                          data = study2_party %>% subset(respondent_party == "Republican"))
study2_rep_therm_branded_gap_model %>% summary()

### testing the difference between Democrats and Republicans
study2_asym_therm_branded_gap_model <- lmer(therm ~ match_party * party_branded_unbr_ref * respondent_party +
                                             vignette_num + (1|id),
                                           data = study2_party)
study2_asym_therm_branded_gap_model %>% summary()

## B. social closeness as DV, branded vs. unbranded
### democrats only
study2_dem_social_close_branded_gap_model <- lmer(social_close ~ match_party * party_branded_unbr_ref + vignette_num + (1|id),
                                                data = study2_party %>% subset(respondent_party == "Democrat"))
study2_dem_social_close_branded_gap_model %>% summary()

### republicans only
study2_rep_social_close_branded_gap_model <- lmer(social_close ~ match_party * party_branded_unbr_ref + vignette_num + (1|id),
                                                data = study2_party %>% subset(respondent_party == "Republican"))
study2_rep_social_close_branded_gap_model %>% summary()

### testing the difference between Democrats and Republicans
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
study3_dem_therm_model <- lmer(therm ~ match_party * party_branded + vignette_num + (1|id),
                               data = study3_clean %>% subset(respondent_party == "Democrat"))
study3_dem_therm_model %>% summary()

### republicans only
study3_rep_therm_model <- lmer(therm ~ match_party * party_branded + vignette_num + (1|id),
                               data = study3_clean %>% subset(respondent_party == "Republican"))
study3_rep_therm_model %>% summary()

### testing the difference between Democrats and Republicans
study3_asym_therm_model <- lmer(therm ~ match_party * party_branded * respondent_party +
                                  vignette_num + (1|id),
                                data = study3_clean)
study3_asym_therm_model %>% summary()

## B. thermometer ratings as DV, branded vs. unbranded
### democrats only
study3_dem_therm_branded_gap_model <- lmer(therm ~ match_party * party_branded_unbr_ref + vignette_num + (1|id),
                                          data = study3_clean %>% subset(respondent_party == "Democrat"))
study3_dem_therm_branded_gap_model %>% summary()

### republicans only
study3_rep_therm_branded_gap_model <- lmer(therm ~ match_party * party_branded_unbr_ref + vignette_num + (1|id),
                                          data = study3_clean %>% subset(respondent_party == "Republican"))
study3_rep_therm_branded_gap_model %>% summary()

### testing the difference between Democrats and Republicans
study3_asym_therm_branded_gap_model <- lmer(therm ~ match_party * party_branded_unbr_ref * respondent_party +
                                             vignette_num + (1|id),
                                           data = study3_clean)
study3_asym_therm_branded_gap_model %>% summary()

# saving the models to make the tables later ------------------------------------
## A models: each policy vs. no policy
save(study2_dem_therm_model, study2_rep_therm_model, study2_asym_therm_model,
     study2_dem_social_close_model, study2_rep_social_close_model, study2_asym_social_close_model,
     study3_dem_therm_model, study3_rep_therm_model, study3_asym_therm_model,
     file = "output/models/party_asymmetry_models.RData")

## B models: branded vs. unbranded
save(study2_dem_therm_branded_gap_model, study2_rep_therm_branded_gap_model, study2_asym_therm_branded_gap_model,
     study2_dem_social_close_branded_gap_model, study2_rep_social_close_branded_gap_model,
     study2_asym_social_close_branded_gap_model,
     study3_dem_therm_branded_gap_model, study3_rep_therm_branded_gap_model, study3_asym_therm_branded_gap_model,
     file = "output/models/party_asymmetry_branded_gap_models.RData")
