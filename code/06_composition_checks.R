# this script checks if the Democrat vs. Republican gap is really about party,
# or about other differences between Democratic and Republican respondents

# part 1 (this version): party vs. strength of partisanship, Study 2
## the paper already showed that the branded vs. unbranded difference is larger
## for strong partisans than for weak partisans
## so we check: does the Democrat vs. Republican gap survive once strength is in the model?

# how to read the models in this script:
## like the B models in 04_party_asymmetry.R, the reference policy is the unbranded policy
## so match_partyYes:party_branded_unbr_refYes = the branded vs. unbranded difference (for Democrats, weak partisans)
## the row ending in ":respondent_partyRepublican" = how different Republicans are
## the row ending in ":strong_partisanYes" (or ":pid_strength...") = how different strong partisans are
## when both are in the same model, each one is the difference "holding the other constant"
## lme4 does not print p-values: a t value above 1.96 (or below -1.96) means p < .05

# load packages for this script
# install.packages(c("lme4", "tidyverse"))
library(lme4)
library(tidyverse)

# preparing the study 2 data ---------------------------------------------------
## load the clean data for study 2, created by 01_clean_data.R
load("output/data/study2_clean.RData")

## keeping only the vignettes where the party was shown, like the original models
study2_party <- study2_clean %>% subset(party_pres == "Yes")

## setting the unbranded policy ("No") as the reference, like the B models in 04
study2_party$party_branded_unbr_ref <- study2_party$party_branded %>% relevel(ref = "No")

## are Democrats and Republicans equally strong partisans? (counting people, not rows)
### distinct(id) keeps one row per respondent
study2_people <- study2_party %>% distinct(id, .keep_all = TRUE)
table(study2_people$respondent_party, study2_people$strong_partisan, useNA = "ifany")
table(study2_people$respondent_party, study2_people$pid_strength, useNA = "ifany")

# version 1: the paper's strength measure (strong_partisan) ---------------------
## strong_partisan only exists for non-leaners in the top (Yes) or bottom (No) third
## of the partisan identity index, so we keep only those people
study2_strength <- study2_party %>% subset(!is.na(strong_partisan))
study2_strength %>% distinct(id) %>% nrow()

## thermometer ratings as DV
### step 1: party only, on the same people as step 2 (so the comparison is fair)
study2_party_only_therm_model <- lmer(therm ~ match_party * party_branded_unbr_ref * respondent_party +
                                       vignette_num + (1|id),
                                     data = study2_strength)
study2_party_only_therm_model %>% summary()

### step 2: party and strength in the same model
study2_party_strength_therm_model <- lmer(therm ~ match_party * party_branded_unbr_ref * respondent_party +
                                           match_party * party_branded_unbr_ref * strong_partisan +
                                           vignette_num + (1|id),
                                         data = study2_strength)
study2_party_strength_therm_model %>% summary()

## social closeness as DV
### step 1: party only, on the same people as step 2
study2_party_only_social_close_model <- lmer(social_close ~ match_party * party_branded_unbr_ref * respondent_party +
                                             vignette_num + (1|id),
                                           data = study2_strength)
study2_party_only_social_close_model %>% summary()

### step 2: party and strength in the same model
study2_party_strength_social_close_model <- lmer(social_close ~ match_party * party_branded_unbr_ref * respondent_party +
                                                 match_party * party_branded_unbr_ref * strong_partisan +
                                                 vignette_num + (1|id),
                                               data = study2_strength)
study2_party_strength_social_close_model %>% summary()

# version 2: strength from the ANES questions (pid_strength) --------------------
## pid_strength exists for everyone (Leaner, Not very strong, Strong), so no one is dropped
## Leaner is the reference group

## thermometer ratings as DV
study2_party_pid_strength_therm_model <- lmer(therm ~ match_party * party_branded_unbr_ref * respondent_party +
                                              match_party * party_branded_unbr_ref * pid_strength +
                                              vignette_num + (1|id),
                                            data = study2_party)
study2_party_pid_strength_therm_model %>% summary()

## social closeness as DV
study2_party_pid_strength_social_close_model <- lmer(social_close ~ match_party * party_branded_unbr_ref * respondent_party +
                                                    match_party * party_branded_unbr_ref * pid_strength +
                                                    vignette_num + (1|id),
                                                  data = study2_party)
study2_party_pid_strength_social_close_model %>% summary()

# saving the models to make the tables later ------------------------------------
save(study2_party_only_therm_model, study2_party_strength_therm_model,
     study2_party_only_social_close_model, study2_party_strength_social_close_model,
     study2_party_pid_strength_therm_model, study2_party_pid_strength_social_close_model,
     file = "output/models/composition_models.RData")
