# this script checks if the Democrat vs. Republican gap in Study 2 comes from partisan strength
## the authors find the branded vs. unbranded difference only among strong partisans,
## so we check if the gap between the parties remains once partisan strength is in the model

# how to read the models in this script:
## the row ending in "unbr_refYes:respondent_partyRepublican" is the gap between the parties (beta_7)
### when strength is also in the model, this is the gap "holding strength constant"

# load the relevant packages for this script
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
#### result: 42% of Democrats and 39% of Republicans are strong partisans (pid_strength)

# version 1: the paper's strength measure (strong_partisan) ---------------------
## strong_partisan only exists for non-leaners in the top (Yes) or bottom (No) third
## of the partisan identity index, so we keep only those people
study2_strength <- study2_party %>% subset(!is.na(strong_partisan))
study2_strength %>% distinct(id) %>% nrow()

## thermometer ratings as DV
### step 1: party only, on the same people as step 2 (so the comparison is fair)
#### result: the gap between the parties is 9.30 (t = 2.14), on the 808 respondents with this measure
study2_party_only_therm_model <- lmer(therm ~ match_party * party_branded_unbr_ref * respondent_party +
                                       vignette_num + (1|id),
                                     data = study2_strength)
study2_party_only_therm_model %>% summary()

### step 2: party and strength in the same model
#### result: the gap is 8.41 (t = 1.96), it remains but is less precise, since only 808 respondents have this measure
study2_party_strength_therm_model <- lmer(therm ~ match_party * party_branded_unbr_ref * respondent_party +
                                           match_party * party_branded_unbr_ref * strong_partisan +
                                           vignette_num + (1|id),
                                         data = study2_strength)
study2_party_strength_therm_model %>% summary()

## social closeness as DV
### step 1: party only, on the same people as step 2
#### result: the gap between the parties is 0.29 (t = 2.23)
study2_party_only_social_close_model <- lmer(social_close ~ match_party * party_branded_unbr_ref * respondent_party +
                                             vignette_num + (1|id),
                                           data = study2_strength)
study2_party_only_social_close_model %>% summary()

### step 2: party and strength in the same model
#### result: the gap is 0.27 (t = 2.10)
study2_party_strength_social_close_model <- lmer(social_close ~ match_party * party_branded_unbr_ref * respondent_party +
                                                 match_party * party_branded_unbr_ref * strong_partisan +
                                                 vignette_num + (1|id),
                                               data = study2_strength)
study2_party_strength_social_close_model %>% summary()

# version 2: strength from the ANES questions (pid_strength) --------------------
## pid_strength exists for everyone (Leaner, Not very strong, Strong), so no one is dropped
## Leaner is the reference group

## thermometer ratings as DV
#### result: the gap between the parties is 7.90 (t = 2.59), it remains with strength in the model
study2_party_pid_strength_therm_model <- lmer(therm ~ match_party * party_branded_unbr_ref * respondent_party +
                                              match_party * party_branded_unbr_ref * pid_strength +
                                              vignette_num + (1|id),
                                            data = study2_party)
study2_party_pid_strength_therm_model %>% summary()

## social closeness as DV
#### result: the gap between the parties is 0.25 (t = 2.76)
study2_party_pid_strength_social_close_model <- lmer(social_close ~ match_party * party_branded_unbr_ref * respondent_party +
                                                    match_party * party_branded_unbr_ref * pid_strength +
                                                    vignette_num + (1|id),
                                                  data = study2_party)
study2_party_pid_strength_social_close_model %>% summary()

# saving the models ------------------------------------------------------------
## the paper reports the version 2 thermometer result in the text
save(study2_party_only_therm_model, study2_party_strength_therm_model,
     study2_party_only_social_close_model, study2_party_strength_social_close_model,
     study2_party_pid_strength_therm_model, study2_party_pid_strength_social_close_model,
     file = "output/models/composition_models.RData")
