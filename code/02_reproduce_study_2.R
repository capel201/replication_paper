# this script reproduces the results from Study 2

# load packages for this script
# install.packages(c("lme4", "tidyverse"))
library(lme4)
library(tidyverse)

# load the clean data for study 2, created by 01_clean_data.R
load("output/data/study2_clean.RData")

# main analyses ----------------------------------------------------------------
## thermometer ratings as DV
### question: how much does the effect of sharing a party shrink when a policy is shown?
### match_party * policy_pres: both variables + their interaction (the change in the party effect when no policy vs policy)
### vignette_num: adjusts for the vignette being seen 1st, 2nd or 3rd
### (1|id) gives each respondent their own baseline, because each person has 3 rows

### branded model: people told the party, branded policy vs. no policy
#### result: party effect starts at 21.14 and drops by 12.14 (57%)
branded_therm_model <- lmer(therm ~ match_party * policy_pres + vignette_num + (1|id), 
                            data = study2_clean %>% subset(party_pres == "Yes" &
                                                            policy_type != "Unbranded"))
branded_therm_model %>% summary()

### unbranded model: same model, people told the party, unbranded policy vs. no policy
#### result: party effect starts at 21.05 and drops by 6.01 (29%)
unbranded_therm_model <-
  lmer(therm ~ match_party * policy_pres + vignette_num + (1|id),
       data = study2_clean %>% subset(party_pres == "Yes" &
                                       (policy_type == "Unbranded" | 
                                          policy_type == "No Policy")))
unbranded_therm_model %>% summary()

### difference between unbranded vs. party-branded issues' effects
#### keeps all 3 groups to test if the two drops are different
#### result: party effect is 6.03 smaller with a branded policy than an unbranded one (SE 1.47)
interact_therm_model <- lmer(therm ~ match_party * party_branded + vignette_num + (1|id),
                             data = study2_clean %>% subset(party_pres == "Yes"))
interact_therm_model %>% summary()

## social closeness as DV
### same 3 models as above with a new outcome, effects are in points on the 1-4 scale

### branded model
#### result: party effect starts at 0.53 and drops by 0.25 (47%)
branded_social_close_model <- lmer(social_close ~ match_party * policy_pres + 
                                    vignette_num + (1|id), data = study2_clean %>% 
                                    subset(party_pres == "Yes" &
                                             policy_type != "Unbranded"))
branded_social_close_model %>% summary()

### unbranded model
#### result: party effect starts at 0.53 and drops by 0.10 (20%)
unbranded_social_close_model <- lmer(social_close ~ match_party * policy_pres + vignette_num + (1|id), 
                                    data = study2_clean %>% subset(party_pres == "Yes" & 
                                                                    (policy_type == "Unbranded" | policy_type == "No Policy")))
unbranded_social_close_model %>% summary()

### difference between unbranded versus party-branded issues' effects
#### result: party effect is 0.14 smaller with a branded policy than an unbranded one (SE 0.04)
interact_social_close_model <- lmer(social_close ~ match_party * party_branded + 
                                     vignette_num + (1|id), data = study2_clean %>% 
                                     subset(party_pres == "Yes"))
interact_social_close_model %>% summary()

# effect differences between strong and weak partisans ------------------------
## thermometer ratings as DV
### the article reports these two numbers (12.58 and 0.79), we check that we get the same
#### result: party effect is 12.58 smaller with a branded policy than an unbranded one for strong partisans
strong_partisan_interact_therm_model <- lmer(therm ~ match_party * party_branded +
                                              vignette_num + (1|id), data = study2_clean %>% 
                                              subset(party_pres == "Yes" & 
                                                       strong_partisan == "Yes"))
strong_partisan_interact_therm_model %>% summary()

#### result: no difference for weak partisans (0.79, SE 2.67)
weak_partisan_interact_therm_model <- lmer(therm ~ match_party * party_branded +
                                            vignette_num + (1|id), data = study2_clean %>% 
                                            subset(party_pres == "Yes" & 
                                                     strong_partisan == "No"))
weak_partisan_interact_therm_model %>% summary()

## social closeness as DV
strong_partisan_interact_social_close_model <- 
  lmer(social_close ~ match_party * party_branded + vignette_num + (1|id),
       data = study2_clean %>% subset(party_pres == "Yes" & strong_partisan == "Yes"))
strong_partisan_interact_social_close_model %>% summary()

weak_partisan_interact_social_close_model <- lmer(social_close ~ match_party * party_branded + 
                                                  vignette_num + (1|id), data = study2_clean %>% 
                                                  subset(party_pres == "Yes" & strong_partisan == "No"))
weak_partisan_interact_social_close_model %>% summary()

# saving the models for the reproduction table (07_tables_reproduction.R) ------
save(interact_therm_model, interact_social_close_model,
     branded_therm_model, unbranded_therm_model,
     branded_social_close_model, unbranded_social_close_model,
     file = "output/models/study2_models.RData")
