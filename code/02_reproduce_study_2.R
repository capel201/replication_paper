# this script is reproducing the results from Studies 2

# load packages for this script
# install.packages(c("lme4", "stargazer", "tidyverse"))
library(lme4)
library(stargazer)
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

# effect differences between strong and weak partisans
## thermometer ratings as DV
strong_partisan_interact_therm_model <- lmer(therm ~ match_party * party_branded +
                                              vignette_num + (1|id), data = study2_clean %>% 
                                              subset(party_pres == "Yes" & 
                                                       strong_partisan == "Yes"))
strong_partisan_interact_therm_model %>% summary()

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

## testing differing effects for strong versus weak partisans
strong_weak_interact_therm_model <- 
  lmer(therm ~ match_party * party_branded * strong_partisan + vignette_num + (1|id),
       data = study2_clean %>% subset(party_pres == "Yes"))
strong_weak_interact_therm_model %>% summary()

strong_weak_interact_social_close_model <- 
  lmer(social_close ~ match_party * party_branded * strong_partisan + vignette_num + (1|id),
       data = study2_clean %>% subset(party_pres == "Yes"))
strong_weak_interact_social_close_model %>% summary()

# comparative Effects of Shared Policy Preferences
## dropping occupational licensing, as respondent preferences were measured
## post-treatment, and respondents who didn't see both partisanship and a
## policy preference
study2_match_policy_data <- study2_clean %>% 
  subset(issue != "Occupational Licensing" & party_pres == "Yes" & 
           policy_pres == "Yes")

## unbranded-issue models
study2_party_policy_unbranded_therm_model <- 
  lmer(therm ~ match_party + match_policy + vignette_num + (1|id), 
       data = study2_match_policy_data %>% subset(issue == "Mobile Data" | 
                                                   issue == "Eminent Domain"))
study2_party_policy_unbranded_therm_model %>% summary()

study2_party_policy_unbranded_social_close_model <- 
  lmer(social_close ~ match_party + match_policy + vignette_num + (1|id),
       data = study2_match_policy_data %>% subset(issue == "Mobile Data" | 
                                                   issue == "Eminent Domain"))
study2_party_policy_unbranded_social_close_model %>% summary()

## party-branded issue models
study2_party_policy_branded_therm_model <- 
  lmer(therm ~ match_party + match_policy + vignette_num + (1|id),
       data = study2_match_policy_data %>% subset(issue != "Mobile Data" & 
                                                   issue != "Eminent Domain"))
study2_party_policy_branded_therm_model %>% summary()

study2_party_policy_branded_social_close_model <- 
  lmer(social_close ~ match_party + match_policy + vignette_num + (1|id),
       data = study2_match_policy_data %>% subset(issue != "Mobile Data" & 
                                                   issue != "Eminent Domain"))
study2_party_policy_branded_social_close_model %>% summary()

## creating Appendix E.2
# stargazer(study2_party_policy_unbranded_therm_model, study2_party_policy_branded_therm_model,
#           study2_party_policy_unbranded_social_close_model, study2_party_policy_branded_social_close_model,
#           style = "ajps",
#           covariate.labels = c("MatchParty", "MatchPolicy", "Vignette 2",
#                                "Vignette 3"),
#           column.labels = c("Unbranded Issues", "Party-Branded Issues", 
#                             "Unbranded Issues", "Party-Branded Issues"),
#           dep.var.labels = c("Feeling Thermometer", "Social Closeness"))

# producing tables for Appendix A
## appendix A.1
# stargazer(unbranded_therm_model, branded_therm_model, unbranded_social_close_model, 
#           branded_social_close_model, style = "ajps", 
#           dep.var.labels = c("Thermometer", "Social Closeness"),
#           column.labels = c("Unbranded Issues", "Party-Branded Issues", 
#                             "Unbranded Issues", "Party-Branded Issues"),
#           covariate.labels = c("MatchParty", "PolicyPresent", "Vignette 2", 
#                                "Vignette 3", "MatchParty*PolicyPresent"))

## appendix A.2
### creating re-leveled party_brnaded factor variable
study2_clean$party_branded_relevel <- study2_clean$party_branded %>%
  relevel(ref = "No Policy")

### regenerating models
strong_partisan_interact_therm_model <- 
  lmer(therm ~ match_party * party_branded_relevel + vignette_num + (1|id), 
       data = study2_clean %>% subset(party_pres == "Yes" & strong_partisan == "Yes"))

weak_partisan_interact_therm_model <- 
  lmer(therm ~ match_party * party_branded_relevel + vignette_num + (1|id), 
       data = study2_clean %>% subset(party_pres == "Yes" & strong_partisan == "No"))

strong_partisan_interact_social_close_model <- 
  lmer(social_close ~ match_party * party_branded_relevel + vignette_num + (1|id),
       data = study2_clean %>% subset(party_pres == "Yes" & strong_partisan == "Yes"))

weak_partisan_interact_social_close_model <- 
  lmer(social_close ~ match_party * party_branded_relevel +  vignette_num + (1|id), 
       data = study2_clean %>% subset(party_pres == "Yes" & strong_partisan == "No"))

### Creating table
# stargazer(weak_partisan_interact_therm_model, strong_partisan_interact_therm_model,
#           weak_partisan_interact_social_close_model, strong_partisan_interact_social_close_model,
#           style = "ajps", dep.var.labels = c("Thermometer", "Social Closeness"), 
#           column.labels = c("Weak Partisans", "Strong Partisans", "Weak Partisans",
#                             "Strong Partisans"),
#           covariate.labels = c("MatchParty", "UnbrandedPolicy", "Party-BrandedPolicy",
#                                "Vignette 2", "Vignette 3", "MatchParty*UnbrandedPolicy",
#                                "MatchParty*Party-BrandedPolicy"))

# Prepping Figure 4, to be created in "create_figure4.R"
## Creating models without vignette fixed effects, which margins() can't handle
strong_partisan_unbranded_therm_model <- 
  lmer(therm ~ match_party * policy_pres + (1|id), data = study2_clean %>% 
         subset(party_pres == "Yes" & (policy_type == "Unbranded" | 
                                         policy_type == "No Policy") &
                  strong_partisan == "Yes"))

strong_partisan_branded_therm_model <- 
  lmer(therm ~ match_party * policy_pres + (1|id), data = study2_clean %>% 
         subset(party_pres == "Yes" & policy_type != "Unbranded" & 
                  strong_partisan == "Yes"))

weak_partisan_unbranded_therm_model <- 
  lmer(therm ~ match_party * policy_pres + (1|id), data = study2_clean %>% 
         subset(party_pres == "Yes" & (policy_type == "Unbranded" | 
                                         policy_type == "No Policy") &
                  strong_partisan == "No"))

weak_partisan_branded_therm_model <- 
  lmer(therm ~ match_party * policy_pres + (1|id), data = study2_clean %>% 
         subset(party_pres == "Yes" & policy_type != "Unbranded" & 
                  strong_partisan == "No"))

# saving models to create Figure 4 in "create_figure4.R"
## the branded and unbranded models are also saved for the reproduction table (07_tables_reproduction.R)
save(interact_therm_model, interact_social_close_model,
     strong_partisan_interact_therm_model, weak_partisan_interact_therm_model,
     branded_therm_model, unbranded_therm_model,
     branded_social_close_model, unbranded_social_close_model,
     file = "output/models/study2_models.RData")

