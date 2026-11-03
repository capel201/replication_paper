# Load packages
library(lme4)
library(psych)
library(rio)
library(stargazer)
library(tidyverse)

# Load data
study2_data <- import('study2/study2_data.RData')

# Validating / creating partisan identity index items
## Creating re-scaling function
rescale <- function(x) {(x - min(x, na.rm = T)) / 
    (max(x, na.rm = T) - min(x, na.rm = T))}

## Identifying scale items
partisan_identity_items <- c('party_import', 'party_describe', 'party_weThey', 
                             'party_identify')

## Re-scaling index items
study2_data <- study2_data %>% mutate(across(partisan_identity_items, rescale))

## Checking Cronbach's alpha
study2_data %>% dplyr::select(partisan_identity_items) %>% psych::alpha()

## Constructing index
study2_data$partisan_identity <- study2_data %>% 
  dplyr::select(partisan_identity_items) %>% rowMeans(na.rm = T)

## Creating tertile cutoffs
partisan_identity_tertiles <- 
  study2_data$partisan_identity %>% quantile(c(1/3, 2/3), na.rm = T)

## Creating strong_partisan dummy variable
study2_data <- study2_data %>% mutate(strong_partisan = case_when(
  partisan_identity < partisan_identity_tertiles[1] ~ 0,
  partisan_identity > partisan_identity_tertiles[2] ~ 1
))

study2_data$strong_partisan <- study2_data$strong_partisan %>%
  factor(labels = c('No', 'Yes'))

# Validating / creating social closeness index
## Converting items to numeric
study2_data$be_neighbor <- study2_data$be_neighbor %>% as.numeric()
study2_data$child_marry <- study2_data$child_marry %>% as.numeric()

## Checking correlation
cor(study2_data$be_neighbor, study2_data$child_marry)

## Constructing index
study2_data$social_close <- study2_data %>% dplyr::select(be_neighbor, child_marry) %>%
  rowMeans(na.rm = T)

# Main analyses
## Thermometer ratings as DV
branded_therm_model <- lmer(therm ~ match_party*policy_pres + vignette_num + (1|id), 
                            data = study2_data %>% subset(party_pres == 'Yes' &
                                                            policy_type != 'Unbranded'))
branded_therm_model %>% summary()

unbranded_therm_model <- 
  lmer(therm ~ match_party*policy_pres + vignette_num + (1|id),
       data = study2_data %>% subset(party_pres == 'Yes' &
                                       (policy_type == 'Unbranded' | 
                                          policy_type == 'No Policy')))
unbranded_therm_model %>% summary()

### Difference between unbranded versus party-branded issues' effects
interact_therm_model <- lmer(therm ~ match_party*party_branded + vignette_num + (1|id),
                             data = study2_data %>% subset(party_pres == 'Yes'))
interact_therm_model %>% summary()

## Social closeness as DV
branded_socialClose_model <- lmer(social_close ~ match_party*policy_pres + 
                                    vignette_num + (1|id), data = study2_data %>% 
                                    subset(party_pres == 'Yes' &
                                             policy_type != 'Unbranded'))
branded_socialClose_model %>% summary()

unbranded_socialClose_model <- lmer(social_close ~ match_party*policy_pres + vignette_num + (1|id), 
              data = study2_data %>% subset(party_pres == 'Yes' & 
                         (policy_type == 'Unbranded' | policy_type == 'No Policy')))
unbranded_socialClose_model %>% summary()

### Difference between unbranded versus party-branded issues' effects
interact_socialClose_model <- lmer(social_close ~ match_party*party_branded + 
                                     vignette_num + (1|id), data = study2_data %>% 
                                     subset(party_pres == 'Yes'))
interact_socialClose_model %>% summary()

# Effect differences between strong and weak partisans
## Thermometer ratings as DV
strongPartisan_interact_therm_model <- lmer(therm ~ match_party*party_branded +
                                              vignette_num + (1|id), data = study2_data %>% 
                                              subset(party_pres == 'Yes' & 
                                                       strong_partisan == 'Yes'))
strongPartisan_interact_therm_model %>% summary()

weakPartisan_interact_therm_model <- lmer(therm ~ match_party*party_branded +
                                            vignette_num + (1|id), data = study2_data %>% 
                                            subset(party_pres == 'Yes' & 
                                                     strong_partisan == 'No'))
weakPartisan_interact_therm_model %>% summary()

## Social closeness as DV
strongPartisan_interact_socialClose_model <- 
  lmer(social_close ~ match_party*party_branded + vignette_num + (1|id),
       data = study2_data %>% subset(party_pres == 'Yes' & strong_partisan == 'Yes'))
strongPartisan_interact_socialClose_model %>% summary()

weakPartisan_interact_socialClose_model <- lmer(social_close ~ match_party*party_branded + 
                               vignette_num + (1|id), data = study2_data %>% 
                                 subset(party_pres == 'Yes' & strong_partisan == 'No'))
weakPartisan_interact_socialClose_model %>% summary()

## Testing differing effects for strong versus weak partisans
strongWeak_interact_therm_model <- 
  lmer(therm ~ match_party*party_branded*strong_partisan + vignette_num + (1|id),
                       data = study2_data %>% subset(party_pres == 'Yes'))
strongWeak_interact_therm_model %>% summary()

strongWeak_interact_socialClose_model <- 
  lmer(social_close ~ match_party*party_branded*strong_partisan + vignette_num + (1|id),
                            data = study2_data %>% subset(party_pres == 'Yes'))
strongWeak_interact_socialClose_model %>% summary()

# Comparative Effects of Shared Policy Preferences
## Dropping occupational licensing, as respondent preferences were measured
## post-treatment, and respondents who didn't see both partisanship and a
## policy preference
study2_matchPolicy_data <- study2_data %>% 
  subset(issue != 'Occupational Licensing' & party_pres == 'Yes' & 
           policy_pres == 'Yes')

## Unbranded-issue models
study2_partyPolicy_unbranded_therm_model <- 
  lmer(therm ~ match_party + match_policy + vignette_num + (1|id), 
       data = study2_matchPolicy_data %>% subset(issue == 'Mobile Data' | 
                                                   issue == 'Eminent Domain'))
study2_partyPolicy_unbranded_therm_model %>% summary()

study2_partyPolicy_unbranded_socialClose_model <- 
  lmer(social_close ~ match_party + match_policy + vignette_num + (1|id),
       data = study2_matchPolicy_data %>% subset(issue == 'Mobile Data' | 
                                                   issue == 'Eminent Domain'))
study2_partyPolicy_unbranded_socialClose_model %>% summary()

## Party-branded issue models
study2_partyPolicy_branded_therm_model <- 
  lmer(therm ~ match_party + match_policy + vignette_num + (1|id),
       data = study2_matchPolicy_data %>% subset(issue != 'Mobile Data' & 
                                                   issue != 'Eminent Domain'))
study2_partyPolicy_branded_therm_model %>% summary()

study2_partyPolicy_branded_socialClose_model <- 
  lmer(social_close ~ match_party + match_policy + vignette_num + (1|id),
       data = study2_matchPolicy_data %>% subset(issue != 'Mobile Data' & 
                                                   issue != 'Eminent Domain'))
study2_partyPolicy_branded_socialClose_model %>% summary()

## Creating Appendix E.2
stargazer(study2_partyPolicy_unbranded_therm_model, study2_partyPolicy_branded_therm_model,
          study2_partyPolicy_unbranded_socialClose_model, study2_partyPolicy_branded_socialClose_model,
          style = 'ajps',
          covariate.labels = c('MatchParty', 'MatchPolicy', 'Vignette 2',
                               'Vignette 3'),
          column.labels = c('Unbranded Issues', 'Party-Branded Issues', 
                            'Unbranded Issues', 'Party-Branded Issues'),
          dep.var.labels = c('Feeling Thermometer', 'Social Closeness'))

# Producing tables for Appendix A
## Appendix A.1
stargazer(unbranded_therm_model, branded_therm_model, unbranded_socialClose_model, 
          branded_socialClose_model, style = 'ajps', 
          dep.var.labels = c('Thermometer', 'Social Closeness'),
          column.labels = c('Unbranded Issues', 'Party-Branded Issues', 
                            'Unbranded Issues', 'Party-Branded Issues'),
          covariate.labels = c('MatchParty', 'PolicyPresent', 'Vignette 2', 
                               'Vignette 3', 'MatchParty*PolicyPresent'))

## Appendix A.2
### Creating re-leveled party_brnaded factor variable
study2_data$partyBranded_relevel <- study2_data$party_branded %>%
  relevel(ref = 'No Policy')

### Regenerating models
strongPartisan_interact_therm_model <- 
  lmer(therm ~ match_party*partyBranded_relevel + vignette_num + (1|id), 
       data = study2_data %>% subset(party_pres == 'Yes' & strong_partisan == 'Yes'))

weakPartisan_interact_therm_model <- 
  lmer(therm ~ match_party*partyBranded_relevel + vignette_num + (1|id), 
       data = study2_data %>% subset(party_pres == 'Yes' & strong_partisan == 'No'))

strongPartisan_interact_socialClose_model <- 
  lmer(social_close ~ match_party*partyBranded_relevel + vignette_num + (1|id),
       data = study2_data %>% subset(party_pres == 'Yes' & strong_partisan == 'Yes'))

weakPartisan_interact_socialClose_model <- 
  lmer(social_close ~ match_party*partyBranded_relevel +  vignette_num + (1|id), 
       data = study2_data %>% subset(party_pres == 'Yes' & strong_partisan == 'No'))

### Creating table
stargazer(weakPartisan_interact_therm_model, strongPartisan_interact_therm_model,
          weakPartisan_interact_socialClose_model, strongPartisan_interact_socialClose_model,
          style = 'ajps', dep.var.labels = c('Thermometer', 'Social Closeness'), 
          column.labels = c('Weak Partisans', 'Strong Partisans', 'Weak Partisans',
                            'Strong Partisans'),
          covariate.labels = c('MatchParty', 'UnbrandedPolicy', 'Party-BrandedPolicy',
                               'Vignette 2', 'Vignette 3', 'MatchParty*UnbrandedPolicy',
                               'MatchParty*Party-BrandedPolicy'))

# Prepping Figure 4, to be created in "create_figure4.R"
## Creating models without vignette fixed effects, which margins() can't handle
strongPartisan_unbranded_therm_model <- 
  lmer(therm ~ match_party*policy_pres + (1|id), data = study2_data %>% 
         subset(party_pres == 'Yes' & (policy_type == 'Unbranded' | 
                                         policy_type == 'No Policy') &
                  strong_partisan == 'Yes'))

strongPartisan_branded_therm_model <- 
  lmer(therm ~ match_party*policy_pres + (1|id), data = study2_data %>% 
         subset(party_pres == 'Yes' & policy_type != 'Unbranded' & 
                  strong_partisan == 'Yes'))

weakPartisan_unbranded_therm_model <- 
  lmer(therm ~ match_party*policy_pres + (1|id), data = study2_data %>% 
         subset(party_pres == 'Yes' & (policy_type == 'Unbranded' | 
                                         policy_type == 'No Policy') &
                  strong_partisan == 'No'))

weakPartisan_branded_therm_model <- 
  lmer(therm ~ match_party*policy_pres + (1|id), data = study2_data %>% 
         subset(party_pres == 'Yes' & policy_type != 'Unbranded' & 
                  strong_partisan == 'No'))

# Saving models to create Figure 4 in "create_figure4.R"
save(interact_therm_model, interact_socialClose_model, 
     strongPartisan_interact_therm_model, weakPartisan_interact_therm_model,
     file = 'study2/study2_models.RData')

