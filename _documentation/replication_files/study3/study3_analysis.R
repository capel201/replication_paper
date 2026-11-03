# Load packages
library(lme4)
library(stargazer)
library(tidyverse)

# Load data
load('study3/study3_data.RData')

# Main analyses
## Party-branded issues
branded_therm_model <- lmer(therm ~ match_party*policy_pres + vignette_num + (1|id), 
                            data = study3_data %>% subset(policy_type != 'Unbranded'))
branded_therm_model %>% summary()

## Unbranded issues
unbranded_therm_model <- lmer(therm ~ match_party*policy_pres + vignette_num + (1|id), 
                 data = study3_data %>%
                 subset(policy_type == 'Unbranded' | policy_type == 'No Policy'))
unbranded_therm_model %>% summary()

# Difference between unbranded versus party-branded issues' effects
interact_therm_model <- lmer(therm ~ match_party*party_branded + vignette_num + (1|id),
                        data = study3_data)
interact_therm_model %>% summary()

# Difference between party-loyal versus party-disloyal preferences' effects
loyalty_therm_model <- lmer(therm ~ match_party*policy_type + vignette_num + (1|id),
                                 data = study3_data)
loyalty_therm_model  %>% summary()

## Creating re-leveled policy_type factor variable to test difference in effects
study3_data$policyType_relevel <- study3_data$policy_type %>%
  relevel(ref = 'Loyal')

## Checking significance of difference in effects
lmer(therm ~ match_party*policyType_relevel + vignette_num + (1|id),
     data = study3_data) %>% summary()

# Producing Appendix A.3
stargazer(unbranded_therm_model, branded_therm_model, loyalty_therm_model,
          style = 'ajps',
          dep.var.labels = c('Thermometer'), 
          column.labels = c('Unbranded', 'Party-Branded', 'Loyalty'),
          covariate.labels = c('MatchParty', 'PolicyPresent', 'UnbrandedPolicy',
                               'LoyalPolicy', 'DisloyalPolicy',
                               'Vignette 2', 'MatchParty*PolicyPresent',
                               'MatchParty*UnbrandedPolicy',
                               'MatchParty*LoyalPolicy',
                               'MatchParty*DisloyalPolicy'))

# Saving models to create Figure 4 in "create_figure4.R"
save(interact_therm_model, loyalty_therm_model, file = 'study3/study3_models.RData')

