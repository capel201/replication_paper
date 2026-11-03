# Load packages
library(lme4)
library(margins)
library(rio)
library(stargazer)
library(tidyverse)

# Load data
study4_data <- import('study4/study4_data.RData')

# Main analyses
## Unbranded issues
unbranded_therm_model <- lmer(therm ~ match_party*policy_pres + vignette_num + (1|id), 
                         data = study4_data %>% 
                           subset(policy_type == 'Unbranded' | policy_type == 'No Policy'))
unbranded_therm_model %>% summary()

## Party-branded issues
branded_therm_model <- lmer(therm ~ match_party*policy_pres + vignette_num + (1|id), 
                       data = study4_data %>% subset(policy_type != 'Unbranded'))
branded_therm_model %>% summary()

# Difference between unbranded versus party-branded issues' effects
lmer(therm ~ match_party*party_branded + vignette_num + (1|id),
     data = study4_data) %>% summary()

## Creating re-leveled party_branded factor variable to get standard errors
study4_data$partyBranded_relevel <- study4_data$party_branded %>%
  relevel(ref = 'No Policy')

## Rerunning model
lmer(therm ~ match_party*partyBranded_relevel + vignette_num + (1|id),
     data = study4_data) %>% summary()

# Difference between party-loyal versus party-disloyal preferences' effects
## Checking reference is correct
study4_data$policy_type <- study4_data$policy_type %>% 
  factor(levels = c('No Policy', 'Unbranded', 'Loyal', 'Disloyal'))

## Running model
loyalty_therm_model <- lmer(therm ~ match_party*policy_type + vignette_num + (1|id),
                            data = study4_data)
loyalty_therm_model  %>% summary()

## Creating re-leveled policy_type factor variable to test difference in effects
study4_data$policyType_relevel <- study4_data$policy_type %>%
  relevel(ref = 'Loyal')

## Checking significance of difference in effects
lmer(therm ~ match_party*policyType_relevel + vignette_num + (1|id),
     data = study4_data) %>% summary()

# Producing Appendix D.1
stargazer(unbranded_therm_model, branded_therm_model, loyalty_therm_model,
          dep.var.labels = c('Thermometer'),
          style = 'ajps',
          covariate.labels = c('MatchParty', 'PolicyPresent', 'UnbrandedPolicy',
                               'LoyalPolicy', 'DisloyalPolicy',
                               'Vignette 2', 'Vignette 3', 
                               'MatchParty*PolicyPresent',
                               'MatchParty*UnbrandedPolicy',
                               'MatchParty*LoyalPolicy',
                               'MatchParty*DisloyalPolicy'),
          column.labels = c('Unbranded', 'Party-Branded', 'Loyalty'))

