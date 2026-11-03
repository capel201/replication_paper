# Load packages
library(lme4)
library(margins)
library(mediation)
library(rio)
library(scales)
library(stargazer)
library(tidyverse)

# Load data
study5_data <- import('study5/study5_data.RData')

# Effect of unbranded and party-loyal preferences under different reasoning conditions
interact_pressure_model <- lmer(therm ~ match_party*policy_type + vignette_num + (1|id), 
                       data = study5_data %>%
                 filter(time_condition == 'Time Pressure'))
interact_pressure_model %>% summary()

interact_control_model <- lmer(therm ~ match_party*policy_type + vignette_num + (1|id), 
                      data = study5_data %>%
       filter(time_condition == 'Control'))
interact_control_model %>% summary()

interact_delay_model <- lmer(therm ~ match_party*policy_type + vignette_num + (1|id), 
                    data = study5_data %>%
       filter(time_condition == 'Time Delay'))
interact_delay_model %>% summary()

# Difference between issues' effects under different reasoning conditions
lmer(therm ~ match_party*policy_type*time_condition + vignette_num + (1|id), 
     data = study5_data) %>% summary()

# Mediation analysis
## Filtering data
mediate_df <- study5_data %>% 
  subset(time_condition != 'Time Pressure') %>%
  dplyr::select(therm, match_party, policy_type, inParty_agree, vignette_num, id) %>%
  na.omit()

## Creating models for the mediation analysis
mediate_dv_model <- lmer(therm ~ match_party*policy_type + inParty_agree + as.factor(vignette_num) + (1|id), 
               data = mediate_df)
mediate_dv_model %>% summary()

mediate_mediator_model <- lmer(inParty_agree ~ match_party*policy_type + as.factor(vignette_num) + (1|id), 
      data = mediate_df)
mediate_mediator_model %>% summary()

## Running the mediation analysis (Warning: This takes a while)
set.seed(12620)

mediate_result <- mediate(mediate_mediator_model, mediate_dv_model, 
                          treat = 'policy_type',
        mediator = 'inParty_agree')
mediate_result %>% summary()

# Producing Appendix G.1
stargazer(interact_pressure_model, interact_control_model, interact_delay_model,
          style = 'ajps',
          dep.var.labels = c('Thermometer'),
          column.labels = c('Time Pressure', 'Control', 'Time Delay'),
          covariate.labels = c('MatchParty', 'Unbranded Preference',
                               'Disloyal Preference', 'Vignette 2', 
                               'Vignette 3', 'MatchParty*Unbranded Preference',
                               'MatchParty*Disloyal Preference'))

# Creating plot for Appendix G
## Creating new models without vignette fixed effects, which margins() can't handle
interact_pressure_model <- lmer(therm ~ match_party*policy_type + (1|id), 
                                data = study5_data %>%
                                  filter(time_condition == 'Time Pressure'))
interact_pressure_model %>% summary()

interact_control_model <- lmer(therm ~ match_party*policy_type + (1|id), 
                               data = study5_data %>%
                                 filter(time_condition == 'Control'))
interact_control_model %>% summary()

interact_delay_model <- lmer(therm ~ match_party*policy_type + (1|id), 
                             data = study5_data %>%
                               filter(time_condition == 'Time Delay'))
interact_delay_model %>% summary()

## Putting marginal effects into a dataframes
### Creating dataframe for time-pressure conditions
pressure_margins <- margins(interact_pressure_model, variables = 'match_party', 
        at = list(policy_type = c('No Policy', 'Unbranded', 'Disloyal'))) %>% 
  summary()

pressure_purePID_effect <- pressure_margins$AME[1]
pressure_margins <- pressure_margins %>% filter(policy_type != 'No Policy')
pressure_margins$AME <- pressure_margins$AME / pressure_purePID_effect
pressure_margins$SE <- pressure_margins$SE / pressure_purePID_effect
pressure_margins$lower <- pressure_margins$lower / pressure_purePID_effect
pressure_margins$upper <- pressure_margins$upper / pressure_purePID_effect

### Creating dataframe for control conditions
control_margins <- margins(interact_control_model, variables = 'match_party', 
                           at = list(policy_type = c('No Policy', 'Unbranded', 
                                                     'Disloyal'))) %>% summary()
control_purePID_effect <- control_margins$AME[1]
control_margins <- control_margins %>% filter(policy_type != 'No Policy')
control_margins$AME <- control_margins$AME / control_purePID_effect
control_margins$SE <- control_margins$SE / control_purePID_effect
control_margins$lower <- control_margins$lower / control_purePID_effect
control_margins$upper <- control_margins$upper / control_purePID_effect

### Creating dataframe for time-delay conditions
delay_margins <- margins(interact_delay_model, variables = 'match_party', 
                         at = list(policy_type = c('No Policy', 'Unbranded', 
                                                   'Disloyal'))) %>% summary()
delay_purePID_effect <- delay_margins$AME[1]
delay_margins <- delay_margins %>% filter(policy_type != 'No Policy')
delay_margins$AME <- delay_margins$AME / delay_purePID_effect
delay_margins$SE <- delay_margins$SE / delay_purePID_effect
delay_margins$lower <- delay_margins$lower / delay_purePID_effect
delay_margins$upper <- delay_margins$upper / delay_purePID_effect

### Merging marginal-effects dataframes
appendix_g <- rbind(pressure_margins, control_margins, delay_margins)

### Adding labels to the merged marginal-effects dataframe
appendix_g$policy_type <- rep(c('Unbranded Preference', 
                                   'Party-Disloyal Preference'), 3) %>% 
  factor(levels = c('Unbranded Preference', 'Party-Disloyal Preference')) 

appendix_g$time_pressure <- c('Time Pressure', 'Time Pressure',
                                 'Control', 'Control',
                                 'Time Delay', 'Time Delay') %>%
  factor(levels = c('Time Pressure', 'Control', 'Time Delay'))

### Plotting the figure
ggplot(appendix_g, aes(x = time_pressure %>% as.factor(), y = AME)) + 
  geom_bar(stat = 'identity') + 
  geom_linerange(aes(ymin = lower, ymax = upper)) + 
  scale_fill_grey(start = .4) + 
  scale_y_continuous(labels = scales::percent) +
  facet_wrap(~ policy_type) + 
  xlab('Timing') + 
  ylab('% of Shared Partisanship Effect Remaining') + 
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5))

