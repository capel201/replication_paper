# Load packages
library(margins)
library(tidyverse)
library(gridExtra)

# Load Study 2 models
load('study2/study2_models.RData')

# Study 2 Main Effects
## Putting marginal effects into dataframes
study2_therm_margins <- 
  margins(interact_therm_model, variables = 'match_party', 
          at = list(party_branded = c('No Policy', 'No', 'Yes'))) %>% summary()

study2_socialClose_margins <- 
  margins(interact_socialClose_model, variables = 'match_party', 
          at = list(party_branded = c('No Policy', 'No', 'Yes'))) %>% summary()

## Adding labels to the marginal-effects dataframes
study2_therm_margins$party_branded <- 
  c('None', 'Unbranded', 'Party-Branded') %>% 
  factor(levels = c('None', 'Unbranded', 'Party-Branded'))

study2_socialClose_margins$party_branded <- 
  c('None', 'Unbranded', 'Party-Branded') %>% 
  factor(levels = c('None', 'Unbranded', 'Party-Branded'))

## Creating the plots
study2_therm_plot <- 
  ggplot(study2_therm_margins, 
         aes(x = party_branded, y = AME, fill = party_branded)) + 
  geom_bar(stat = 'identity', position = position_dodge(width = 1)) + 
  geom_linerange(aes(ymin = lower, ymax = upper), position = position_dodge(width = 1)) +
  scale_fill_grey(start = .4) +
  guides(fill = 'none') +
  theme_bw() + 
  ylab('Feeling Thermometer') + 
  theme(axis.title.x = element_blank())

study2_socialClose_plot <- 
  ggplot(study2_socialClose_margins, 
         aes(x = party_branded, y = AME, fill = party_branded)) + 
  geom_bar(stat = 'identity', position = position_dodge(width = 1)) + 
  geom_linerange(aes(ymin = lower, ymax = upper), position = position_dodge(width = 1)) +
  scale_fill_grey(start = .4) +
  guides(fill = 'none') +
  theme_bw() + 
  ylab('Social Closeness') + 
  theme(axis.title.x = element_blank())

# Study 2 Moderated Effects
## Putting marginal effects into dataframes
study2_strongPartisan_margins <- 
  margins(strongPartisan_interact_therm_model, variables = 'match_party', 
          at = list(partyBranded_relevel = c('No Policy', 'No', 'Yes'))) %>% summary()

study2_weakPartisan_margins <- 
  margins(weakPartisan_interact_therm_model, variables = 'match_party', 
          at = list(partyBranded_relevel = c('No Policy', 'No', 'Yes'))) %>% summary()

## Adding labels to the marginal-effects dataframes
study2_strongPartisan_margins$party_branded <- 
  c('None', 'Unbranded', 'Party-Branded') %>% 
  factor(levels = c('None', 'Unbranded', 'Party-Branded'))

study2_weakPartisan_margins$party_branded <- 
  c('None', 'Unbranded', 'Party-Branded') %>% 
  factor(levels = c('None', 'Unbranded', 'Party-Branded'))

### Creating the plots
study2_strongPartisan_plot <- 
  ggplot(study2_strongPartisan_margins, 
         aes(x = party_branded, y = AME, fill = party_branded)) + 
  geom_bar(stat = 'identity', position = position_dodge(width = 1)) + 
  geom_linerange(aes(ymin = lower, ymax = upper), position = position_dodge(width = 1)) +
  ylim(0, 40) + 
  scale_fill_grey(start = .4) +
  guides(fill = 'none') +
  theme_bw() + 
  ylab('Feeling Thermometer') + 
  theme(axis.title.x = element_blank())

study2_weakPartisan_plot <- 
  ggplot(study2_weakPartisan_margins, 
         aes(x = party_branded, y = AME, fill = party_branded)) + 
  geom_bar(stat = 'identity', position = position_dodge(width = 1)) + 
  geom_linerange(aes(ymin = lower, ymax = upper), position = position_dodge(width = 1)) +
  ylim(0, 40) + 
  scale_fill_grey(start = .4) +
  guides(fill = 'none') +
  theme_bw() + 
  ylab('Feeling Thermometer') + 
  theme(axis.title.x = element_blank())

# Load Study 3 models
load('study3/study3_models.RData')

# Study 3 Main Effects
## Putting marginal effects into a dataframe
study3_partyBranded_margins <- 
  margins(interact_therm_model, variables = 'match_party', 
          at = list(party_branded = c('No Policy', 'No', 'Yes'))) %>% summary()

## Adding labels to the marginal-effects dataframe
study3_partyBranded_margins$party_branded <-
  c('None', 'Unbranded', 'Party-Branded') %>%
  factor(levels = c('None', 'Unbranded', 'Party-Branded'))

## Creating the plot
study3_partyBranded_plot <- 
ggplot(study3_partyBranded_margins, 
       aes(x = party_branded, y = AME, fill = party_branded)) + 
  geom_bar(stat = 'identity', position = position_dodge(width = 1)) + 
  geom_linerange(aes(ymin = lower, ymax = upper), position = position_dodge(width = 1)) +
  ylim(0, 20.5) + 
  scale_fill_grey(start = .4) +
  guides(fill = 'none') +
  theme_bw() + 
  ylab('Feeling Thermometer') + 
  theme(axis.title.x = element_blank())

# Study 3 Loyalty Effects
## Putting marginal effects into a dataframe
study3_loyalty_margins <- 
  margins(loyalty_therm_model, variables = 'match_party',
          at = list(policy_type = c('No Policy', 'Unbranded', 'Disloyal',
                                    'Loyal'))) %>% summary()

## Drop unbranded effect (redundant)
study3_loyalty_margins <- study3_loyalty_margins %>% slice(-2)

## Adding labels to the marginal-effects dataframe
study3_loyalty_margins$policy_type <-
  c('None', 'Party-Disloyal', 'Party-Loyal') %>%
  factor(levels = c('None', 'Party-Loyal', 'Party-Disloyal'))

## Creating the plot
study3_loyalty_plot <- 
  ggplot(study3_loyalty_margins, 
         aes(x = policy_type, y = AME, fill = policy_type)) + 
  geom_bar(stat = 'identity', position = position_dodge(width = 1)) + 
  geom_linerange(aes(ymin = lower, ymax = upper), position = position_dodge(width = 1)) +
  scale_fill_grey(start = .4) + 
  ylim(0, 20.5) +
  guides(fill = 'none') +
  theme_bw() + 
  ylab('Feeling Thermometer') + 
  theme(axis.title.x = element_blank())

# Produce Figure 4
grid.arrange(arrangeGrob(study2_therm_plot, study2_socialClose_plot,
                         top = 'Panel A. Effect of Shared Partisanship on Thermometer (Left) and Social Closeness (Right)',
                         right = 'Study 2', ncol = 2),
             arrangeGrob(study2_weakPartisan_plot, study2_strongPartisan_plot,
                         top = 'Panel B. Effect of Shared Partisanship for Weak (Left) and Strong (Right) Partisans',
                         right = 'Study 2', ncol = 2),
             arrangeGrob(study3_partyBranded_plot, study3_loyalty_plot,
                         top = 'Panel C. Effect of Shared Partisanship By Policy Branding (Left) and Loyalty (Right)',
                         bottom = 'Policy Condition',
                         right = 'Study 3', ncol = 2))

