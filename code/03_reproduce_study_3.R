# this script is reproducing the results from Study 3

# load packages
# install.packages(c("lme4", "stargazer", "tidyverse"))
library(lme4)
library(stargazer)
library(tidyverse)

# load data
load("_documentation/replication_files/study3/study3_data.RData")

# main analyses
## party-branded issues
branded_therm_model <- lmer(therm ~ match_party * policy_pres + vignette_num + (1|id), 
                            data = study3_data %>% subset(policy_type != "Unbranded"))
branded_therm_model %>% summary()

## unbranded issues
unbranded_therm_model <- lmer(therm ~ match_party * policy_pres + vignette_num + (1|id), 
                 data = study3_data %>%
                 subset(policy_type == "Unbranded" | policy_type == "No Policy"))
unbranded_therm_model %>% summary()

# difference between unbranded versus party-branded issues' effects
interact_therm_model <- lmer(therm ~ match_party * party_branded + vignette_num + (1|id),
                        data = study3_data)
interact_therm_model %>% summary()

## checking the p-value of the branded vs. unbranded difference
### the article reports this difference as "p < 0.05, one-tailed" (p. 783)
### lme4 does not print p-values, so we compute them from the t value
### pnorm() gives the probability of being below a value in a normal distribution
### so pnorm(-abs(t)) is the one-tailed p-value, and 2 * pnorm(-abs(t)) is the two-tailed p-value
interact_therm_t <- summary(interact_therm_model)$coefficients["match_partyYes:party_brandedYes", "t value"]
interact_therm_p_one_tailed <- pnorm(-abs(interact_therm_t))
interact_therm_p_two_tailed <- 2 * pnorm(-abs(interact_therm_t))
round(c(t = interact_therm_t, one_tailed = interact_therm_p_one_tailed,
        two_tailed = interact_therm_p_two_tailed), 3)
#### result: t = -1.87, one-tailed p = 0.031 (matches the article), two-tailed p = 0.062 (not significant at 5%)

# difference between party-loyal versus party-disloyal preferences' effects
loyalty_therm_model <- lmer(therm ~ match_party * policy_type + vignette_num + (1|id),
                                 data = study3_data)
loyalty_therm_model  %>% summary()

## creating re-leveled policy_type factor variable to test difference in effects
study3_data$policy_type_relevel <- study3_data$policy_type %>%
  relevel(ref = "Loyal")

## checking significance of difference in effects
### we give this model a name so we can save it for the reproduction table
loyalty_diff_therm_model <- lmer(therm ~ match_party * policy_type_relevel + vignette_num + (1|id),
                                data = study3_data)
loyalty_diff_therm_model %>% summary()

# producing appendix A.3
stargazer(unbranded_therm_model, branded_therm_model, loyalty_therm_model,
          style = "ajps",
          dep.var.labels = c("Thermometer"), 
          column.labels = c("Unbranded", "Party-Branded", "Loyalty"),
          covariate.labels = c("MatchParty", "PolicyPresent", "UnbrandedPolicy",
                               "LoyalPolicy", "DisloyalPolicy",
                               "Vignette 2", "MatchParty*PolicyPresent",
                               "MatchParty*UnbrandedPolicy",
                               "MatchParty*LoyalPolicy",
                               "MatchParty*DisloyalPolicy"))

# saving models to create Figure 4 in "create_figure4.R"
## the other models are also saved for the reproduction table (07_tables_reproduction.R)
save(interact_therm_model, loyalty_therm_model,
     branded_therm_model, unbranded_therm_model, loyalty_diff_therm_model,
     file = "output/models/study3_models.RData")

