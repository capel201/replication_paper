# this script reproduces the results from Study 3

# load the relevant packages for this script
# install.packages(c("lme4", "tidyverse"))
library(lme4)
library(tidyverse)

# load the clean data for study 3, created by 01_clean_data.R
load("output/data/study3_clean.RData")

# main analyses ----------------------------------------------------------------
## party-branded issues
#### result: party effect starts at 17.80 and drops by 10.31 (58%)
branded_therm_model <- lmer(therm ~ match_party * policy_pres + vignette_num + (1|id),
                            data = study3_clean %>% subset(policy_type != "Unbranded"))
branded_therm_model %>% summary()

## unbranded issues
#### result: party effect starts at 17.82 and drops by 7.01 (39%)
unbranded_therm_model <- lmer(therm ~ match_party * policy_pres + vignette_num + (1|id),
                 data = study3_clean %>%
                 subset(policy_type == "Unbranded" | policy_type == "No Policy"))
unbranded_therm_model %>% summary()

# difference between unbranded versus party-branded issues' effects -------------
#### result: party effect is 3.33 smaller with a branded policy than an unbranded one (SE 1.78)
interact_therm_model <- lmer(therm ~ match_party * party_branded + vignette_num + (1|id),
                        data = study3_clean)
interact_therm_model %>% summary()

## checking the p-value of the branded vs. unbranded difference
### the article reports this difference as "p < 0.05, one-tailed" (p. 786)
### lme4 does not print p-values, so we compute them from the t value
### pnorm() gives the probability of being below a value in a normal distribution
### so pnorm(-abs(t)) is the one-tailed p-value, and 2 * pnorm(-abs(t)) is the two-tailed p-value
interact_therm_t <- summary(interact_therm_model)$coefficients["match_partyYes:party_brandedYes", "t value"]
interact_therm_p_one_tailed <- pnorm(-abs(interact_therm_t))
interact_therm_p_two_tailed <- 2 * pnorm(-abs(interact_therm_t))
round(c(t = interact_therm_t, one_tailed = interact_therm_p_one_tailed,
        two_tailed = interact_therm_p_two_tailed), 3)
#### result: t = -1.87, one-tailed p = 0.031 (matches the article), two-tailed p = 0.062 (not significant at 5%)

# difference between party-loyal versus party-disloyal preferences' effects -----
#### result: party effect starts at 17.82, loyal positions drop it by 7.13 (40%)
#### and disloyal positions drop it by 13.52 (76%)
loyalty_therm_model <- lmer(therm ~ match_party * policy_type + vignette_num + (1|id),
                                 data = study3_clean)
loyalty_therm_model %>% summary()

## creating re-leveled policy_type factor variable to test difference in effects
### relevel() makes "Loyal" the reference group, so the disloyal row is the difference with loyal
study3_clean$policy_type_relevel <- study3_clean$policy_type %>%
  relevel(ref = "Loyal")

## checking significance of difference in effects
### we give this model a name so we can save it for the reproduction table
#### result: disloyal positions drop the party effect 6.39 more than loyal positions (SE 2.72)
loyalty_diff_therm_model <- lmer(therm ~ match_party * policy_type_relevel + vignette_num + (1|id),
                                data = study3_clean)
loyalty_diff_therm_model %>% summary()

# saving the models for the reproduction table (07_tables_reproduction.R) ------
save(interact_therm_model, loyalty_therm_model,
     branded_therm_model, unbranded_therm_model, loyalty_diff_therm_model,
     file = "output/models/study3_models.RData")
