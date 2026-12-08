# this script makes the tables for the Democrat vs. Republican comparison

# the plan:
## 1. pull the coefficients out of every model saved by 04_party_asymmetry.R
## 2. stack them into one big data frame (one row per coefficient)
## 3. add p-values and a "significant" column (p < .05)
## 4. keep the rows we need for each table and save them as .csv files
### table 1 uses the B models (branded vs. unbranded), tables 2 and 3 use the A models

# load the relevant packages for this script
# install.packages(c("lme4", "tidyverse"))
library(lme4)
library(tidyverse)

# load the A models, created by 04_party_asymmetry.R (the B models are loaded for table 1)
load("output/models/party_asymmetry_models.RData")

# step 1: pulling the coefficients out of each model ----------------------------
## summary(model)$coefficients is a small table: Estimate, Std. Error, t value
## as.data.frame() turns it into a data frame
## rownames_to_column() moves the coefficient names (like "match_partyYes") into a column called term
## mutate() adds columns saying which study, outcome and group the model is for

## study 2, thermometer
study2_dem_therm <- summary(study2_dem_therm_model)$coefficients %>%
  as.data.frame() %>%
  rownames_to_column("term") %>%
  mutate(study = "Study 2", outcome = "Thermometer", group = "Democrats")

study2_rep_therm <- summary(study2_rep_therm_model)$coefficients %>%
  as.data.frame() %>%
  rownames_to_column("term") %>%
  mutate(study = "Study 2", outcome = "Thermometer", group = "Republicans")

study2_asym_therm <- summary(study2_asym_therm_model)$coefficients %>%
  as.data.frame() %>%
  rownames_to_column("term") %>%
  mutate(study = "Study 2", outcome = "Thermometer", group = "Both (3-way)")

## study 2, social closeness
study2_dem_social_close <- summary(study2_dem_social_close_model)$coefficients %>%
  as.data.frame() %>%
  rownames_to_column("term") %>%
  mutate(study = "Study 2", outcome = "Social closeness", group = "Democrats")

study2_rep_social_close <- summary(study2_rep_social_close_model)$coefficients %>%
  as.data.frame() %>%
  rownames_to_column("term") %>%
  mutate(study = "Study 2", outcome = "Social closeness", group = "Republicans")

study2_asym_social_close <- summary(study2_asym_social_close_model)$coefficients %>%
  as.data.frame() %>%
  rownames_to_column("term") %>%
  mutate(study = "Study 2", outcome = "Social closeness", group = "Both (3-way)")

## study 3, thermometer
study3_dem_therm <- summary(study3_dem_therm_model)$coefficients %>%
  as.data.frame() %>%
  rownames_to_column("term") %>%
  mutate(study = "Study 3", outcome = "Thermometer", group = "Democrats")

study3_rep_therm <- summary(study3_rep_therm_model)$coefficients %>%
  as.data.frame() %>%
  rownames_to_column("term") %>%
  mutate(study = "Study 3", outcome = "Thermometer", group = "Republicans")

study3_asym_therm <- summary(study3_asym_therm_model)$coefficients %>%
  as.data.frame() %>%
  rownames_to_column("term") %>%
  mutate(study = "Study 3", outcome = "Thermometer", group = "Both (3-way)")

# step 2: stacking everything into one data frame -------------------------------
## bind_rows() puts data frames on top of each other (they have the same columns)
all_coefs <- bind_rows(study2_dem_therm, study2_rep_therm, study2_asym_therm,
                       study2_dem_social_close, study2_rep_social_close, study2_asym_social_close,
                       study3_dem_therm, study3_rep_therm, study3_asym_therm)

## renaming the columns to simple names (the original names have spaces and dots)
all_coefs <- all_coefs %>%
  rename(estimate = "Estimate", se = "Std. Error", t = "t value")

# step 3: adding p-values and significance --------------------------------------
## lme4 does not give p-values, so we use the normal approximation:
### p = 2 * (area under the normal curve beyond |t|)
### with thousands of observations this is what lmerTest would give (almost exactly)
all_coefs$p <- 2 * pnorm(-abs(all_coefs$t))

## our threshold is p < .05
all_coefs$significant <- case_when(
  all_coefs$p < 0.05 ~ "Yes",
  TRUE ~ "No"
)

## adding a readable label for which policy condition each row is about
### str_detect() checks if the term contains a piece of text
all_coefs$policy <- case_when(
  str_detect(all_coefs$term, "party_brandedNo") ~ "Unbranded",
  str_detect(all_coefs$term, "party_brandedYes") ~ "Branded",
  TRUE ~ "No policy"
)

## rounding so the tables are easy to read
all_coefs$estimate <- round(all_coefs$estimate, 2)
all_coefs$se <- round(all_coefs$se, 2)
all_coefs$t <- round(all_coefs$t, 2)
all_coefs$p <- round(all_coefs$p, 3)

# step 4: making and saving the three tables ------------------------------------
## table 1: the branded vs. unbranded gap in each party, and the difference (beta_7)
### these come from the B models, where the unbranded policy is the reference
load("output/models/party_asymmetry_branded_gap_models.RData")

### a small function that pulls one row out of one model
#### function() lets us write the steps once and use them 9 times
pull_row <- function(model, term_name, study, outcome, group) {
  summary(model)$coefficients %>%
    as.data.frame() %>%
    rownames_to_column("term") %>%
    subset(term == term_name) %>%
    mutate(study = study, outcome = outcome, group = group)
}

### the gap row in the party models, and the beta_7 row in the 3-way models
gap_term <- "match_partyYes:party_branded_unbr_refYes"
beta7_term <- "match_partyYes:party_branded_unbr_refYes:respondent_partyRepublican"

table1_branded_gap <- bind_rows(
  pull_row(study2_dem_therm_branded_gap_model, gap_term, "Study 2", "Thermometer", "Democrats"),
  pull_row(study2_rep_therm_branded_gap_model, gap_term, "Study 2", "Thermometer", "Republicans"),
  pull_row(study2_asym_therm_branded_gap_model, beta7_term, "Study 2", "Thermometer", "Difference (beta_7)"),
  pull_row(study2_dem_social_close_branded_gap_model, gap_term, "Study 2", "Social closeness", "Democrats"),
  pull_row(study2_rep_social_close_branded_gap_model, gap_term, "Study 2", "Social closeness", "Republicans"),
  pull_row(study2_asym_social_close_branded_gap_model, beta7_term, "Study 2", "Social closeness", "Difference (beta_7)"),
  pull_row(study3_dem_therm_branded_gap_model, gap_term, "Study 3", "Thermometer", "Democrats"),
  pull_row(study3_rep_therm_branded_gap_model, gap_term, "Study 3", "Thermometer", "Republicans"),
  pull_row(study3_asym_therm_branded_gap_model, beta7_term, "Study 3", "Thermometer", "Difference (beta_7)")
) %>%
  rename(estimate = "Estimate", se = "Std. Error", t = "t value")

### p-values, significance and rounding, the same way as in step 3
table1_branded_gap$p <- 2 * pnorm(-abs(table1_branded_gap$t))
table1_branded_gap$significant <- case_when(
  table1_branded_gap$p < 0.05 ~ "Yes",
  TRUE ~ "No"
)
table1_branded_gap$estimate <- round(table1_branded_gap$estimate, 2)
table1_branded_gap$se <- round(table1_branded_gap$se, 2)
table1_branded_gap$t <- round(table1_branded_gap$t, 2)
table1_branded_gap$p <- round(table1_branded_gap$p, 3)

table1_branded_gap <- table1_branded_gap %>%
  dplyr::select(study, outcome, group, estimate, se, t, p, significant)
table1_branded_gap

write_csv(table1_branded_gap, "output/tables/table1_branded_gap.csv")

## table 2: is the Republican party effect (no policy) smaller than the Democrat one?
### this is the row match_partyYes:respondent_partyRepublican in the 3-way models
table2_party_effect_gap <- all_coefs %>%
  subset(group == "Both (3-way)" &
           term == "match_partyYes:respondent_partyRepublican") %>%
  dplyr::select(study, outcome, estimate, se, t, p, significant)
table2_party_effect_gap

write_csv(table2_party_effect_gap, "output/tables/table2_party_effect_gap.csv")

## table 3: within each party, the party effect and how much it drops with a policy
### these come from the separate Democrat and Republican models
### "No policy" row = party effect, the other rows = the drop when a policy is shown
table3_within_party <- all_coefs %>%
  subset(group != "Both (3-way)" &
           str_detect(term, "match_partyYes")) %>%
  dplyr::select(study, outcome, group, policy, estimate, se, t, p, significant)
table3_within_party

write_csv(table3_within_party, "output/tables/table3_within_party.csv")
