# this script is cleaning the variables from Studies 2 and 3

# load the relevant packages for this script
# install.packages(c("psych", "tidyverse"))
library(psych)
library(tidyverse)

# study 2 ----------------------------------------------------------------------
## load the data for study 2
load("_documentation/replication_files/study2/study2_data.RData")

study2_raw <- study2_data
study2_clean <- study2_raw

# partisan identity index ------------------------------------------------------
## cleaning the first item (party_import)
### importance of party, from 1-4 to 0-1
table(study2_raw$party_import)

study2_clean$party_import <- case_when(
  study2_raw$party_import == 1 ~ 0 / 3,
  study2_raw$party_import == 2 ~ 1 / 3,
  study2_raw$party_import == 3 ~ 2 / 3,
  study2_raw$party_import == 4 ~ 3 / 3,
  TRUE ~ NA
)
table(study2_clean$party_import, useNA = "ifany")

## cleaning the second item (party_describe)
### how well the party describes you, from 1-4 to 0-1
table(study2_raw$party_describe)

study2_clean$party_describe <- case_when(
  study2_raw$party_describe == 1 ~ 0 / 3,
  study2_raw$party_describe == 2 ~ 1 / 3,
  study2_raw$party_describe == 3 ~ 2 / 3,
  study2_raw$party_describe == 4 ~ 3 / 3,
  TRUE ~ NA
)
table(study2_clean$party_describe, useNA = "ifany")

## cleaning the third item (party_we_they)
### using "we" vs "they", from 1-5 to 0-1
table(study2_raw$party_weThey)

study2_clean$party_we_they <- case_when(
  study2_raw$party_weThey == 1 ~ 0 / 4,
  study2_raw$party_weThey == 2 ~ 1 / 4,
  study2_raw$party_weThey == 3 ~ 2 / 4,
  study2_raw$party_weThey == 4 ~ 3 / 4,
  study2_raw$party_weThey == 5 ~ 4 / 4,
  TRUE ~ NA
)
table(study2_clean$party_we_they, useNA = "ifany")

## cleaning the fourth item (party_identify)
### how much you identify with the party, from 1-4 to 0-1
table(study2_raw$party_identify)

study2_clean$party_identify <- case_when(
  study2_raw$party_identify == 1 ~ 0 / 3,
  study2_raw$party_identify == 2 ~ 1 / 3,
  study2_raw$party_identify == 3 ~ 2 / 3,
  study2_raw$party_identify == 4 ~ 3 / 3,
  TRUE ~ NA
)
table(study2_clean$party_identify, useNA = "ifany")

## checking cronbach's alpha
### verifying if the 4 items measure the same latent dimension
study2_clean %>%
  dplyr::select(party_import, party_describe, party_we_they, party_identify) %>%
  psych::alpha()

## creating partisan index
### average of the 4 items for each row, leaners don't have a score
study2_clean$partisan_identity <- study2_clean %>%
  dplyr::select(party_import, party_describe, party_we_they, party_identify) %>%
  rowMeans(na.rm = TRUE)

## creating tertile cutoffs
partisan_identity_tertiles <-
  study2_clean$partisan_identity %>% quantile(c(1/3, 2/3), na.rm = TRUE)

## creating strong_partisan dummy variable
### below the first cutoff gets No and above the second cutoff gets Yes
#### the middle group and leaners get NA
### round() fixes a tiny rounding error in quantile(), so we get the authors' 398 strong partisans
study2_clean$strong_partisan <- case_when(
  round(study2_clean$partisan_identity, 10) < round(partisan_identity_tertiles[1], 10) ~ "No",
  round(study2_clean$partisan_identity, 10) > round(partisan_identity_tertiles[2], 10) ~ "Yes",
  TRUE ~ NA
) %>% factor(levels = c("No", "Yes"))
table(study2_clean$strong_partisan, useNA = "ifany")

# social closeness index (outcome / DV) ----------------------------------------
## cleaning the first item (be_neighbor)
### comfort with the subject as a neighbor, from labels to 1-4
attributes(study2_raw$be_neighbor)
table(study2_raw$be_neighbor)

study2_clean$be_neighbor <- case_when(
  study2_raw$be_neighbor == "Not at all comfortable" ~ 1,
  study2_raw$be_neighbor == "Not too comfortable" ~ 2,
  study2_raw$be_neighbor == "Somewhat comfortable" ~ 3,
  study2_raw$be_neighbor == "Extremely comfortable" ~ 4,
  TRUE ~ NA
)
table(study2_clean$be_neighbor, useNA = "ifany")

## cleaning the second item (child_marry)
### upset if their child married the subject, from labels to 1-4
#### the labels look reversed, but higher values go with warmer ratings
attributes(study2_raw$child_marry)
table(study2_raw$child_marry)

study2_clean$child_marry <- case_when(
  study2_raw$child_marry == "Not at all upset" ~ 1,
  study2_raw$child_marry == "Not too upset" ~ 2,
  study2_raw$child_marry == "Somewhat upset" ~ 3,
  study2_raw$child_marry == "Extremely upset" ~ 4,
  TRUE ~ NA
)
table(study2_clean$child_marry, useNA = "ifany")

## checking correlation
### checking if the two items move together
cor(study2_clean$be_neighbor, study2_clean$child_marry)

## creating index
### average of the 2 items (both use 1-4)
study2_clean$social_close <- study2_clean %>%
  dplyr::select(be_neighbor, child_marry) %>%
  rowMeans(na.rm = TRUE)

# respondent party (moderator for 04_party_asymmetry.R) ------------------------
## democrat is Yes/No in the data, Democrats are the reference group
### there are no pure independents, so "No" means Republican (including leaners)
study2_clean$respondent_party <- case_when(
  study2_clean$democrat == "Yes" ~ "Democrat",
  study2_clean$democrat == "No" ~ "Republican",
  TRUE ~ NA
) %>% factor(levels = c("Democrat", "Republican"))
table(study2_clean$respondent_party, useNA = "ifany")

# strength of party identification (for 06_composition_checks.R) ---------------
## based on pid6 (the ANES questions), so everyone has a value, including leaners
### unlike strong_partisan, which only exists for non-leaners in the top or bottom third
study2_clean$pid_strength <- case_when(
  study2_clean$pid6 == "Strong Democrat" | study2_clean$pid6 == "Strong Republican" ~ "Strong",
  study2_clean$pid6 == "Not very strong Democrat" | study2_clean$pid6 == "Not very strong Republican" ~ "Not very strong",
  study2_clean$pid6 == "Lean Democratic" | study2_clean$pid6 == "Lean Republican" ~ "Leaner",
  TRUE ~ NA
) %>% factor(levels = c("Leaner", "Not very strong", "Strong"))
table(study2_clean$pid6, study2_clean$pid_strength, useNA = "ifany")

# saving the clean data for study 2, used by 02, 04 and 06 ---------------------
save(study2_clean, file = "output/data/study2_clean.RData")

# study 3 ----------------------------------------------------------------------
## load the data for study 3
load("_documentation/replication_files/study3/study3_data.RData")
study3_clean <- study3_data

## creating the respondent party variable (same coding as study 2)
study3_clean$respondent_party <- case_when(
  study3_clean$democrat == "Yes" ~ "Democrat",
  study3_clean$democrat == "No" ~ "Republican",
  TRUE ~ NA
) %>% factor(levels = c("Democrat", "Republican"))
table(study3_clean$respondent_party, useNA = "ifany")

## saving the clean data for study 3, used by 03 and 04
save(study3_clean, file = "output/data/study3_clean.RData")
