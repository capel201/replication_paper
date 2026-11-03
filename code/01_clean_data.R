# this script is cleaning the variables from Study 2

# load the relevant packages for this script
# install.packages(c("psych", "tidyverse"))
library(psych)
library(tidyverse)

# load the data for study 2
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
table(study2_clean$party_import)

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
table(study2_clean$party_describe)

## cleaning the third item (party_weThey)
### using "we" vs "they", from 1-5 to 0-1
table(study2_raw$party_weThey)

study2_clean$party_weThey <- case_when(
  study2_raw$party_weThey == 1 ~ 0 / 4,
  study2_raw$party_weThey == 2 ~ 1 / 4,
  study2_raw$party_weThey == 3 ~ 2 / 4,
  study2_raw$party_weThey == 4 ~ 3 / 4,
  study2_raw$party_weThey == 5 ~ 4 / 4,
  TRUE ~ NA
)
table(study2_clean$party_weThey)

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
table(study2_clean$party_identify)

## checking the cronbach's alpha
### verifying if the 4 items measure the latent dimension
study2_clean %>%
  dplyr::select(party_import, party_describe, party_weThey, party_identify) %>%
  psych::alpha()

## creating partisan index
### average of the 4 items for each row, leaners don't have a score
study2_clean$partisan_identity <- study2_clean %>%
  dplyr::select(party_import, party_describe, party_weThey, party_identify) %>%
  rowMeans(na.rm = T)

## creating tertile cutoffs
partisan_identity_tertiles <-
  study2_clean$partisan_identity %>% quantile(c(1/3, 2/3), na.rm = T)

## creating strong_partisan dummy variable
### below the first cutoff gets No and above the second cutoff gets Yes
#### middle group and leaners get NA
study2_clean$strong_partisan <- case_when(
  study2_clean$partisan_identity < partisan_identity_tertiles[1] ~ "No",
  study2_clean$partisan_identity > partisan_identity_tertiles[2] ~ "Yes",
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
table(study2_clean$be_neighbor)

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
table(study2_clean$child_marry)

## checking correlation
### checking if the two items move together
cor(study2_clean$be_neighbor, study2_clean$child_marry)

## creating index
### average of the 2 items (both use 1-4)
study2_clean$social_close <- study2_clean %>%
  dplyr::select(be_neighbor, child_marry) %>%
  rowMeans(na.rm = T)

# saving the clean data for the study 2 script ---------------------------------
save(study2_clean, file = "output/data/study2_clean.RData")
