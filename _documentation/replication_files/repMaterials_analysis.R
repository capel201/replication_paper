# Load packages
library(lme4)
library(margins)
library(rio)
library(stargazer)
library(tidyverse)

# Load and clean data
study2_data <- import('study2/study2_data.RData')
load('study3/study3_data.RData')
study4_data <- import('study4/study4_data.RData')

# Validating / creating social closeness index for Study 2
## Converting items to numeric
study2_data$be_neighbor <- study2_data$be_neighbor %>% as.numeric()
study2_data$child_marry <- study2_data$child_marry %>% as.numeric()

## Checking correlation
cor(study2_data$be_neighbor, study2_data$child_marry)

## Constructing index
study2_data$social_close <- study2_data %>% dplyr::select(be_neighbor, child_marry) %>%
  rowMeans(na.rm = T)

# Creating Appendix B of Replication Materials: Study 2 issue-level analyses
## Occupational licensing
occLicensing_therm_study2 <- 
  lm(therm ~ match_party*policy_pres + vignette_num, data = study2_data %>% 
       subset(party_pres == 'Yes' & (issue == 'Occupational Licensing' | info_condition == 'Party')))
occLicensing_therm_study2 %>% summary()

occLicensing_socialClose_study2 <- 
  lm(social_close ~ match_party*policy_pres + vignette_num, data = study2_data %>% 
       subset(party_pres == 'Yes' & (issue == 'Occupational Licensing' | info_condition == 'Party')))
occLicensing_socialClose_study2 %>% summary()

## Eminent domain
emDomain_therm_study2 <- 
  lm(therm ~ match_party*policy_pres + vignette_num, data = study2_data %>% 
       subset(party_pres == 'Yes' & (issue == 'Eminent Domain' | info_condition == 'Party')))
emDomain_therm_study2 %>% summary()

emDomain_socialClose_study2 <- 
  lm(social_close ~ match_party*policy_pres + vignette_num, data = study2_data %>% 
       subset(party_pres == 'Yes' & (issue == 'Eminent Domain' | info_condition == 'Party')))
emDomain_socialClose_study2 %>% summary()

## Mobile data
mobileData_therm_study2 <- 
  lm(therm ~ match_party*policy_pres + vignette_num, data = study2_data %>% 
       subset(party_pres == 'Yes' & (issue == 'Mobile Data' | info_condition == 'Party')))
mobileData_therm_study2 %>% summary()

mobileData_socialClose_study2 <- 
  lm(social_close ~ match_party*policy_pres + vignette_num, data = study2_data %>% 
       subset(party_pres == 'Yes' & (issue == 'Mobile Data' | info_condition == 'Party')))
mobileData_socialClose_study2 %>% summary()

## Same-Sex couple adoption
sameSex_therm_study2 <- 
  lm(therm ~ match_party*policy_pres + vignette_num, data = study2_data %>% 
       subset(party_pres == 'Yes' & (issue == 'Same-Sex Adoption' | info_condition == 'Party')))
sameSex_therm_study2 %>% summary()

sameSex_socialClose_study2 <- 
  lm(social_close ~ match_party*policy_pres + vignette_num, data = study2_data %>% 
       subset(party_pres == 'Yes' & (issue == 'Same-Sex Adoption' | info_condition == 'Party')))
sameSex_socialClose_study2 %>% summary()

## Gun access
easyGun_therm_study2 <- 
  lm(therm ~ match_party*policy_pres + vignette_num, data = study2_data %>% 
       subset(party_pres == 'Yes' & (issue == 'Gun Access' | info_condition == 'Party')))
easyGun_therm_study2 %>% summary()

easyGun_socialClose_study2 <- 
  lm(social_close ~ match_party*policy_pres + vignette_num, data = study2_data %>%
       subset(party_pres == 'Yes' & (issue == 'Gun Access' | info_condition == 'Party')))
easyGun_socialClose_study2 %>% summary()

## DREAMers
DREAMers_therm_study2 <- 
  lm(therm ~ match_party*policy_pres + vignette_num, data = study2_data %>% 
       subset(party_pres == 'Yes' & (issue == 'DREAMers' | info_condition == 'Party')))
DREAMers_therm_study2 %>% summary()

DREAMers_socialClose_study2 <- 
  lm(social_close ~ match_party*policy_pres + vignette_num, data = study2_data %>% 
       subset(party_pres == 'Yes' & (issue == 'DREAMers' | info_condition == 'Party')))
DREAMers_socialClose_study2 %>% summary()

## Creating Appendix B.1
stargazer(occLicensing_therm_study2, emDomain_therm_study2, mobileData_therm_study2,
          sameSex_therm_study2, easyGun_therm_study2, DREAMers_therm_study2,
          style = 'ajps',
          dep.var.labels = "Thermometer",
          column.labels = c('Occupational Licensing', 'Eminent Domain', 
                            'Consumer Mobile Data', 'Same-Sex Adoption', 
                            'Gun Access', 'DREAMers'),
          covariate.labels = c('MatchParty', 'PolicyPresent', 
                               'Vignette 2', 'Vignette 3',
                               'MatchParty*PolicyPresent'))

## Creating Appendix B.2
stargazer(occLicensing_socialClose_study2, emDomain_socialClose_study2, 
          mobileData_socialClose_study2, sameSex_socialClose_study2, 
          easyGun_socialClose_study2, DREAMers_socialClose_study2,
          style = 'ajps',
          dep.var.labels = "Social Closeness",
          column.labels = c('Occupational Licensing', 'Eminent Domain', 
                            'Consumer Mobile Data', 'Same-Sex Adoption', 
                            'Gun Access', 'DREAMers'),
          covariate.labels = c('MatchParty', 'PolicyPresent', 
                               'Vignette 2', 'Vignette 3',
                               'MatchParty*PolicyPresent'))

# Creating Appendix C of Replication Materials: Moderating by party extremity in Study 3
## Re-leveling party_branded variable
study3_data$party_branded <- study3_data$party_branded %>% relevel(ref = 'No Policy')

## Generating models
study3_partyLeaner_interact_model <- 
  lmer(therm ~ match_party*party_branded + vignette_num + (1|id), 
       data = study3_data %>% subset(as.numeric(pid6) == 3 | as.numeric(pid6) == 4))
study3_partyLeaner_interact_model %>% summary()

study3_weakPartisan_interact_model <- 
  lmer(therm ~ match_party*party_branded + vignette_num + (1|id),
       data = study3_data %>% subset(as.numeric(pid6) == 2 | as.numeric(pid6) == 5))
study3_weakPartisan_interact_model %>% summary()

study3_strongPartisan_interact_model <- 
  lmer(therm ~ match_party*party_branded + vignette_num + (1|id),
       data = study3_data %>% subset(as.numeric(pid6) == 1 | as.numeric(pid6) == 6))
study3_strongPartisan_interact_model %>% summary()

## Creating Appendix C.1
stargazer(study3_partyLeaner_interact_model, study3_weakPartisan_interact_model, 
          study3_strongPartisan_interact_model,
          style = 'ajps',
          dep.var.labels = 'Thermometer',
          column.labels = c('Party Leaners', 'Weak Partisans', 'Strong Partisans'),
          covariate.labels = c('MatchParty', 'UnbrandedPolicy',
                               'Party-BrandedPolicy', 'Vignette 2',
                               'MatchParty*UnbrandedPolicy',
                               'MatchParty*Party-BrandedPolicy'))

