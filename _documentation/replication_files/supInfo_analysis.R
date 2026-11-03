# Load packages
library(lme4)
library(rio)
library(tidyverse)
library(stargazer)

# Load and clean data
load('study1/study1_data.RData')
study2_data <- import('study2/study2_data.RData')
load('study3/study3_data.RData')
study4_data <- import('study4/study4_data.RData')
study5_data <- import('study5/study5_data.RData')

# Validating / creating social closeness index for Study 2
## Converting items to numeric
study2_data$be_neighbor <- study2_data$be_neighbor %>% as.numeric()
study2_data$child_marry <- study2_data$child_marry %>% as.numeric()

## Checking correlation
cor(study2_data$be_neighbor, study2_data$child_marry)

## Constructing index
study2_data$social_close <- study2_data %>% dplyr::select(be_neighbor, child_marry) %>%
  rowMeans(na.rm = T)

## APPENDIX A.1 GENERATED IN study2_analysis.R ##
## APPENDIX A.2 GENERATED IN study2_analysis.R ##
## APPENDIX A.3 GENERATED IN study3_analysis.R ##

# Appendix B: Respondent Demographics
study2_demos <- study2_data %>% subset(!duplicated(id))
study3_demos <- study3_data %>% subset(!duplicated(id))
study4_demos <- study4_data %>% subset(!duplicated(id))
study5_demos <- study5_data %>% subset(!duplicated(id))

## Age
### Study 1
((study1_data$age >= 18 & study1_data$age <= 24) %>% mean()) %>% round(3)
((study1_data$age >= 25 & study1_data$age <= 34) %>% mean()) %>% round(3)
((study1_data$age >= 35 & study1_data$age <= 44) %>% mean()) %>% round(3)
((study1_data$age >= 45 & study1_data$age <= 54) %>% mean()) %>% round(3)
((study1_data$age >= 55 & study1_data$age <= 64) %>% mean()) %>% round(3)
((study1_data$age >= 65 & study1_data$age <= 74) %>% mean()) %>% round(3)
(((study1_data$age >= 75) %>% mean()) %>% round(3))

### Study 2
((study2_demos$age >= 18 & study2_demos$age <= 24) %>% mean()) %>% round(3)
((study2_demos$age >= 25 & study2_demos$age <= 34) %>% mean()) %>% round(3)
((study2_demos$age >= 35 & study2_demos$age <= 44) %>% mean()) %>% round(3)
((study2_demos$age >= 45 & study2_demos$age <= 54) %>% mean()) %>% round(3)
((study2_demos$age >= 55 & study2_demos$age <= 64) %>% mean()) %>% round(3)
((study2_demos$age >= 65 & study2_demos$age <= 74) %>% mean()) %>% round(3)
(((study2_demos$age >= 75) %>% mean()) %>% round(3))

### Study 3
((study3_demos$age >= 18 & study3_demos$age <= 24) %>% mean()) %>% round(3)
((study3_demos$age >= 25 & study3_demos$age <= 34) %>% mean()) %>% round(3)
((study3_demos$age >= 35 & study3_demos$age <= 44) %>% mean()) %>% round(3)
((study3_demos$age >= 45 & study3_demos$age <= 54) %>% mean()) %>% round(3)
((study3_demos$age >= 55 & study3_demos$age <= 64) %>% mean()) %>% round(3)
((study3_demos$age >= 65 & study3_demos$age <= 74) %>% mean()) %>% round(3)
(((study3_demos$age >= 75) %>% mean()) %>% round(3))

### Study 4
((study4_demos$age >= 18 & study4_demos$age <= 24) %>% mean()) %>% round(3)
((study4_demos$age >= 25 & study4_demos$age <= 34) %>% mean()) %>% round(3)
((study4_demos$age >= 35 & study4_demos$age <= 44) %>% mean()) %>% round(3)
((study4_demos$age >= 45 & study4_demos$age <= 54) %>% mean()) %>% round(3)
((study4_demos$age >= 55 & study4_demos$age <= 64) %>% mean()) %>% round(3)
((study4_demos$age >= 65 & study4_demos$age <= 74) %>% mean()) %>% round(3)
(((study4_demos$age >= 75) %>% mean()) %>% round(3))

### Study 5
((study5_demos$age >= 18 & study5_demos$age <= 24) %>% mean()) %>% round(3)
((study5_demos$age >= 25 & study5_demos$age <= 34) %>% mean()) %>% round(3)
((study5_demos$age >= 35 & study5_demos$age <= 44) %>% mean()) %>% round(3)
((study5_demos$age >= 45 & study5_demos$age <= 54) %>% mean()) %>% round(3)
((study5_demos$age >= 55 & study5_demos$age <= 64) %>% mean()) %>% round(3)
((study5_demos$age >= 65 & study5_demos$age <= 74) %>% mean()) %>% round(3)
(((study5_demos$age >= 75) %>% mean()) %>% round(3))

## Gender
study1_data$gender %>% table() %>% prop.table() %>% round(3)
study2_demos$gender %>% table() %>% prop.table() %>% round(3)
study3_demos$gender %>% table() %>% prop.table() %>% round(3)
study4_demos$gender %>% table() %>% prop.table() %>% round(3)
study5_demos$gender %>% table() %>% prop.table() %>% round(3)

## Race
study1_data$race %>% table() %>% prop.table() %>% round(3)
study2_demos$race %>% table() %>% prop.table() %>% round(3)
study3_demos$race %>% table() %>% prop.table() %>% round(3)
study4_demos$race %>% table() %>% prop.table() %>% round(3)
study5_demos$race %>% table() %>% prop.table() %>% round(3)

## Hispanic
study1_data$hispanic %>% table() %>% prop.table() %>% round(3)
study2_demos$hispanic %>% table() %>% prop.table() %>% round(3)
study3_demos$hispanic %>% table() %>% prop.table() %>% round(3)
study4_demos$hispanic %>% table() %>% prop.table() %>% round(3)
study5_demos$hispanic %>% table() %>% prop.table() %>% round(3)

## Education
study1_data$edu %>% table() %>% prop.table() %>% round(3)
study2_demos$edu %>% table() %>% prop.table() %>% round(3)
study3_demos$edu %>% table() %>% prop.table() %>% round(3)
study4_demos$edu %>% table() %>% prop.table() %>% round(3)
study5_demos$edu %>% table() %>% prop.table() %>% round(3)

## APPENDIX D MODELS / TABLES GENERATED IN study4_analysis.R ##

# Appendix E: Comparative Effects of Shared Policy Preferences
## Dropping occupational licensing issue, as respondent preferences were measured,
## post-treatment, as well as respondents assigned to the party-only condition
study2_matchPolicy_data <- study2_data %>% 
  subset(issue != 'Occupational Licensing' & info_condition != 'Party')

## Thermometer ratings as DV
study2_matchPolicy_branded_therm_model <- 
  lmer(therm ~ match_policy*party_pres + vignette_num + (1|id), 
       data = study2_matchPolicy_data %>% subset(issue != 'Mobile Data' & issue != 'Eminent Domain'))
study2_matchPolicy_branded_therm_model %>% summary()

study2_matchPolicy_unbranded_therm_model <- 
  lmer(therm ~ match_policy*party_pres + vignette_num + (1|id), 
       data = study2_matchPolicy_data %>% subset(issue == 'Mobile Data' | issue == 'Eminent Domain'))
study2_matchPolicy_unbranded_therm_model %>% summary()

## Social closeness as DV
study2_matchPolicy_branded_socialClose_model <- 
  lmer(social_close ~ match_policy*party_pres + vignette_num + (1|id),
       data = study2_matchPolicy_data %>% subset(issue != 'Mobile Data' & issue != 'Eminent Domain'))
study2_matchPolicy_branded_socialClose_model %>% summary()

study2_matchPolicy_unbranded_socialClose_model <- 
  lmer(social_close ~ match_policy*party_pres + vignette_num + (1|id),
       data = study2_matchPolicy_data %>% subset(issue == 'Mobile Data' | issue == 'Eminent Domain'))
study2_matchPolicy_unbranded_socialClose_model %>% summary()

## Creating Appendix E.1 
stargazer(study2_matchPolicy_unbranded_therm_model, study2_matchPolicy_branded_therm_model, 
          study2_matchPolicy_unbranded_socialClose_model, study2_matchPolicy_branded_socialClose_model,
          style = 'ajps',
          dep.var.labels = c('Thermometer', 'Social Closeness'),
          column.labels = c('Unbranded Issues', 'Party-Branded Issues', 
                            'Unbranded Issues', 'Party-Branded Issues'),
          covariate.labels = c('MatchPolicy', 'PartyPresent', 'Vignette 2', 
                               'Vignette 3', 'MatchPolicy*PartyPresent'))

## APPENDIX E.2 GENERATED IN study2_analysis.R ##

# Appendix F: Controlling for Social Facts
## Study 2 models
### Unbranded issues
study2_socialFact_unbranded_therm_model <- 
lmer(therm ~ match_party*policy_pres + vignette_num + democrat*state + democrat*hobby + 
       democrat*job + (1|id), 
     data = study2_data %>% 
       subset(party_pres == 'Yes' & (policy_type == 'Unbranded' | policy_type == 'No Policy')))

study2_socialFact_unbranded_socialClose_model <- 
lmer(social_close ~ match_party*policy_pres + vignette_num + democrat*state + democrat*hobby + 
       democrat*job + (1|id), 
     data = study2_data %>% 
       subset(party_pres == 'Yes' & (policy_type == 'Unbranded' | policy_type == 'No Policy')))

### Party-branded issues
study2_socialFact_branded_therm_model <- 
lmer(therm ~ match_party*policy_pres + vignette_num + democrat*state + democrat*hobby + 
       democrat*job + (1|id), 
     data = study2_data %>% 
       subset(party_pres == 'Yes' & (policy_type != 'Unbranded')))

study2_socialFact_branded_socialClose_model <-
lmer(social_close ~ match_party*policy_pres + vignette_num + democrat*state + democrat*hobby + 
       democrat*job + (1|id), 
     data = study2_data %>% 
       subset(party_pres == 'Yes' & (policy_type != 'Unbranded')))

## Study 3 models
### Unbranded issues
study3_socialFact_unbranded_model <-
lmer(therm ~ match_party*policy_pres + vignette_num + democrat*state + democrat*hobby + 
       democrat*job + (1|id), data = study3_data %>%
       subset(policy_type == 'Unbranded' | policy_type == 'No Policy'))

### Party-branded issues
study3_socialFact_branded_model <-
lmer(therm ~ match_party*policy_pres + vignette_num + democrat*state + democrat*hobby + 
       democrat*job + (1|id), data = study3_data %>%
       subset(policy_type != 'Unbranded'))

## Creating Appendix F
stargazer(study2_socialFact_unbranded_therm_model, study2_socialFact_unbranded_socialClose_model,
          study2_socialFact_branded_therm_model, study2_socialFact_branded_socialClose_model,
          study3_socialFact_unbranded_model, study3_socialFact_branded_model,
          style = 'ajps',
          omit = 'state|hobby|job|democrat',
          covariate.labels = c('MatchParty', 'PolicyPresent', 
                               'Vignette 2', 'Vignette 3', 
                               'MatchParty*PolicyPresent'),
          column.labels = c('Study 2 (Unbranded Issues)', 'Study 2 (Party-Branded Issues)',
                            'Study 3 (Unbranded Issues)', 'Study 3 (Party-Branded Issues)'),
          column.separate = c(2, 2, 1, 1),
          dep.var.labels = c('Thermometer', 'Social Closeness', 'Thermometer',
                             'Social Closeness', 'Thermometer', 'Thermometer'))

## APPENDIX G MODELS / TABLES GENERATED IN study5_analysis.R ##

