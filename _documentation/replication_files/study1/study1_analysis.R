# Load packages
library(scales)
library(skimr)
library(tidyverse)

# Load data
load('study1/study1_data.RData')

# Describing how many times issues were rated
NAs_per_question <- study1_data %>% dplyr::select(ends_with('Pos')) %>% is.na() %>% colSums()

## Reorganizing information into a dataframe
NAs_per_issue <- NAs_per_question %>% names() %>% data.frame()
NAs_per_issue$num_NAs <- NAs_per_question
NAs_per_issue$num_notNAs <- 499 - NAs_per_issue$num_NAs
NAs_per_issue$issue <- NAs_per_issue$. %>% str_remove('_.*Pos')

## Dropping unneeded columns
NAs_per_issue <- NAs_per_issue %>% dplyr::select(-., -num_NAs)

## Reshaping dataframe
NAs_per_issue <- NAs_per_issue %>% group_by(issue) %>% summarise_all(max)

## Grabbing descriptive statistics
NAs_per_issue$num_notNAs %>% mean()
NAs_per_issue$num_notNAs %>% sd()

# Describing issue salience
## All issues
study1_data %>% dplyr::select(ends_with('_import')) %>% unlist() %>% mean(na.rm = T)
study1_data %>% dplyr::select(ends_with('_import')) %>% unlist() %>% sd(na.rm = T)

## Individual issue salience
### Party-branded issues
study1_data$gunAccess_import %>% mean(na.rm = T)
study1_data$gunAccess_import %>% sd(na.rm = T)

study1_data$DREAMers_import %>% mean(na.rm = T)
study1_data$DREAMers_import %>% sd(na.rm = T)

study1_data$sameSexAdopt_import %>% mean(na.rm = T)
study1_data$sameSexAdopt_import %>% sd(na.rm = T)

### Unbranded issues
study1_data$mobileData_import %>% mean(na.rm = T)
study1_data$mobileData_import %>% sd(na.rm = T)

study1_data$eminentDomain_import %>% mean(na.rm = T)
study1_data$eminentDomain_import %>% sd(na.rm = T)

study1_data$occLicenses_import %>% mean(na.rm = T)
study1_data$occLicenses_import %>% sd(na.rm = T)

## T-tests verifying comparable salience of party-branded / unbranded issues
t.test(study1_data$sameSexAdopt_import, study1_data$eminentDomain_import)
t.test(study1_data$sameSexAdopt_import, study1_data$occLicenses_import)

# Running t-tests to compare Democrats' and Republicans' perceived positions
## Grabbing issues
issues <- study1_data %>% 
  dplyr::select(ends_with('_repPos')) %>% 
  names() %>%
  str_remove('_repPos')

## Running t-tests
for (i in issues) {
  republican_colName <- paste0(i, '_repPos')
  democrat_colName <- paste0(i, '_demPos')

  republican_col <- study1_data[, republican_colName]
  democrat_col <- study1_data[, eval(democrat_colName)]
  
  result <- t.test(republican_col, democrat_col, paired = TRUE)

  print(i)
  print(result)
  print(strrep('-', 50))
}

# Generating Figure 2
## Summarizing judgments of Democrats' and Republicans' positions
partyPositions_summary <- study1_data %>% 
  dplyr::select(ends_with('repPos'), ends_with('demPos')) %>%
  skim()

## Creating new columns
partyPositions_summary$n <- nrow(study1_data) - partyPositions_summary$n_missing
partyPositions_summary$error <- partyPositions_summary$numeric.sd / sqrt(partyPositions_summary$n)

partyPositions_summary <- partyPositions_summary %>% 
  mutate('party' = case_when(
    grepl('_rep', skim_variable) ~ 'republicans',
    grepl('_dem', skim_variable) ~ 'democrats'))

partyPositions_summary$issue <- partyPositions_summary$skim_variable %>%
  str_remove('_repPos') %>%
  str_remove('_demPos')

## Selecting needed columns
partyPositions_summary <- partyPositions_summary %>% 
  dplyr::select(issue, party, numeric.mean, error) %>%
  rename(prop = numeric.mean)

## Creating dataframe to support visualization
### Reshaping data
visual_data <- partyPositions_summary %>% 
  pivot_wider(names_from = party, values_from = c(prop, error))

visual_data$prop_diff <- abs(visual_data$prop_republicans - visual_data$prop_democrats)

visual_data$mean_import <- study1_data %>% 
  dplyr::select(ends_with('import')) %>% 
  skim() %>% 
  pull(numeric.mean) %>%
  round(1)

### Generate issue-position labels
visual_data$zero_position <- c("Allow all abortion",
                               "Allow animal testing",
                               "Protect jobs from automation",
                               "Require child vaccinations",
                               "Eliminate Daylight Savings Time",
                               "Allow transgender death certificates",
                               "Decrease defense spending",
                               "Deport DREAMers",
                               "Allow eminent domain",
                               "Government decides employees benefits",
                               "Force removal of false political ads",
                               "Require felons provide DNA",
                               "Offer government health insurance",
                               "Provide fewer government services",
                               "Ensure jobs and a good standard of living",
                               "Make buying a gun harder",
                               "Require insulin price caps",
                               "Allow recreational marijuana",
                               "Government-required paid medical leave",
                               "Government aid to minorities",
                               "Prohibit sale of mobile consumer data",
                               "Require a year of national service",
                               "Allow nimbyism",
                               "Allow non-binary driver's licenses",
                               "Prohibit employee non-disclosure agreements",
                               "Require electricians to have licenses",
                               "Provide loans to rural hospitals",
                               "Allow same-sex couple adoption",
                               "Require school uniforms in public schools",
                               "Cut Social Security",
                               "Allow student-athlete sponsorships",
                               "Prohibit taxes on groceries",
                               "Prohibit imitation guns",
                               "Lower the voting age to 16", 
                               "Increase welfare spending")

visual_data$one_position <- c("Prohibit all abortion",
                              "Prohibit animal testing",
                              "Let businesses automate freely",
                              "Allow child vaccine exemptions",
                              "Keep Daylight Savings Time", 
                              "Prohibit transgender death certificates", 
                              "Increase defense spending", 
                              "Give DREAMers citizenship", 
                              "Prohibit eminent domain", 
                              "Businesses decide employee benefits", 
                              "Allow false political ads on social media", 
                              "Don't require felons provide DNA", 
                              "Private health insurance only", 
                              "Provide more government services",
                              "Let each person get ahead on their own", 
                              "Make buying a gun easier", 
                              "No restrictions on insulin pricing", 
                              "Prohibit recreational marijuana",
                              "Businesses determine paid medical leave",
                              "Let minorities help themselves", 
                              "Allow sale of mobile consumer data", 
                              "Don't require a year of national service", 
                              "Prohibit nimbyism", 
                              "Traditionally gendered driver's licenses", 
                              "Allow employee non-disclosure agreements", 
                              "Don't require electricians to have licenses", 
                              "Bankrupt rural hospitals close", 
                              "Prohibit same-sex couple adoption", 
                              "Don't require school uniforms in public schools", 
                              "Leave Social Security benefits alone", 
                              "Prohibit student-athlete sponsorships",
                              "Allow taxes on groceries", 
                              "Allow imitation guns", 
                              "Keep the voting age at 18",
                              "Decrease welfare spending")

### Making sure the right label appears on the x-axis
visual_data <- visual_data %>% mutate(newProp_republicans = case_when(
  prop_republicans >= prop_democrats ~ prop_republicans,
  prop_democrats > prop_republicans ~ (1 - prop_republicans))) %>% 
  
  mutate(newProp_democrats = case_when(
    prop_republicans >= prop_democrats ~ prop_democrats,
    prop_democrats > prop_republicans ~ (1 - prop_democrats))) %>% 
  
  mutate(xAxis_label = case_when(
    prop_republicans >= prop_democrats ~ one_position,
    prop_democrats > prop_republicans ~ zero_position)) %>% 
  
  dplyr::select(-prop_republicans, -prop_democrats) %>%
  
  rename('prop_republicans' = newProp_republicans, 'prop_democrats' = newProp_democrats)

### Reshaping data again
visual_data <- visual_data %>% 
  dplyr::select(xAxis_label, mean_import, prop_diff, prop_republicans,
         prop_democrats, error_republicans, error_democrats) %>% 
  pivot_longer(cols = c(prop_republicans, prop_democrats, error_republicans, 
                        error_democrats), 
               names_to = c('.value', 'party'), names_sep = '_')

## Generating Figure 2
ggplot(data = visual_data, aes(x = reorder(xAxis_label, prop_diff), y = prop,
                               color = party, group = party)) +
  geom_point(aes(shape = party), show.legend = FALSE, 
             position = position_dodge(width = .45), size = 2) + 
  geom_linerange(aes(ymin = prop - (1.96 * error), ymax = prop + (1.96 * error)), 
                 show.legend = FALSE, position = position_dodge(width = .45)) +
  scale_color_grey(start = .5, end = .2) + 
  scale_y_continuous(labels = scales::percent) +
  geom_text(data = visual_data, aes(label = format(mean_import, nsmall = 1), y = Inf, 
                                    group = xAxis_label), vjust = 1.5, 
            color = 'grey1', size = 2.5, show.legend = FALSE, check_overlap = TRUE) +
  xlab('Policy Stance') + 
  ylab('Perceived Support') + 
  theme_bw() + 
  theme(axis.text.x = element_text(angle = 70, hjust = 1))

