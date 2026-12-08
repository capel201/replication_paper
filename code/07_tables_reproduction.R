# this script makes the reproduction table: original vs. reproduced results, Studies 2 and 3

# the plan:
## 1. pull the estimates and SEs out of the models from 02_reproduce_study_2.R and 03_reproduce_study_3.R
## 2. add the original numbers from the article, typed by hand, and save everything as a .csv
## 3. turn it into the LaTeX table that the paper includes

# load the relevant packages for this script
# install.packages(c("lme4", "tidyverse"))
library(lme4)
library(tidyverse)

# step 1: study 2 --------------------------------------------------------------
## load the study 2 models, created by 02_reproduce_study_2.R
load("output/models/study2_models.RData")

## summary(model)$coefficients is a small table with the Estimate and Std. Error of each row
## we save these tables now, because the study 3 models have the same names
## and loading them will replace the study 2 models
study2_unbranded_therm_coefs <- summary(unbranded_therm_model)$coefficients
study2_branded_therm_coefs <- summary(branded_therm_model)$coefficients
study2_interact_therm_coefs <- summary(interact_therm_model)$coefficients

study2_unbranded_social_close_coefs <- summary(unbranded_social_close_model)$coefficients
study2_branded_social_close_coefs <- summary(branded_social_close_model)$coefficients
study2_interact_social_close_coefs <- summary(interact_social_close_model)$coefficients

## number of respondents in study 2, for the note under the table
### ngrps() counts the groups in (1|id), so it gives the number of respondents in the model
study2_n_respondents <- ngrps(interact_therm_model)

# step 1: study 3 --------------------------------------------------------------
## load the study 3 models, created by 03_reproduce_study_3.R
load("output/models/study3_models.RData")

study3_unbranded_therm_coefs <- summary(unbranded_therm_model)$coefficients
study3_branded_therm_coefs <- summary(branded_therm_model)$coefficients
study3_interact_therm_coefs <- summary(interact_therm_model)$coefficients
study3_loyalty_therm_coefs <- summary(loyalty_therm_model)$coefficients
study3_loyalty_diff_therm_coefs <- summary(loyalty_diff_therm_model)$coefficients

## number of respondents in study 3, for the note under the table
study3_n_respondents <- ngrps(interact_therm_model)

# step 2: building the table ---------------------------------------------------
## one row per result, in the same order for every column
## [row, column] picks one number out of a coefficient table
## the article reports the four "Difference" rows as positive numbers,
## but in our models they are negative (it is the same number, just compared the other way)
## so we multiply them by -1 to match the article

reproduction_table <- data.frame(
  study = c("Study 2", "Study 2", "Study 2", "Study 2",
            "Study 2", "Study 2", "Study 2", "Study 2",
            "Study 3", "Study 3", "Study 3", "Study 3",
            "Study 3", "Study 3", "Study 3"),
  outcome = c("Thermometer", "Thermometer", "Thermometer", "Thermometer",
              "Social closeness", "Social closeness", "Social closeness", "Social closeness",
              "Thermometer", "Thermometer", "Thermometer", "Thermometer",
              "Thermometer", "Thermometer", "Thermometer"),
  result = c("Party effect, no policy",
             "Change, unbranded",
             "Change, party-branded",
             "Difference, branded vs. unbranded",
             "Party effect, no policy",
             "Change, unbranded",
             "Change, party-branded",
             "Difference, branded vs. unbranded",
             "Party effect, no policy",
             "Change, unbranded",
             "Change, party-branded",
             "Difference, branded vs. unbranded",
             "Change, party-loyal",
             "Change, party-disloyal",
             "Difference, disloyal vs. loyal"),
  ## the original numbers, typed by hand
  ## most come from the regression tables in the online appendix (SI):
  ### Appendix A.1 for study 2, Appendix A.3 for study 3 (3 decimals)
  ## the 4 "Difference" rows are not in the appendix, they come from the article text (2 decimals)
  original_estimate = c(21.046, -6.015, -12.141, 6.03,
                        0.532, -0.104, -0.248, 0.14,
                        17.820, -7.013, -10.306, 3.33,
                        -7.125, -13.518, 6.39),
  original_se = c(1.251, 1.552, 1.796, 1.47,
                  0.037, 0.046, 0.053, 0.04,
                  1.214, 1.722, 1.660, 1.78,
                  2.241, 2.232, 2.71),
  ## the numbers from our models
  reproduced_estimate = c(study2_unbranded_therm_coefs["match_partyYes", "Estimate"],
                          study2_unbranded_therm_coefs["match_partyYes:policy_presYes", "Estimate"],
                          study2_branded_therm_coefs["match_partyYes:policy_presYes", "Estimate"],
                          -1 * study2_interact_therm_coefs["match_partyYes:party_brandedYes", "Estimate"],
                          study2_unbranded_social_close_coefs["match_partyYes", "Estimate"],
                          study2_unbranded_social_close_coefs["match_partyYes:policy_presYes", "Estimate"],
                          study2_branded_social_close_coefs["match_partyYes:policy_presYes", "Estimate"],
                          -1 * study2_interact_social_close_coefs["match_partyYes:party_brandedYes", "Estimate"],
                          study3_unbranded_therm_coefs["match_partyYes", "Estimate"],
                          study3_unbranded_therm_coefs["match_partyYes:policy_presYes", "Estimate"],
                          study3_branded_therm_coefs["match_partyYes:policy_presYes", "Estimate"],
                          -1 * study3_interact_therm_coefs["match_partyYes:party_brandedYes", "Estimate"],
                          study3_loyalty_therm_coefs["match_partyYes:policy_typeLoyal", "Estimate"],
                          study3_loyalty_therm_coefs["match_partyYes:policy_typeDisloyal", "Estimate"],
                          -1 * study3_loyalty_diff_therm_coefs["match_partyYes:policy_type_relevelDisloyal", "Estimate"]),
  reproduced_se = c(study2_unbranded_therm_coefs["match_partyYes", "Std. Error"],
                    study2_unbranded_therm_coefs["match_partyYes:policy_presYes", "Std. Error"],
                    study2_branded_therm_coefs["match_partyYes:policy_presYes", "Std. Error"],
                    study2_interact_therm_coefs["match_partyYes:party_brandedYes", "Std. Error"],
                    study2_unbranded_social_close_coefs["match_partyYes", "Std. Error"],
                    study2_unbranded_social_close_coefs["match_partyYes:policy_presYes", "Std. Error"],
                    study2_branded_social_close_coefs["match_partyYes:policy_presYes", "Std. Error"],
                    study2_interact_social_close_coefs["match_partyYes:party_brandedYes", "Std. Error"],
                    study3_unbranded_therm_coefs["match_partyYes", "Std. Error"],
                    study3_unbranded_therm_coefs["match_partyYes:policy_presYes", "Std. Error"],
                    study3_branded_therm_coefs["match_partyYes:policy_presYes", "Std. Error"],
                    study3_interact_therm_coefs["match_partyYes:party_brandedYes", "Std. Error"],
                    study3_loyalty_therm_coefs["match_partyYes:policy_typeLoyal", "Std. Error"],
                    study3_loyalty_therm_coefs["match_partyYes:policy_typeDisloyal", "Std. Error"],
                    study3_loyalty_diff_therm_coefs["match_partyYes:policy_type_relevelDisloyal", "Std. Error"])
)

## rounding our numbers to 3 decimals, like the appendix
### we don't round to 2 decimals: a number like -6.0149 would become -6.01,
### while the appendix's -6.015 would become -6.02, a fake gap created only by rounding
reproduction_table$reproduced_estimate <- reproduction_table$reproduced_estimate %>% round(3)
reproduction_table$reproduced_se <- reproduction_table$reproduced_se %>% round(3)

## checking if the original and reproduced numbers are the same (TRUE = same)
### abs() is the absolute value: the gap between the two numbers, without the minus sign
### a gap of 0.005 or less is only rounding (for example, 6.03 in the article vs. 6.031 in our model)
abs(reproduction_table$original_estimate - reproduction_table$reproduced_estimate) <= 0.005
abs(reproduction_table$original_se - reproduction_table$reproduced_se) <= 0.005
#### result: all TRUE, every estimate and SE matches the original

## checking the table: the original and reproduced columns should be (almost) the same
reproduction_table

# saving the numbers as a .csv file (easy to open and check) ------------------
write.csv(reproduction_table, "output/tables/table_reproduction.csv", row.names = FALSE)

# step 3: making the LaTeX table for the paper ---------------------------------
## the paper only includes this .tex file with \input{}, so there is no code in the paper

## putting the estimate and the SE in one cell, like "21.046 (1.251)"
### formatC(format = "f", digits = 3) always shows 3 decimals, so 1.66 is shown as 1.660
reproduction_table$original <- paste0(formatC(reproduction_table$original_estimate, format = "f", digits = 3),
                                      " (", formatC(reproduction_table$original_se, format = "f", digits = 3), ")")
reproduction_table$reproduced <- paste0(formatC(reproduction_table$reproduced_estimate, format = "f", digits = 3),
                                        " (", formatC(reproduction_table$reproduced_se, format = "f", digits = 3), ")")

## the "Difference" rows only have 2 decimals in the article, so we show the original with 2 decimals
### grepl() checks if the result name contains the word "Difference" (TRUE or FALSE)
### ifelse() uses the 2-decimal version when TRUE, and keeps the 3-decimal version when FALSE
reproduction_table$original <- ifelse(grepl("Difference", reproduction_table$result),
                                      paste0(formatC(reproduction_table$original_estimate, format = "f", digits = 2),
                                             " (", formatC(reproduction_table$original_se, format = "f", digits = 2), ")"),
                                      reproduction_table$original)

## shortening "Study 2" to "2" so the column is narrow (the column title already says Study)
reproduction_table$study <- gsub("Study ", "", reproduction_table$study)

## making the LaTeX code of the table
### kable() turns a data frame into a table; format = "latex" gives LaTeX code
### booktabs = TRUE gives the clean horizontal lines used in journals
### label = "reproduction" lets us refer to it in the paper with \ref{tab:reproduction}
reproduction_latex <- knitr::kable(reproduction_table[, c("study", "outcome", "result", "original", "reproduced")],
                                   col.names = c("Study", "Outcome", "Result", "Original", "Reproduced"),
                                   align = "lllrr",
                                   format = "latex", booktabs = TRUE,
                                   caption = "Original and reproduced results (Studies 2 and 3)",
                                   label = "reproduction")

## adding a note under the table
### kable() cannot add a note, so we add it to the LaTeX code ourselves
### sub() replaces the first "\end{table}" with the note followed by "\end{table}"
### fixed = TRUE means the text is matched exactly, not as a pattern
### format(big.mark = ",") writes 1628 as 1,628
table_note <- paste0("\\par\\vspace{4pt}\n{\\footnotesize \\textit{Note:} The original and reproduced models include the same respondents (",
                     format(study2_n_respondents, big.mark = ","), " in Study 2 and ",
                     format(study3_n_respondents, big.mark = ","), " in Study 3).}\n\\end{table}")
reproduction_latex <- sub("\\end{table}", table_note, reproduction_latex, fixed = TRUE)

## saving the LaTeX code in a .tex file
writeLines(reproduction_latex, "output/tables/table_reproduction.tex")
