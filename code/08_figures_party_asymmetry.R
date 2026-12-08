# this script makes the figures for the Democrat vs. Republican comparison (the extension)

# the plan:
## 1. compute the party effect in each policy condition, for Democrats and Republicans
## 2. figure 1: plot those party effects, one panel per study
## 3. pull the branded vs. unbranded gap for Democrats, Republicans, and the difference
## 4. figure 2: plot those gaps, showing which ones are significant

# how to read the figures:
## the party effect = how much warmer people feel toward an in-party person than an
## out-party person (on the 0-100 thermometer)
## if a policy "replaces" partisan identity, the party effect gets smaller when a policy is shown
## the branded gap = party effect with a branded policy minus party effect with an unbranded
## policy. A negative gap means the branded policy shrinks the party effect more
## (this is the paper's key comparison, e.g. "Difference = 6.03" in Study 2)
## we only show studies 2 and 3, the two studies we replicated
## we only plot the thermometer, so both panels share the same 0-100 scale
### social closeness (study 2 only) is on a different scale and stays in the tables

# load the relevant packages for this script
# install.packages(c("lme4", "showtext", "tidyverse"))
library(lme4)
library(showtext)
library(tidyverse)

# using the same font as the paper ------------------------------------------------
## the pdf of the paper uses Latin Modern, the default LaTeX font
## the font files come with LaTeX, which is needed to build the paper anyway
### kpsewhich is a LaTeX tool that gives the path of a file in the LaTeX installation
### system(..., intern = TRUE) runs a terminal command and returns its output as text
font_regular <- system("kpsewhich lmroman10-regular.otf", intern = TRUE)
font_bold <- system("kpsewhich lmroman10-bold.otf", intern = TRUE)

### font_add() registers the font in R under the name "latin_modern"
font_add("latin_modern", regular = font_regular, bold = font_bold)
### showtext_auto() tells R to draw the text of the figures with showtext
showtext_auto()
### showtext needs the same dpi as ggsave() below, otherwise the text has the wrong size
showtext_opts(dpi = 300)

# load the models, created by 04_party_asymmetry.R
## A models: each policy vs. no policy (reference = No Policy)
load("output/models/party_asymmetry_models.RData")
## B models: branded vs. unbranded (reference = the unbranded policy)
load("output/models/party_asymmetry_branded_gap_models.RData")

# step 1: the party effect in each policy condition ------------------------------
## in the A models, the party effect in the No Policy condition is match_partyYes
## the party effect in another condition is match_partyYes + its interaction
### e.g. branded: match_partyYes + match_partyYes:party_brandedYes
## the standard error of a sum of two coefficients is not the sum of their standard errors
### we need their covariance too: var(a + b) = var(a) + var(b) + 2 * cov(a, b)
### vcov() gives the variance-covariance matrix of the coefficients
#### the diagonal holds the variances, the other cells hold the covariances

## this function does the computation for one model and one condition
### model = a model from 04_party_asymmetry.R
### interaction = the name of the interaction term, or NA for the No Policy condition
get_party_effect <- function(model, interaction) {
  ### fixef() pulls the fixed-effect coefficients out of an lmer model
  coefs <- fixef(model)
  ### as.matrix() turns the vcov output (a special Matrix object) into a regular matrix
  vcov_matrix <- as.matrix(vcov(model))

  if (is.na(interaction)) {
    estimate <- coefs[["match_partyYes"]]
    variance <- vcov_matrix["match_partyYes", "match_partyYes"]
  } else {
    estimate <- coefs[["match_partyYes"]] + coefs[[interaction]]
    variance <- vcov_matrix["match_partyYes", "match_partyYes"] +
      vcov_matrix[interaction, interaction] +
      2 * vcov_matrix["match_partyYes", interaction]
  }

  ### data.frame() makes a one-row data frame with the result
  data.frame(estimate = estimate, se = sqrt(variance))
}

## the interaction terms: party_branded No = unbranded policy, Yes = branded policy
unbranded_term <- "match_partyYes:party_brandedNo"
branded_term <- "match_partyYes:party_brandedYes"

## one row per study, group and condition, written out so each line is easy to check
party_effects <- bind_rows(
  get_party_effect(study2_dem_therm_model, NA) %>% mutate(study = "Study 2", group = "Democrats", condition = "No policy"),
  get_party_effect(study2_dem_therm_model, unbranded_term) %>% mutate(study = "Study 2", group = "Democrats", condition = "Unbranded policy"),
  get_party_effect(study2_dem_therm_model, branded_term) %>% mutate(study = "Study 2", group = "Democrats", condition = "Branded policy"),
  get_party_effect(study2_rep_therm_model, NA) %>% mutate(study = "Study 2", group = "Republicans", condition = "No policy"),
  get_party_effect(study2_rep_therm_model, unbranded_term) %>% mutate(study = "Study 2", group = "Republicans", condition = "Unbranded policy"),
  get_party_effect(study2_rep_therm_model, branded_term) %>% mutate(study = "Study 2", group = "Republicans", condition = "Branded policy"),
  get_party_effect(study3_dem_therm_model, NA) %>% mutate(study = "Study 3", group = "Democrats", condition = "No policy"),
  get_party_effect(study3_dem_therm_model, unbranded_term) %>% mutate(study = "Study 3", group = "Democrats", condition = "Unbranded policy"),
  get_party_effect(study3_dem_therm_model, branded_term) %>% mutate(study = "Study 3", group = "Democrats", condition = "Branded policy"),
  get_party_effect(study3_rep_therm_model, NA) %>% mutate(study = "Study 3", group = "Republicans", condition = "No policy"),
  get_party_effect(study3_rep_therm_model, unbranded_term) %>% mutate(study = "Study 3", group = "Republicans", condition = "Unbranded policy"),
  get_party_effect(study3_rep_therm_model, branded_term) %>% mutate(study = "Study 3", group = "Republicans", condition = "Branded policy")
)

## 95% confidence intervals: estimate +/- 1.96 standard errors
party_effects$ci_low <- party_effects$estimate - 1.96 * party_effects$se
party_effects$ci_high <- party_effects$estimate + 1.96 * party_effects$se

## ordering the conditions so No policy is at the top of each panel
### ggplot puts the first factor level at the bottom of the y axis, so we reverse the order
party_effects$condition <- party_effects$condition %>%
  factor(levels = rev(c("No policy", "Unbranded policy", "Branded policy")))
party_effects$group <- party_effects$group %>% factor(levels = c("Democrats", "Republicans"))

## checking the numbers against the tables
### the No policy rows should match the match_partyYes rows of table3_within_party.csv
party_effects %>% mutate(across(c(estimate, se, ci_low, ci_high), ~ round(.x, 2)))
#### result: in study 2, the Democrat party effect starts at 23.15 and falls to 8.12 with a branded policy

# step 2: figure 1, the party effect by condition --------------------------------
## the black and white look:
### Democrats = black filled circles, Republicans = grey filled triangles
### position_dodge() moves the two groups apart a little so they do not overlap
### reverse = TRUE puts Democrats above Republicans, in the same order as the legend
dodge <- position_dodge(width = 0.7, reverse = TRUE)

figure1_party_effect <- ggplot(party_effects) +
  aes(x = estimate, y = condition, shape = group, colour = group) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey55", linewidth = 0.3) +
  geom_errorbar(aes(xmin = ci_low, xmax = ci_high),
                width = 0, linewidth = 0.6, position = dodge, orientation = "y") +
  geom_point(size = 2.4, position = dodge) +
  ### geom_text() writes the estimate above each dot, with 2 decimals like in the text
  #### formatC(format = "f", digits = 2) keeps 2 decimals, also when the last one is 0
  #### vjust = -0.9 moves the label up, just above the dot
  geom_text(aes(label = formatC(estimate, format = "f", digits = 2)),
            position = dodge, vjust = -0.9, size = 3.2,
            family = "latin_modern", show.legend = FALSE) +
  facet_wrap(~ study, ncol = 2) +
  scale_colour_manual(values = c("Democrats" = "black", "Republicans" = "grey55")) +
  scale_shape_manual(values = c("Democrats" = 16, "Republicans" = 17)) +
  labs(x = "Party effect (thermometer points)",
       y = NULL, colour = NULL, shape = NULL) +
  theme_minimal(base_size = 12, base_family = "latin_modern") +
  theme(legend.position = "bottom",
        legend.text = element_text(size = 11),
        strip.text = element_text(size = 12, face = "bold", hjust = 0),
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        panel.spacing = unit(1.5, "lines"),
        plot.background = element_rect(fill = "white", colour = NA))
figure1_party_effect

# step 3: the branded vs. unbranded gap -------------------------------------------
## in the B models the reference is the unbranded policy, so the interaction with the
## branded policy IS the gap (party effect with branded minus party effect with unbranded)
## the difference between Republicans and Democrats is the 3-way term of the asym models
### same term with ":respondent_partyRepublican" at the end

## this function pulls one coefficient out of a model as a one-row data frame
get_coef <- function(model, term) {
  coef_table <- summary(model)$coefficients
  data.frame(estimate = coef_table[term, "Estimate"],
             se = coef_table[term, "Std. Error"],
             t = coef_table[term, "t value"])
}

gap_term <- "match_partyYes:party_branded_unbr_refYes"
diff_term <- "match_partyYes:party_branded_unbr_refYes:respondent_partyRepublican"

## one row per study and group
branded_gaps <- bind_rows(
  get_coef(study2_dem_therm_branded_gap_model, gap_term) %>% mutate(study = "Study 2", group = "Democrats"),
  get_coef(study3_dem_therm_branded_gap_model, gap_term) %>% mutate(study = "Study 3", group = "Democrats"),
  get_coef(study2_rep_therm_branded_gap_model, gap_term) %>% mutate(study = "Study 2", group = "Republicans"),
  get_coef(study3_rep_therm_branded_gap_model, gap_term) %>% mutate(study = "Study 3", group = "Republicans"),
  get_coef(study2_asym_therm_branded_gap_model, diff_term) %>% mutate(study = "Study 2", group = "Republicans minus Democrats"),
  get_coef(study3_asym_therm_branded_gap_model, diff_term) %>% mutate(study = "Study 3", group = "Republicans minus Democrats")
)

## p-values with the normal approximation, like in 05_tables_party_asymmetry.R
branded_gaps$p <- 2 * pnorm(-abs(branded_gaps$t))
branded_gaps$significant <- case_when(
  branded_gaps$p < 0.05 ~ "Significant (p < .05)",
  TRUE ~ "Not significant"
) %>% factor(levels = c("Significant (p < .05)", "Not significant"))

branded_gaps$ci_low <- branded_gaps$estimate - 1.96 * branded_gaps$se
branded_gaps$ci_high <- branded_gaps$estimate + 1.96 * branded_gaps$se

## Study 2 on top of the y axis, and the panels in this order
branded_gaps$study <- branded_gaps$study %>% factor(levels = c("Study 3", "Study 2"))
branded_gaps$group <- branded_gaps$group %>%
  factor(levels = c("Democrats", "Republicans", "Republicans minus Democrats"))

branded_gaps %>% mutate(across(c(estimate, se, t, p, ci_low, ci_high), ~ round(.x, 2)))
#### result: in study 2, the branded gap is -9.28 for Democrats (the branded policy shrinks the party effect 9 points more), but only -0.46 for Republicans

# step 4: figure 2, the branded gap -------------------------------------------------
## same style as the coefficient plots in the crumbling center article:
### filled points with solid lines = significant, open points with dotted lines = not significant
figure2_branded_gap <- ggplot(branded_gaps) +
  aes(x = estimate, y = study) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey55", linewidth = 0.3) +
  geom_errorbar(aes(xmin = ci_low, xmax = ci_high, linetype = significant),
                width = 0, linewidth = 0.7, orientation = "y") +
  ### fill = "white" makes shape 21 an open circle with a white middle
  geom_point(aes(shape = significant), size = 2.6, fill = "white", stroke = 0.8) +
  ### the estimate above each dot, same as in figure 1
  geom_text(aes(label = formatC(estimate, format = "f", digits = 2)),
            vjust = -1.1, size = 3.2, family = "latin_modern") +
  facet_wrap(~ group, nrow = 1) +
  scale_linetype_manual(values = c("Significant (p < .05)" = "solid", "Not significant" = "dotted")) +
  scale_shape_manual(values = c("Significant (p < .05)" = 16, "Not significant" = 21)) +
  labs(x = "Branded minus unbranded (thermometer points)",
       y = NULL, linetype = NULL, shape = NULL) +
  theme_minimal(base_size = 12, base_family = "latin_modern") +
  theme(legend.position = "bottom",
        legend.text = element_text(size = 11),
        legend.key.width = unit(2, "lines"),
        strip.text = element_text(size = 11, face = "bold", hjust = 0),
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        panel.spacing = unit(1.5, "lines"),
        plot.background = element_rect(fill = "white", colour = NA))
figure2_branded_gap

# saving the figures -----------------------------------------------------------------
## the paper (pub/replication_paper.qmd) includes these figures in the extension section
### dpi = 300 keeps the png sharp in the pdf of the paper
ggsave("output/figures/figure1_party_effect_by_condition.png", figure1_party_effect,
       width = 8, height = 4.4, dpi = 300)
ggsave("output/figures/figure2_branded_gap.png", figure2_branded_gap,
       width = 9, height = 3, dpi = 300)
