# Replication of Dias and Lelkes (2022) (Studies 2 and 3)

This repo reproduces Studies 2 and 3 of Dias, Nicholas, and Yphtach Lelkes. 2022.
"The Nature of Affective Polarization: Disentangling Policy Disagreement from Partisan Identity." *American Journal of Political Science* 66(3): 775–790.

It also includes an extension that compares Democrats and Republicans.
The paper is `pub/replication_paper.pdf`.

## Structure

- `_documentation/`: the authors' replication files, codebook and supplementary material (not modified)
- `code/`: the R scripts (numbered in the order they should be run)
- `output/`: the clean data, models, tables and figures created by the scripts
- `pub/`: the paper (`replication_paper.qmd`), the PDF and the bibliography

## How to reproduce

1. Open `replication_paper.Rproj` in RStudio, so all paths start from the project folder.
2. Run the scripts in `code/` in order:
   - `01_clean_data.R`: cleans the Study 2 and 3 data
   - `02_reproduce_study_2.R` and `03_reproduce_study_3.R`: reproduce the original models
   - `04_party_asymmetry.R`: the extension models (Democrats vs. Republicans)
   - `05_tables_party_asymmetry.R`: the extension tables (`.csv`)
   - `06_composition_checks.R`: checks the extension with partisan strength in the model
   - `07_tables_reproduction.R`: the reproduction table (Table 1 in the paper)
   - `08_figures_party_asymmetry.R`: Figures 1 and 2
3. Render `pub/replication_paper.qmd` to have the PDF.

## Software

- R 4.4.3, with the packages lme4 (2.1.0), psych (2.6.5), tidyverse, showtext (0.9.8) and knitr (1.51)
- Quarto (1.3) and a LaTeX installation, to build the PDF. Script 08 also uses the LaTeX font (Latin Modern), so the figures use the same font as the paper.
