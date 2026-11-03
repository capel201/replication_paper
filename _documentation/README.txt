The Nature of Affective Polarization: Disentangling Policy Disagreement from Partisan Identity
Nicholas C. Dias and Yphtach Lelkes – University of Pennsylvania – niccdias@upenn.edu

###

All analyses were conducted using macOS Big Sur (Version 11.2.2) and 
the R statistical software, version 4.0.3, which can be downloaded 
at these URLs:

	Mac OS X: http://lib.stat.cmu.edu/R/CRAN/bin/macosx/R-4.0.3.pkg
	Windows: http://lib.stat.cmu.edu/R/CRAN/bin/windows/base/R-4.0.3-win.exe 

The R packages needed to reproduce all components of the analysis are listed 
below. The package requirements of each analysis script are indicated at the top 
of the script, within library() commands. Use the 'install_packages.R' script to 
install the specified versions of all packages:
  
	gridExtra 2.3
	lme4 1.1-23 
	margins 0.3.23
	mediation 4.5.0
	psych 2.0.8
	rio 0.5.16
	scales 1.1.1 
	skimr 2.1.2
	stargazer 5.2.2
	tidyverse 1.3.0

Ideally, one should have RStudio installed and begin analysis from the 
'dias&Lelkes2021.Rproj' file, which will open RStudio and set the proper 
working directory automatically. Please download data from Dataverse 
in the .RData format.

STUDY 1 FILES
	study1_data.RData: Data from Study 1
	study1_analysis.R: Analysis script for Study 1

STUDY 2 FILES
	study2_data.RData: Data from Study 2
	study2_models.RData: Models from Study 2 (needed by create_figure4.R)
	study2_analysis.R: Analysis script for Study 2

STUDY 3 FILES
	study3_data.RData: Data from Study 3
	study3_models.RData: Models from Study 3 (needed by create_figure4.R)
	study3_analysis.R: Analysis script for Study 3

STUDY 4 FILES
	study4_data.RData: Data from Study 4
	study4_analysis.R: Analysis script for Study 4

STUDY 5 FILES
	study5_data.RData: Data from Study 5
	study5_analysis.R: Analysis script for Study 5

OTHER FILES
	create_figure4.R: Script for creating Figure 4
	dias&Lelkes2021.Rproj: R Project file for analyses (sets working directory)
	dias&Lelkes2021_codebook.pdf: Codebook for all datasets
	dias&Lelkes2021_repMaterials.pdf: Additional analyses and replication materials
	install_packages.R: Script for installing necessary R packages
	supInfo_analysis.R: Analysis script for Supplementary Information
	repMaterials_analysis.R: Analysis script for Replication Materials (on Dataverse)

WHICH SCRIPT REPLICATES PARTICULAR FIGURES / TABLES
	study1_analysis.R
		Manuscript: Figure 2
	study2_analysis.R
		Supplementary Information: Appendices A.1, A.2, and E.2
	study3_analysis.R
		Supplementary Information: Appendix A.3
	study4_analysis.R
		Supplementary Information: Appendix D
	study5_analysis.R
		Supplementary Information: Appendix G
	create_figure4.R
		Manuscript: Figure 4
	supInfo_analysis.R
		Supplementary Information: Appendices B, E.1, and F
	repMaterials_analysis.R
		All analyses in Replication Materials

WARNING: Loading the packages at the top of "study5_analysis.R" will overwrite the 
select() function from the tidyverse package. If you run into errors, restart R.

