package_urls <- 
  c('https://cran.r-project.org/src/contrib/gridExtra_2.3.tar.gz', # gridExtra 2.3
    'https://cran.r-project.org/src/contrib/Archive/lme4/lme4_1.1-23.tar.gz', # lme4 1.1-23 
    'https://cran.r-project.org/src/contrib/Archive/margins/margins_0.3.23.tar.gz', # margins 0.3.23
    'https://cran.r-project.org/src/contrib/mediation_4.5.0.tar.gz', # mediation 4.5.0
    'https://cran.r-project.org/src/contrib/Archive/psych/psych_2.0.8.tar.gz', # psych 2.0.8
    'https://cran.r-project.org/src/contrib/rio_0.5.16.tar.gz', # rio 0.5.16
    'https://cran.r-project.org/src/contrib/scales_1.1.1.tar.gz', # scales 1.1.1
    'https://cran.r-project.org/src/contrib/skimr_2.1.2.tar.gz', # skimr 2.1.2
    'https://cran.r-project.org/src/contrib/stargazer_5.2.2.tar.gz', # stargazer 5.2.2
    'https://cran.r-project.org/src/contrib/tidyverse_1.3.0.tar.gz') # tidyverse 1.3.0

for (url in package_urls) {
  install.packages(url, repos = NULL, type = 'source')
}