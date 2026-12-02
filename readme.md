## README

This repository contains code for data analysis and figure creation for the paper, "Challenging gene drive mosquitoes with predators reveals fitness cost".

* [data/dataset_allpred.xlsx](data/dataset_allpred.xlsx) contains all predation data.
* [relative_survival.Rmd](relative_survival.md) contains code for computing survivorship in the controls, making Figs 1-3 and S1, fitting the relative survival models and getting analytical confidence intervals, and making tables S1 and S2.
* [fitness.Rmd](fitness.md) contains code for calculating fitness costs, making Fig 4 and S2, and computing bootstrap confidence intervals. 
* [R/relative_survival_functions.R](R/relative_survival_functions.R) contains helper functions for the Rmds.
* [figures/](figures/) contains copies of each figure as PDFs and SVGs. Note that silhouettes were later added to the boxplots using phylopic (www.phylopic.org/). 
* [output/](output/) contains copies of each table as csv files. 
