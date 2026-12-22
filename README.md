# Alzheimer-Gray-Matter-Analysis

Does gray matter volume in the frontal and left parietal lobes help distinguish
cognitively normal adults from those with cognitive impairment? This project
explores that question with a 2,700-participant subset of the National
Alzheimer's Coordinating Center (NACC) dataset, controlling for years of education.

**[Read the full report (PDF)](<report/Parietal vs. Frontal Lobe Cortical Gray Matter Volume as Indicators of Alzheimer’s Disease.pdf>)**

__Key Findings:__ Based on the the t-test and chi-square results, there were significant correlations between the diagnosis of the patients with Alzheimer's Disease and the demographics they belonged to such as education level (high school diploma, bachelor's, etc.).

## Explore the analysis
 
| Step | What it covers |
|---|---|
| [1. Getting to know the data](analysis/01-project-intro-alzheimer-data.md) | Population, sample, and variable types |
| [2. Summarizing and visualizing](analysis/02-project-summarizing-visualizing-alzheimer.md) | Distributions of individual variables |
| [3. Exploring and modeling](analysis/03-project-subsetting-exploring-alzheimer.md) | Group comparisons, hypothesis tests, and regression |
 
## Methods and tools
 
**Methods:** data wrangling, visualization, Welch's t-tests, chi-square test, linear regression, logistic regression
 
**Tools:** R, tidyverse, janitor, broom, modelr, R Markdown
 
## Run it yourself
 
1. Clone the repo and open `Alzheimer-Gray-Matter-Analysis.Rproj`.
2. Install the packages:
 
   ```r
   install.packages(c("tidyverse", "janitor", "broom", "bayesrules", "modelr", "rmarkdown"))
   ```
 
3. Knit the `.Rmd` files in `analysis/` in order, from 01 to 03.
 
## Data source
 
[National Alzheimer's Coordinating Center (NACC)](https://www.naccdata.org/)
 
Completed by Zachary Colinco for MATH 220 (Statistics), Spring 2026.
