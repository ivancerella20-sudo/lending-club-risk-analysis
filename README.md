# lending-club-risk-analysis
Does the interest rate pay for the risk? Analysis of 306,380 Lending Club loans (2012–2014) in R: missing-data analysis, Multiple Factor Analysis, Ward + k-means clustering, CART and bootstrap.
# Does the interest rate pay for the risk?
### Lending Club 36-month loans, 2012–2014

Project work for *Statistical Methods for Data Mining* (Metodi Statistici per il Data Mining). The dataset is a tool: the goal is to answer one question, whether the interest rate set at origination is consistent with the borrower's risk.

## Data
306,380 Lending Club 36-month loans issued 2012–2014, all concluded (13.2% Charged Off). 42 predictors known at application; rate, grade and outcomes are never used to build the models, only to read them.

## Methods (R)
- **Pre-processing:** missing-data mechanisms (MCAR/MAR/MNAR), hot-deck imputation, outlier capping, 70/30 train/test split
- **Multiple Factor Analysis:** 5 balanced groups of variables, 4 dimensions (45.6% of inertia)
- **Clustering:** Ward on a sample, then k-means on the full training set → 5 borrower profiles
- **CART:** default probability from borrower data only, pruned by 10-fold cross-validation (1-SE rule)
- **Evaluation:** ROC/AUC, calibration, bootstrap confidence intervals

## Results
- **Ranking: yes.** The rate ranks risk slightly better than borrower data (AUC 0.647 vs 0.624).
- **Coverage: yes.** From grade B to G the return stays around 10% while default triples.
- **Uniformity: no.** Two of five profiles return 1.7–2.6 percentage points less than profiles with similar or lower risk (95% bootstrap intervals below zero).
- **Premium: no.** Beyond grade A, riskier loans do not earn more on average.

## Files
- `lending_club.R`: full analysis script
- `report.pdf`: written report (Italian)
- `slides.pptx`: presentation (Italian)

Data not included because of size: `accepted_2007_to_2018Q4.csv.gz` (Lending Club accepted loans 2007–2018).
Packages: data.table, VIM, FactoMineR, factoextra, cluster, mclust, rpart, rpart.plot, pROC, boot, ggplot2.
