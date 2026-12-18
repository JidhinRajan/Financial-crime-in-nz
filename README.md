# Applied analytics in R

Two individual postgraduate projects at Unitec, Auckland. The first examines economic indicators and financial crime in New Zealand. The second asks whether a classifier can distinguish between two risk labels well enough to support a proposed insurance use case.

| Project | Main question | Original work |
| --- | --- | --- |
| [Financial crime in New Zealand](#financial-crime-in-new-zealand) | Which economic indicators were associated with recorded financial crime? | [Research script](./BSNS9000crime.R) |
| [Heart attack risk classification](#heart-attack-risk-classification) | Does the model improve on a simple baseline? | [Classification script](./heartattack%20Prediction.R%20%28final%29.R) |

**Reproduction status**  
The scripts preserve the original coursework. The results below come from the submitted reports. The source CSV files are absent, so the results have not been independently reproduced here. The scripts need changes before a clean run. No personal records or assignment cover sheets are included.

## Financial crime in New Zealand

**Master of Applied Business (Business Analytics) | BSNS 9000**

I examined how recorded financial crime varied with unemployment, inflation, household disposable income, household debt and the cost of living. I used multiple regression to examine associations and time-series models to explore forecasting with economic predictors.

### What the regression showed

The estimates below are from the multiple regression table in the report. They describe associations conditional on the other included variables. They do not establish causation.

| Indicator | Direction | Reported p-value |
| --- | --- | --- |
| Unemployment | Positive | < 0.001 |
| Household disposable income | Negative | < 0.001 |
| Household debt | Positive | 0.004 |
| Cost of living | Positive | 0.027 |
| Inflation | Negative, statistically inconclusive | 0.527 |

The report's hypothesis summary marks a positive inflation relationship as supported. The regression table does not support that conclusion. I would treat the effect of inflation as unresolved.

### How to interpret the time series

- The report names Stats NZ, the Reserve Bank of New Zealand and New Zealand Police as sources. Exact series identifiers and the joins between sources still need verification.
- The regression has 90 residual degrees of freedom and six estimated coefficients including the intercept. This implies 96 observations. The R script specifies quarterly frequency without a calendar start. The original time index is needed to confirm coverage and check for gaps.
- The analysis includes checks for multicollinearity and stationarity, seasonal decomposition, ARIMA and ARIMAX modelling, and sensitivity analysis. Before using any forecasts, check the dates of the training and validation periods and compare performance against a seasonal baseline.

## Heart attack risk classification

**Data Analytics and Intelligence | COMP8811 | 2024**

I explored whether health and lifestyle variables could help distinguish the risk labels in an academic dataset. Personalised insurance pricing was the proposed business context. The study did not establish that the predictions are suitable for clinical decisions or insurance pricing.

### Approach

1. Prepare categorical features, split blood pressure into systolic and diastolic measures, and explore distributions and correlations.
2. Partition the data into approximately 80% training and 20% test records. The script configures five-fold cross-validation for several models.
3. Explore logistic regression, random forest, gradient boosting, k-nearest neighbours, XGBoost and a neural network.
4. Examine confusion matrices, ROC and precision-recall curves, and feature importance where available.

### What I would check before choosing a model

The assignment selected logistic regression and reported 64.19% accuracy. A model that always predicts the most common class can also achieve high accuracy while missing every case in the other class. The report describes poor separation between classes, and a code review identified errors in the comparison. The ranking remains unverified.

| Review finding | Required change before rerunning |
| --- | --- |
| The comparison chart uses the gradient boosting score twice. | Use the computed XGBoost score for its own row and verify every label against its model. |
| One logistic regression confusion matrix uses an earlier prediction object. | Use the labels from the matching fitted model and explicitly define the positive class. |
| The script calls VIF before defining its model and includes an exploratory fit on the full dataset. | Fit diagnostics on training data and keep the test set separate from model selection. |
| Missing values are replaced with zero before they are counted. | Profile missingness first, document the treatment of each field and fit preprocessing on training folds. |

A revised comparison should include a majority-class baseline, recall for the risk class, precision, balanced accuracy, F1 and precision-recall AUC on the same held-out records. Report false negatives and false positives separately so readers can see the trade-offs.

## Working with the original scripts

| Project | Expected local input | R packages referenced in the script |
| --- | --- | --- |
| Financial crime | `financialcrime.r.csv` | psych, ggplot2, corrplot, car, tidyverse, forecast, tseries, FinTS |
| Classification | `heartattack.csv` | dplyr, readr, ggplot2, caret, corrplot, tidyr, tidyverse, reshape2, psych, car, pROC, PRROC, randomForest, gbm, e1071, xgboost, NeuralNetTools, neuralnet, nnet, class |

1. Review the original scripts before running any sections. They contain machine-specific Windows paths and package installation commands.
2. Work in a separate local copy. Keep authorised data outside the repository. Confirm the source, licence, schema and target encoding before analysis.
3. Replace the absolute paths with local input paths, install dependencies separately and address the review findings above. Package versions were not pinned in the originals.
4. Run each project in a fresh R session. Save the session information, data checks and evaluation outputs alongside any revised results. Keep new results separate from the coursework figures.

## Authorship

The R scripts are my academic work. ChatGPT assisted with the retrospective code review and this documentation. The original scripts have been preserved for comparison.
