# Two projects in R

These are my original postgraduate scripts from Unitec. The figures below come from my coursework reports. The datasets aren’t included, so I haven’t rerun the analyses.

## Financial crime in New Zealand

[Read the research script](./BSNS9000crime.R)

For my master’s research, I wanted to know which economic indicators tended to move with recorded financial crime in New Zealand. I used multiple regression to examine the relationships and explored trends and seasonality with STL, ARIMA and ARIMAX.

Holding the other variables constant, higher unemployment was associated with more recorded financial crime and higher disposable income with less. Household debt and the cost of living also showed positive associations. These results can’t establish what caused the changes.

One point I’d correct in my report is the conclusion about inflation. The hypothesis summary suggests a positive relationship, but the regression table gives a p-value of 0.527. I’d treat the evidence as inconclusive.

The report cites Stats NZ, the Reserve Bank of New Zealand and New Zealand Police. I’d check the dates against the original data before quoting a study period.

## Heart attack risk classification

[Read the classification script](./heartattack%20Prediction.R%20%28final%29.R)

For an insurance assignment, I compared six models using an 80/20 training and test split. I chose logistic regression and reported 64.19% accuracy.

The question I’d ask now is how many higher risk cases the model missed. If most records belong to one class, simply guessing that class every time can look quite good on accuracy alone. I’d compare each model with that baseline and check recall and precision on the same test records.

I also found that the comparison uses the gradient boosting results twice, including where the XGBoost result should be. I’d rerun the comparison before ranking the models. This was a classroom exercise and isn’t suitable for clinical or insurance decisions.

## Running the scripts

Both scripts use local Windows paths and install packages as they run. They need editing before they’ll run on another machine. I’ve left the originals intact.

- **Financial crime** expects `financialcrime.r.csv`. Replace the local path, comment out the separator lines and fit the regression before checking variance inflation factors.
- **Classification** expects `heartattack.csv`. Replace the working directory, check the predictions used in each confusion matrix and correct the XGBoost comparison.

<details>
<summary>R packages referenced in each script</summary>

**Financial crime** uses psych, ggplot2, corrplot, car, tidyverse, forecast, tseries and FinTS.

**Classification** uses dplyr, readr, ggplot2, caret, corrplot, tidyr, tidyverse, reshape2, psych, car, pROC, PRROC, randomForest, gbm, e1071, xgboost, NeuralNetTools, neuralnet, nnet and class.

</details>

I wrote the scripts for my coursework. ChatGPT helped review the code and edit these notes.
