# Which Website Features Reveal Phishing?

Feature importance and model comparison in R, using the UCI Phishing Websites dataset.
Individual project for ISTN732: Big Data Management and Analytics.

## Research question
Which website features best distinguish phishing sites from legitimate ones, and which classification model detects them most reliably?

## Dataset
- **Source:** Mohammad, R. and McCluskey, L. (2015). *Phishing Websites*. UCI Machine Learning Repository. https://doi.org/10.24432/C51W2X (CC BY 4.0)
- 11,055 raw records, 30 features coded -1, 0 and 1, and one class label.
- After removing the ID column and 5,206 exact duplicates: **5,849 unique records** (3,019 phishing, 2,830 legitimate).

## Method
1. Clean the data: drop the ID column, remove duplicates, convert features to categories.
2. Explore: class balance, chi-squared tests and Cramér's V for each feature.
3. Split 70/30 (stratified), then train three models with 5-fold cross-validation: logistic regression, decision tree and random forest.
4. Evaluate on the unseen test set: accuracy, precision, recall, F1, AUC, ROC curves.
5. Analyse the errors and tune the decision threshold.

## Key results (test set)

| Model | Accuracy | Precision | Recall | F1 | AUC |
|---|---|---|---|---|---|
| Logistic regression | 93.84% | 95.03% | 92.93% | 0.940 | 0.988 |
| Decision tree | 92.13% | 93.63% | 90.94% | 0.923 | 0.965 |
| Random forest | 94.70% | 95.52% | 94.14% | 0.948 | 0.991 |

- The strongest features were **SSLfinal_State** (Cramér's V about 0.75) and **URL_of_Anchor** (about 0.71).
- Random forest performed best. Lowering the threshold from 0.5 to 0.3 cut missed phishing sites from 52 to 25, at the cost of more false alarms (40 to 83).

## Repository contents
- `phishing_analysis.R`: the full analysis script
- `data/`: raw dataset (`Training Dataset.arff`) and `phishing_cleaned.csv`
- `outputs/`: charts and tables produced by the script
- `slides/`: presentation slides (PDF)

## How to run
1. Install R and RStudio.
2. Open `phishing_analysis.R` and set the working directory to the script's folder.
3. Check the file name in the data-loading line matches your CSV.
4. Run the script from the top. The packages (tidyverse, caret, rpart, rpart.plot, randomForest, pROC) install automatically. The random forest takes a few minutes to train.

## Limitations
One 70/30 split, pre-coded features from one period of time, and 64 feature patterns that appear with both labels.

## Author
Aisha Abba Omar, University of KwaZulu-Natal (2026)
