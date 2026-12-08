# =====================================================================
# Which Website Features Reveal Phishing?
# Feature importance and model comparison in R
# Dataset: UCI Phishing Websites (CSV copy)
# =====================================================================

# ---------------------------------------------------------------------
# installing packages and settings
# ---------------------------------------------------------------------

pkgs <- c("tidyverse", "caret", "rpart", "rpart.plot",
          "randomForest", "pROC")
to_install <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(to_install) > 0) install.packages(to_install)
invisible(lapply(pkgs, library, character.only = TRUE))

set.seed(2026)                       # makes results repeatable
dir.create("outputs", showWarnings = FALSE)

# ---------------------------------------------------------------------
# loading the data
# ---------------------------------------------------------------------
df <- read.csv("phishingDataset.csv")
dim(df)
str(df)
head(df)
summary(df)

names(df)[1:3]; ncol(df)     # <- the check goes here (just look at the output)
cat("number of rows (uncleaned): ", nrow(df), "/n") 

# ---------------------------------------------------------------------
# cleaning and preparing data
# ---------------------------------------------------------------------
# drop any ID / row-number column BEFORE removing duplicates
all_unique <- sapply(df, function(x) length(unique(x)) == nrow(df))
if (any(all_unique)) df <- df[, !all_unique, drop = FALSE]
dim(df)                      # expect 11055 31

# removing missing and duplicated values
colSums(is.na(df))
sum(duplicated(df))          # expect 5206
df <- df[!duplicated(df), ]  # removes exact duplicates
cat("Rows after removing duplicates:", nrow(df), "\n")   # expect 5849

# rename the label column (last column) to "Result"
names(df)[ncol(df)] <- "Result"
table(df$Result)

#in the dataset: 1 = legitimate, -1 = phishing
df$Result <- factor(ifelse(df$Result == 1, "Legitimate", "Phishing"),
                    levels = c("Phishing", "Legitimate"))  # Phishing = positive class

# features are coded with -1/0/1 - treated as catergories
feature_cols <- setdiff(names(df), "Result")
df[feature_cols] <- lapply(df[feature_cols], factor)

# remove features with only one level - carry only no info
one_level <- feature_cols[sapply(df[feature_cols],nlevels) < 2]
if (length(one_level) > 0){
  df <- df[,!names(df %in% one_level)]
  feature_cols <- setdiff(names(df),"Result")
}

# save cleaned data copy
write.csv(df, "phishing_cleaned.csv", row.names = FALSE)
cat("Cleaned dataset:", nrow(df), "rows,", ncol(df), "columns\n")

# ---------------------------------------------------------------------
# exploratory data analysis
# ---------------------------------------------------------------------
# class balance
result_tab <- as.data.frame(table(df$Result))
names(result_tab) <- c("Result","Count")
result_tab$Percent <- round(100 * result_tab$Count / sum(result_tab$Count),1)
print(result_tab)

p_result <- ggplot(result_tab, aes(Result, Count, fill = Result)) +
  geom_col() +
  geom_text(aes(label = paste0(Percent, "%")), vjust = -0.3) +
  labs(title = "Class distribution", x = NULL, y = "Number of websites") +
  theme_minimal() + theme(legend.position = "none")
print(p_result)
ggsave("outputs/class_distribution.png", p_class, width = 6, height = 4)

# feature vs class: chi-squared test and Cramer's V for every feature
cramers_v <- function(x, y) {
  tab <- table(x, y)
  chi <- suppressWarnings(chisq.test(tab, correct = FALSE))
  sqrt(as.numeric(chi$statistic) / (sum(tab) * (min(dim(tab)) - 1)))
}

assoc <- data.frame(
  Feature = feature_cols,
  P_value  = sapply(feature_cols, function(f)
    suppressWarnings(chisq.test(table(df[[f]], df$Result))$p.value)),
  Cramers_V = sapply(feature_cols, function(f) cramers_v(df[[f]], df$Result))
)

assoc <- assoc[order(-assoc$Cramers_V),]
rownames(assoc) <- NULL
print(head(assoc, 10))
write.csv(assoc, "feature_association.csv", row.names = FALSE)

p_assoc <- ggplot(head(assoc, 15),
                  aes(reorder(Feature, Cramers_V), Cramers_V)) +
  geom_col(fill = "steelblue") + coord_flip() +
  labs(title = "Top 15 features associated with phishing",
       x = NULL, y = "Cramer's V") +
  theme_minimal()
print(p_assoc)
ggsave("outputs/top_features_association.png", p_assoc, width = 7, height = 5)

# proportion plot for the single strongest feature
top_feat <- assoc$Feature[1]
p_top <- ggplot(df, aes(.data[[top_feat]], fill = Result)) +
  geom_bar(position = "fill") +
  labs(title = paste("Phishing vs legitimate by", top_feat),
       x = top_feat, y = "Proportion") +
  theme_minimal()
print(p_top)
ggsave("outputs/top_feature_proportions.png", p_top, width = 6, height = 4)

# ---------------------------------------------------------------------
# train/test split (70/30, split by class)
# ---------------------------------------------------------------------
idx <- createDataPartition(df$Result, p = 0.70, list = FALSE)
train <- df[idx,]
test <- df[-idx,]
cat("Training rows:", nrow(train), " Test rows:", nrow(test), "\n")

# ---------------------------------------------------------------------
# train models with 5-fold cross validation
# ---------------------------------------------------------------------
ctrl <- trainControl(method = "cv", number = 5,
                     classProbs = TRUE,
                     summaryFunction = twoClassSummary,
                     savePredictions = "final")

# Logistic regression
m_glm <- train(Result ~ ., data = train, method = "glm",
               family = binomial, trControl = ctrl, metric = "ROC")

# Decision tree
m_tree <- train(Result ~ ., data = train, method = "rpart",
                trControl = ctrl, metric = "ROC", tuneLength = 10)

# Random forest (takes longggg don't be impatient)
m_rf <- train(Result ~ ., data = train, method = "rf",
              trControl = ctrl, metric = "ROC", tuneLength = 3,
              ntree = 200, importance = TRUE)

# Cross-validation comparison
cv_results <- resamples(list(Logistic = m_glm, Tree = m_tree, RandomForest = m_rf))
print(summary(cv_results))
bwplot(cv_results)

# ---------------------------------------------------------------------
# evaulate unseen test set
# ---------------------------------------------------------------------
models <- list(Logistic = m_glm, Tree = m_tree, RandomForest = m_rf)
eval_one <- function(name,model){
  pred_class <- predict(model, test)
  pred_prob  <- predict(model, test, type = "prob")[, "Phishing"]
  cm  <- confusionMatrix(pred_class, test$Result, positive = "Phishing")
  roc_obj <- roc(test$Result, pred_prob, levels = c("Legitimate", "Phishing"),
                 direction = "<", quiet = TRUE)
  list(name = name, cm = cm, roc = roc_obj,
       summary = data.frame(
         Model     = name,
         Accuracy  = unname(cm$overall["Accuracy"]),
         Precision = unname(cm$byClass["Pos Pred Value"]),
         Recall    = unname(cm$byClass["Sensitivity"]),
         F1        = unname(cm$byClass["F1"]),
         AUC       = as.numeric(auc(roc_obj))
       ))
}

results <- Map(eval_one, names(models), models)

# confusion matrices
for (r in results) { cat("\n====", r$name, "====\n"); print(r$cm$table) }

# comparison table
comparison <- do.call(rbind, lapply(results, `[[`, "summary"))
rownames(comparison) <- NULL
comparison[, -1] <- round(comparison[, -1], 4)
print(comparison)
write.csv(comparison, "outputs/model_comparison.csv", row.names = FALSE)

# ROC curves
png("outputs/roc_curves.png", width = 700, height = 550)
plot(results$Logistic$roc, col = "blue", main = "ROC curves (test set)")
plot(results$Tree$roc, col = "darkgreen", add = TRUE)
plot(results$RandomForest$roc, col = "red", add = TRUE)
legend("bottomright", legend = names(results),
       col = c("blue", "darkgreen", "red"), lwd = 2)
dev.off()

# ---------------------------------------------------------------------
# feature importance
# ---------------------------------------------------------------------
imp_rf <- varImp(m_rf)
print(head(imp_rf$importance, 10))

imp_df <- data.frame(Feature = rownames(imp_rf$importance),
                     Importance = imp_rf$importance[, 1])
imp_df <- head(imp_df[order(-imp_df$Importance), ], 15)

p_imp <- ggplot(imp_df, aes(reorder(Feature, Importance), Importance)) +
  geom_col(fill = "firebrick") + coord_flip() +
  labs(title = "Random forest: top 15 features", x = NULL, y = "Importance") +
  theme_minimal()
print(p_imp)
ggsave("outputs/rf_feature_importance.png", p_imp, width = 7, height = 5)

# Decision tree picture
rpart.plot(m_tree$finalModel, main = "Decision tree")

# ---------------------------------------------------------------------
# error analysis (missed phishing sites = false negatives)
# ---------------------------------------------------------------------
test_eval <- test
test_eval$Pred <- predict(m_rf, test)
test_eval$Prob_Phishing <- predict(m_rf, test, type = "prob")[, "Phishing"]

false_neg <- test_eval[test_eval$Result == "Phishing" &
                         test_eval$Pred == "Legitimate", ]
false_pos <- test_eval[test_eval$Result == "Legitimate" &
                         test_eval$Pred == "Phishing", ]
cat("False negatives (phishing predicted legitimate):", nrow(false_neg), "\n")
cat("False positives (legitimate predicted phishing):", nrow(false_pos), "\n")

# Which feature values are most common among the missed phishing sites?
for (f in head(assoc$Feature, 5)) {
  cat("\nFeature:", f, "\n")
  print(round(prop.table(table(false_neg[[f]])), 3))
}

# ---------------------------------------------------------------------
# threshold tuning (trade false alarms against missed phishing)
# ---------------------------------------------------------------------
thresholds <- seq(0.1, 0.9, by = 0.1)
thr_tab <- do.call(rbind, lapply(thresholds, function(t) {
  pred <- factor(ifelse(test_eval$Prob_Phishing >= t, "Phishing", "Legitimate"),
                 levels = c("Phishing", "Legitimate"))
  cm <- confusionMatrix(pred, test$Result, positive = "Phishing")
  data.frame(Threshold = t,
             Precision = unname(cm$byClass["Pos Pred Value"]),
             Recall    = unname(cm$byClass["Sensitivity"]),
             Missed_phishing = sum(pred == "Legitimate" & test$Result == "Phishing"),
             False_alarms    = sum(pred == "Phishing" & test$Result == "Legitimate"))
}))
thr_tab[, 2:3] <- round(thr_tab[, 2:3], 4)
print(thr_tab)
write.csv(thr_tab, "outputs/threshold_tuning.csv", row.names = FALSE)

# ---------------------------------------------------------------------
# save everything
# ---------------------------------------------------------------------
saveRDS(m_rf, "outputs/random_forest_model.rds")
sessionInfo()