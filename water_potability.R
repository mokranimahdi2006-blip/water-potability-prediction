
# ==========================================
# WATER POTABILITY PREDICTION
# DATA MINING MINI-PROJECT
# ==========================================

# ==========================================
# GENERAL SETTINGS
# ==========================================

options(OutDec = ".")

library(tidyverse)
library(caret)
library(corrplot)
library(class)
library(pROC)
library(scales)

# Create folder for all figures
if (!dir.exists("project_images")) {
  dir.create("project_images")
}

# Function to save a ggplot and display it in RStudio
save_and_show_ggplot <- function(plot, filename,
                                 width = 10, height = 7) {
  ggsave(
    filename = file.path("project_images", filename),
    plot = plot,
    width = width,
    height = height,
    dpi = 300,
    bg = "white"
  )
  
  print(plot)
}

# Function to save a base R plot and display it in RStudio
save_and_show_base <- function(plot_function, filename,
                               width = 10, height = 7) {
  png(
    filename = file.path("project_images", filename),
    width = width,
    height = height,
    units = "in",
    res = 300,
    bg = "white"
  )
  
  plot_function()
  dev.off()
  
  # Display the same plot in RStudio
  plot_function()
}


# ==========================================
# PHASE 1: DATA LOADING AND EXPLORATION
# ==========================================

# 1. Load dataset
data <- read.csv("water_potability.csv")

# 2. Dataset dimensions
cat("Dataset dimensions:\n")
print(dim(data))

# 3. First six rows
print(head(data))

# 4. Dataset structure
str(data)

# 5. Summary statistics
summary(data)

# 6. Missing values
missing_values <- colSums(is.na(data))

cat("\nMissing values:\n")
print(missing_values)

missing_percent <- round(
  missing_values / nrow(data) * 100, 2
)

cat("\nMissing values percentage:\n")
print(missing_percent)

# 7. Target class distribution
cat("\nPotability distribution:\n")
print(table(data$Potability))

cat("\nClass percentages:\n")
print(round(
  prop.table(table(data$Potability)) * 100, 2
))

# 8. Duplicated rows
cat("\nNumber of duplicated rows:\n")
print(sum(duplicated(data)))


# ==========================================
# VISUALIZATION 1: POTABILITY DISTRIBUTION
# ==========================================

p1 <- ggplot(
  data,
  aes(
    x = factor(Potability),
    fill = factor(Potability)
  )
) +
  geom_bar(color = "black") +
  labs(
    title = "Water Potability Distribution",
    x = "Potability (0 = Not Potable, 1 = Potable)",
    y = "Number of Samples",
    fill = "Class"
  ) +
  scale_y_continuous(
    labels = label_number(
      big.mark = ",",
      decimal.mark = "."
    ),
    expand = expansion(mult = c(0, 0.08))
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold"
    ),
    axis.text = element_text(color = "black")
  )

save_and_show_ggplot(
  p1,
  "01_potability_distribution.png"
)


# ==========================================
# VISUALIZATION 2: PH DISTRIBUTION
# ==========================================

p2 <- ggplot(data, aes(x = ph)) +
  geom_histogram(
    bins = 30,
    fill = "steelblue",
    color = "black",
    na.rm = TRUE
  ) +
  labs(
    title = "Distribution of pH",
    x = "pH",
    y = "Frequency"
  ) +
  scale_x_continuous(
    labels = label_number(
      big.mark = ",",
      decimal.mark = "."
    )
  ) +
  scale_y_continuous(
    labels = label_number(
      big.mark = ",",
      decimal.mark = "."
    )
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold"
    ),
    axis.text = element_text(color = "black")
  )

save_and_show_ggplot(
  p2,
  "02_ph_distribution.png"
)


# ==========================================
# VISUALIZATION 3: CORRELATION MATRIX
# ==========================================

# Exclude the target variable Potability
cor_data <- data[
  ,
  setdiff(names(data), "Potability")
]

cor_matrix <- cor(
  cor_data,
  use = "pairwise.complete.obs"
)

draw_correlation <- function() {
  
  par(
    mar = c(1, 1, 4, 1),
    family = "sans"
  )
  
  corrplot(
    cor_matrix,
    method = "color",
    type = "upper",
    order = "original",
    addCoef.col = "black",
    number.cex = 0.75,
    number.digits = 2,
    tl.col = "black",
    tl.srt = 45,
    tl.cex = 0.9,
    col = colorRampPalette(
      c("blue", "white", "red")
    )(200),
    diag = TRUE,
    title = "Correlation Matrix of Water Quality Features"
  )
}

save_and_show_base(
  draw_correlation,
  "03_correlation_matrix.png",
  width = 12,
  height = 10
)


# ==========================================
# VISUALIZATION 4: FEATURE DISTRIBUTIONS
# ==========================================

draw_histograms <- function() {
  
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))
  
  par(
    mfrow = c(1, 3),
    mar = c(5, 4, 4, 2),
    las = 1,
    family = "sans"
  )
  
  hist(
    na.omit(data$ph),
    main = "pH Distribution",
    xlab = "pH",
    ylab = "Frequency",
    col = "skyblue",
    breaks = 30
  )
  
  hist(
    na.omit(data$Sulfate),
    main = "Sulfate Distribution",
    xlab = "Sulfate",
    ylab = "Frequency",
    col = "lightgreen",
    breaks = 30
  )
  
  hist(
    na.omit(data$Trihalomethanes),
    main = "Trihalomethanes Distribution",
    xlab = "Trihalomethanes",
    ylab = "Frequency",
    col = "orange",
    breaks = 30
  )
}

save_and_show_base(
  draw_histograms,
  "04_feature_distributions.png",
  width = 15,
  height = 6
)


# ==========================================
# VISUALIZATION 5: OUTLIER BOXPLOTS
# ==========================================

draw_boxplots <- function() {
  
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))
  
  par(
    mfrow = c(1, 3),
    mar = c(5, 4, 4, 2),
    las = 1,
    family = "sans"
  )
  
  boxplot(
    data$ph,
    main = "pH Outliers",
    ylab = "pH",
    col = "skyblue"
  )
  
  boxplot(
    data$Sulfate,
    main = "Sulfate Outliers",
    ylab = "Sulfate",
    col = "lightgreen"
  )
  
  boxplot(
    data$Trihalomethanes,
    main = "Trihalomethanes Outliers",
    ylab = "Trihalomethanes",
    col = "orange"
  )
}

save_and_show_base(
  draw_boxplots,
  "05_outlier_boxplots.png",
  width = 15,
  height = 6
)


# ==========================================
# 6. COUNT POTENTIAL OUTLIERS USING IQR
# ==========================================

count_outliers <- function(x) {
  
  x <- na.omit(x)
  
  Q1 <- quantile(x, 0.25)
  Q3 <- quantile(x, 0.75)
  
  IQR_value <- IQR(x)
  
  lower <- Q1 - 1.5 * IQR_value
  upper <- Q3 + 1.5 * IQR_value
  
  sum(x < lower | x > upper)
}

cat("\npH Outliers:",
    count_outliers(data$ph), "\n")

cat("Sulfate Outliers:",
    count_outliers(data$Sulfate), "\n")

cat("Trihalomethanes Outliers:",
    count_outliers(data$Trihalomethanes), "\n")


# ==========================================
# END OF PHASE 1
# ==========================================


# ==========================================
# PHASE 2: DATA SPLITTING
# ==========================================

set.seed(123)

train_index <- createDataPartition(
  data$Potability,
  p = 0.80,
  list = FALSE
)

train_data <- data[train_index, ]
test_data <- data[-train_index, ]

cat("\nTraining dataset dimensions:\n")
print(dim(train_data))

cat("\nTesting dataset dimensions:\n")
print(dim(test_data))

cat("\nTraining class distribution:\n")
print(prop.table(table(train_data$Potability)) * 100)

cat("\nTesting class distribution:\n")
print(prop.table(table(test_data$Potability)) * 100)


# ==========================================
# END OF PHASE 2
# ==========================================


# ==========================================
# PHASE 3: DATA PREPROCESSING
# ==========================================

feature_names <- setdiff(
  names(train_data),
  "Potability"
)

cat("\nMissing values before treatment:\n")
print(colSums(is.na(train_data)))

imputation_values <- sapply(
  train_data[, feature_names],
  median,
  na.rm = TRUE
)

for (column in feature_names) {
  
  train_data[[column]][
    is.na(train_data[[column]])
  ] <- imputation_values[column]
  
  test_data[[column]][
    is.na(test_data[[column]])
  ] <- imputation_values[column]
}

cat("\nTraining missing values after treatment:\n")
print(colSums(is.na(train_data)))

cat("\nTesting missing values after treatment:\n")
print(colSums(is.na(test_data)))

cat("\nTraining dimensions:\n")
print(dim(train_data))

cat("\nTesting dimensions:\n")
print(dim(test_data))


# ==========================================
# END OF PHASE 3
# ==========================================


# ==========================================
# PHASE 4: FEATURE SCALING
# ==========================================

scaling_model <- preProcess(
  train_data[, feature_names],
  method = c("center", "scale")
)

train_scaled <- predict(
  scaling_model,
  train_data[, feature_names]
)

test_scaled <- predict(
  scaling_model,
  test_data[, feature_names]
)

train_scaled$Potability <- train_data$Potability
test_scaled$Potability <- test_data$Potability

cat("\nTraining data after scaling:\n")
print(summary(train_scaled))

cat("\nTesting data after scaling:\n")
print(summary(test_scaled))


# ==========================================
# END OF PHASE 4
# ==========================================


# ==========================================
# PHASE 5: KNN CLASSIFICATION
# ==========================================

train_x <- train_data[, feature_names]
test_x <- test_data[, feature_names]

train_y <- factor(
  ifelse(
    train_data$Potability == 1,
    "Potable",
    "NotPotable"
  ),
  levels = c("Potable", "NotPotable")
)

test_y <- factor(
  ifelse(
    test_data$Potability == 1,
    "Potable",
    "NotPotable"
  ),
  levels = c("Potable", "NotPotable")
)

set.seed(123)

cv_index <- createFolds(
  train_y,
  k = 5,
  returnTrain = TRUE
)

model_control <- trainControl(
  method = "cv",
  number = 5,
  index = cv_index,
  classProbs = TRUE,
  summaryFunction = twoClassSummary,
  sampling = "up",
  savePredictions = "final"
)

set.seed(123)

knn_model <- train(
  x = train_x,
  y = train_y,
  method = "knn",
  preProcess = c("center", "scale"),
  tuneGrid = data.frame(k = seq(3, 21, 2)),
  trControl = model_control,
  metric = "ROC"
)

cat("\nKNN Model Results:\n")
print(knn_model)

cat("\nBest K:\n")
print(knn_model$bestTune$k)


# ==========================================
# PHASE 6: LOGISTIC REGRESSION
# ==========================================

set.seed(123)

logistic_model <- train(
  x = train_x,
  y = train_y,
  method = "glm",
  family = binomial(),
  trControl = model_control,
  metric = "ROC"
)

cat("\nLogistic Regression Results:\n")
print(logistic_model)


# ==========================================
# PHASE 7: THRESHOLD SELECTION AND EVALUATION
# ==========================================

select_threshold <- function(probabilities, actual) {
  
  actual <- factor(
    as.character(actual),
    levels = c("Potable", "NotPotable")
  )
  
  thresholds <- seq(0.05, 0.95, by = 0.01)
  
  balanced_scores <- sapply(
    thresholds,
    function(threshold) {
      
      predicted <- factor(
        ifelse(
          probabilities >= threshold,
          "Potable",
          "NotPotable"
        ),
        levels = c("Potable", "NotPotable")
      )
      
      cm <- confusionMatrix(
        data = predicted,
        reference = actual,
        positive = "Potable"
      )
      
      sensitivity <- as.numeric(
        cm$byClass["Sensitivity"]
      )
      
      specificity <- as.numeric(
        cm$byClass["Specificity"]
      )
      
      (sensitivity + specificity) / 2
    }
  )
  
  balanced_scores[!is.finite(balanced_scores)] <- -Inf
  
  if (all(!is.finite(balanced_scores))) {
    return(0.50)
  }
  
  thresholds[which.max(balanced_scores)]
}


# KNN threshold

knn_oof_prob <- knn_model$pred[["Potable"]]
knn_oof_actual <- knn_model$pred$obs

knn_threshold <- select_threshold(
  knn_oof_prob,
  knn_oof_actual
)


# Logistic Regression threshold

logistic_oof_prob <- logistic_model$pred[["Potable"]]
logistic_oof_actual <- logistic_model$pred$obs

logistic_threshold <- select_threshold(
  logistic_oof_prob,
  logistic_oof_actual
)

cat("\nKNN selected threshold:",
    knn_threshold, "\n")

cat("Logistic Regression selected threshold:",
    logistic_threshold, "\n")


# Test-set probabilities

knn_probabilities <- predict(
  knn_model,
  newdata = test_x,
  type = "prob"
)[["Potable"]]

logistic_probabilities <- predict(
  logistic_model,
  newdata = test_x,
  type = "prob"
)[["Potable"]]


# Convert probabilities into classes

knn_predictions <- factor(
  ifelse(
    knn_probabilities >= knn_threshold,
    "Potable",
    "NotPotable"
  ),
  levels = c("Potable", "NotPotable")
)

logistic_predictions <- factor(
  ifelse(
    logistic_probabilities >= logistic_threshold,
    "Potable",
    "NotPotable"
  ),
  levels = c("Potable", "NotPotable")
)


# Confusion matrices

knn_cm <- confusionMatrix(
  data = knn_predictions,
  reference = test_y,
  positive = "Potable"
)

logistic_cm <- confusionMatrix(
  data = logistic_predictions,
  reference = test_y,
  positive = "Potable"
)

cat("\nKNN Confusion Matrix:\n")
print(knn_cm)

cat("\nLogistic Regression Confusion Matrix:\n")
print(logistic_cm)


# ROC and AUC

knn_roc <- roc(
  response = test_y,
  predictor = knn_probabilities,
  levels = c("NotPotable", "Potable"),
  direction = "<"
)

logistic_roc <- roc(
  response = test_y,
  predictor = logistic_probabilities,
  levels = c("NotPotable", "Potable"),
  direction = "<"
)

cat("\nKNN AUC:",
    as.numeric(auc(knn_roc)), "\n")

cat("Logistic Regression AUC:",
    as.numeric(auc(logistic_roc)), "\n")


# Model comparison table

results <- data.frame(
  Model = c("KNN", "Logistic Regression"),
  
  Threshold = c(
    knn_threshold,
    logistic_threshold
  ),
  
  Accuracy = c(
    as.numeric(knn_cm$overall["Accuracy"]),
    as.numeric(logistic_cm$overall["Accuracy"])
  ),
  
  Precision = c(
    as.numeric(knn_cm$byClass["Precision"]),
    as.numeric(logistic_cm$byClass["Precision"])
  ),
  
  Recall = c(
    as.numeric(knn_cm$byClass["Recall"]),
    as.numeric(logistic_cm$byClass["Recall"])
  ),
  
  F1_Score = c(
    as.numeric(knn_cm$byClass["F1"]),
    as.numeric(logistic_cm$byClass["F1"])
  ),
  
  AUC = c(
    as.numeric(auc(knn_roc)),
    as.numeric(auc(logistic_roc))
  )
)

cat("\nFinal Test-Set Comparison:\n")
print(results)


# ==========================================
# VISUALIZATION 6: ROC CURVE COMPARISON
# ==========================================

draw_roc_plot <- function() {
  
  par(
    mar = c(5, 5, 4, 2),
    las = 1,
    family = "sans"
  )
  
  plot(
    knn_roc,
    col = "blue",
    lwd = 3,
    main = "ROC Curve Comparison",
    legacy.axes = TRUE,
    print.auc = FALSE
  )
  
  plot(
    logistic_roc,
    col = "red",
    lwd = 3,
    add = TRUE
  )
  
  abline(
    a = 0,
    b = 1,
    lty = 2,
    col = "gray"
  )
  
  legend(
    "bottomright",
    legend = c(
      paste0(
        "KNN (AUC = ",
        round(as.numeric(auc(knn_roc)), 3),
        ")"
      ),
      paste0(
        "Logistic Regression (AUC = ",
        round(as.numeric(auc(logistic_roc)), 3),
        ")"
      )
    ),
    col = c("blue", "red"),
    lwd = 3,
    cex = 0.85
  )
}

save_and_show_base(
  draw_roc_plot,
  "06_roc_curve_comparison.png",
  width = 10,
  height = 8
)


# ==========================================
# PHASE 8: IMPACT OF PREPROCESSING
# ==========================================

unscaled_control <- trainControl(
  method = "cv",
  number = 5,
  index = cv_index,
  classProbs = TRUE,
  summaryFunction = twoClassSummary,
  sampling = "up",
  savePredictions = "final"
)

set.seed(123)

knn_unscaled <- train(
  x = train_x,
  y = train_y,
  method = "knn",
  tuneGrid = data.frame(k = seq(3, 21, 2)),
  trControl = unscaled_control,
  metric = "ROC"
)

cat("\nKNN Without Scaling:\n")
print(knn_unscaled)

cat("\nBest K Without Scaling:\n")
print(knn_unscaled$bestTune$k)


# Unscaled threshold

unscaled_threshold <- select_threshold(
  knn_unscaled$pred[["Potable"]],
  knn_unscaled$pred$obs
)

cat("\nUnscaled KNN Threshold:",
    unscaled_threshold, "\n")


# Test-set probabilities

unscaled_probabilities <- predict(
  knn_unscaled,
  newdata = test_x,
  type = "prob"
)[["Potable"]]


# Unscaled predictions

unscaled_predictions <- factor(
  ifelse(
    unscaled_probabilities >= unscaled_threshold,
    "Potable",
    "NotPotable"
  ),
  levels = c("Potable", "NotPotable")
)


# Evaluate models

scaled_cm <- knn_cm

unscaled_cm <- confusionMatrix(
  data = unscaled_predictions,
  reference = test_y,
  positive = "Potable"
)

cat("\nUnscaled KNN Confusion Matrix:\n")
print(unscaled_cm)


# Preprocessing comparison

preprocessing_comparison <- data.frame(
  
  Model = c(
    "KNN with Scaling",
    "KNN without Scaling"
  ),
  
  Threshold = c(
    knn_threshold,
    unscaled_threshold
  ),
  
  Accuracy = c(
    as.numeric(scaled_cm$overall["Accuracy"]),
    as.numeric(unscaled_cm$overall["Accuracy"])
  ),
  
  Precision = c(
    as.numeric(scaled_cm$byClass["Precision"]),
    as.numeric(unscaled_cm$byClass["Precision"])
  ),
  
  Recall = c(
    as.numeric(scaled_cm$byClass["Recall"]),
    as.numeric(unscaled_cm$byClass["Recall"])
  ),
  
  F1_Score = c(
    as.numeric(scaled_cm$byClass["F1"]),
    as.numeric(unscaled_cm$byClass["F1"])
  )
)

cat("\nImpact of Feature Scaling:\n")
print(preprocessing_comparison)


# ==========================================
# END OF PROJECT
# ==========================================

cat("\nAll project figures have been saved in:\n")
cat(normalizePath("project_images"), "\n")
