library(irr)
library(caret)
library(tibble)
library(ggplot2)

# Set seed for reproducibility
set.seed(12345)

# Create scenario result table
if (FALSE) {
  scenario_results <- tibble(
    target_precision      = NA,
    target_recall         = NA,
    total_cohort_size     = NA,
    prevalence            = NA,
    iterations            = NA,
    rater2_relative       = NA,
    rater1_positive_noise = NA,
    rater1_negative_noise = NA,
    rater2_positive_noise = NA,
    rater2_negative_noise = NA,
    precision_mean = NA,
    precision_sd	 = NA,
    precision_p02 = NA,
    precision_p25 = NA,
    precision_p50 = NA,
    precision_p75 = NA,
    precision_p98 = NA,
    recall_mean = NA,
    recall_sd = NA,
    recall_p02 = NA,
    recall_p25 = NA,
    recall_p50 = NA,
    recall_p75 = NA,
    recall_p98 = NA,
    kappa_mean = NA,
    kappa_sd = NA,
    kappa_p02 = NA,
    kappa_p25 = NA,
    kappa_p50 = NA,
    kappa_p75 = NA,
    kappa_p98 = NA
  )
}

# Variations: 
for (precision_val in c(0.5, 0.75, 0.9)){
for (recall_val in c(0.5, 0.75, 0.9)){
for (prev_val in c(0.05, 0.20)) {
for (noise_val in c(0, 0.05, 0.10, 0.15, 0.20, 0.25)) {  

# 1. Define desired metrics for simulation iteration
target_precision <- precision_val  # TP / (TP + FP)
target_recall    <- recall_val  # TP / (TP + FN)
total_cohort_size <- 500 # N
prevalence <- prev_val
iterations = 1000
rater2_relative = 1
rater1_positive_noise = noise_val
rater1_negative_noise = 0.01
rater2_positive_noise = noise_val
rater2_negative_noise = 0.01

scenario_table <- tibble(
  target_precision      = target_precision,
  target_recall         = target_recall,
  total_cohort_size     = total_cohort_size,
  prevalence            = prevalence,
  iterations            = iterations,
  rater2_relative       = rater2_relative,
  rater1_positive_noise = rater1_positive_noise,
  rater1_negative_noise = rater1_negative_noise,
  rater2_positive_noise = rater2_positive_noise,
  rater2_negative_noise = rater2_negative_noise
)

#### Reporting

# Create iteration values vectors
# Cohen's kappa between raters
kappa_values = rep(NA, iterations)
# Observed precision and recall
precision_values = rep(NA, iterations)
recall_values = rep(NA, iterations)

for (i in 1:iterations){
  # 2. Derive confusion matrix elements
  # Calculate the true number of actual positive cases (TP + FN)
  actual_positives <- total_cohort_size *  prevalence
  true_positives   <- round(actual_positives * target_recall)
  false_negatives  <- actual_positives - true_positives
  
  # Using the formula: TP / (TP + FP) -> FP = TP * (1 - precision) / precision
  false_positives  <- round(true_positives * (1 - target_precision) / target_precision)
  
  # The left over cases in the cohort are true negatives
  true_negatives   <- total_cohort_size - (true_positives + false_positives + false_negatives)
  
  # 3. Simulate vectors for true labels and predictions
  # Actual states: 1 for condition present, 0 for condition absent
  true_labels <- c(rep(1, actual_positives), rep(0, total_cohort_size - actual_positives))
  
  # Model predictions: 1 for positive, 0 for negative
  # Structure this exactly to match counts above
  predicted_labels <- c(
    rep(1, true_positives),    # True Positives
    rep(0, false_negatives),   # False Negatives
    rep(1, false_positives),   # False Positives
    rep(0, true_negatives)     # True Negatives
  )
  
  # 4. Assemble the cohort
  cohort_data <- data.frame(
    id = 1:total_cohort_size,
    ground_truth = true_labels,
    model_prediction  = predicted_labels
  )
  
  # 5. Verify the simulated metrics
  
  conf_matrix <- confusionMatrix(
    as.factor(cohort_data$model_prediction), 
    as.factor(cohort_data$ground_truth), 
    positive = "1"
  )
  
  # Introduce rater noise
  
  cohort_data$rater1_noise = ifelse(cohort_data$ground_truth == 0, rater1_negative_noise, rater1_positive_noise)
  cohort_data$rater2_noise = ifelse(cohort_data$ground_truth == 0, rater2_negative_noise, rater2_positive_noise)
  cohort_data$rater1_flips <- as.logical(rbinom(length(cohort_data$ground_truth), size = 1, prob = cohort_data$rater1_noise))
  cohort_data$rater2_flips <- as.logical(rbinom(length(cohort_data$ground_truth), size = 1, prob = cohort_data$rater2_noise))
  cohort_data$rater1_labels <- cohort_data$ground_truth
  cohort_data$rater1_labels[cohort_data$rater1_flips] <- 1-cohort_data$rater1_labels[cohort_data$rater1_flips]
  cohort_data$rater2_labels <- cohort_data$ground_truth
  cohort_data$rater2_labels[cohort_data$rater2_flips] <- 1-cohort_data$rater2_labels[cohort_data$rater2_flips]
  
  kappa_rater_1_2 <- kappa2(cbind(cohort_data$rater1_labels, cohort_data$rater2_labels))
  kappa_values[i] = kappa_rater_1_2$value
  
  # Randomly choose rater 1 or 2 for each row.  
  
  cohort_data$rater_random = runif(nrow(cohort_data))
  cohort_data$random_rater_label = ifelse(cohort_data$rater_random >= 0.5, cohort_data$rater1_labels, cohort_data$rater2_labels)
  
  # Observed recall and precision
  
  observed_conf_matrix <- confusionMatrix(
    as.factor(cohort_data$model_prediction), 
    as.factor(cohort_data$random_rater_label), 
    positive = "1"
  )
  
  # Output precision and recall from confusion matrix
  precision_values[i] = observed_conf_matrix$byClass[c("Precision")]
  recall_values[i] = observed_conf_matrix$byClass[c("Recall")]
}

precision_quantiles = quantile(precision_values, probs = c(0.2, 0.25, 0.5, 0.75, 0.98))
precision_table <- tibble(
  precision_mean = mean(precision_values),
  precision_sd = sd(precision_values),
  precision_p02 = precision_quantiles[1],
  precision_p25 = precision_quantiles[2],
  precision_p50 = precision_quantiles[3],
  precision_p75 = precision_quantiles[4],
  precision_p98 = precision_quantiles[5]
)
recall_quantiles = quantile(recall_values, probs = c(0.2, 0.25, 0.5, 0.75, 0.98))
recall_table <- tibble(
  recall_mean = mean(recall_values),
  recall_sd = sd(recall_values),
  recall_p02 = recall_quantiles[1],
  recall_p25 = recall_quantiles[2],
  recall_p50 = recall_quantiles[3],
  recall_p75 = recall_quantiles[4],
  recall_p98 = recall_quantiles[5]
)

kappa_quantiles = quantile(kappa_values, probs = c(0.2, 0.25, 0.5, 0.75, 0.98))
kappa_table <- tibble(
  kappa_mean = mean(kappa_values),
  kappa_sd = sd(kappa_values),
  kappa_p02 = kappa_quantiles[1],
  kappa_p25 = kappa_quantiles[2],
  kappa_p50 = kappa_quantiles[3],
  kappa_p75 = kappa_quantiles[4],
  kappa_p98 = kappa_quantiles[5]
)

scenario_result <- cbind(scenario_table, precision_table, recall_table, kappa_table)
scenario_results <- rbind(scenario_results, scenario_result)
}}}}
write.csv(scenario_results, "scenario_results3.csv")
View(scenario_results)