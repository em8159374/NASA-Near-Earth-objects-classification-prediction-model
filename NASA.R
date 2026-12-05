# This section determines if any of the packages are currently uninstalled on users device and automatically installs the pakcages that are necessary but missing
required_packages <- c(
  "hnp", "caret", "rsample", "dplyr",
  "e1071", "ROCR", "tidyverse", "car")
# Identify packages that are not currently installed.
missing_packages <- required_packages[
  !required_packages %in% installed.packages()[, "Package"]]
# Install only the missing packages.
if (length(missing_packages) > 0) {install.packages(missing_packages)}

# Packages that need to be installed for this code (only need to be installed once)
# install.packages("hnp")
# install.packages("caret")
# install.packages("rsample")
# install.packages("dplyr")
# install.packages("e1071")
# install.packages("ROCR")
# install.packages("tidyverse")
# install.packages("car")

# Load libraries from packages - this must be run to load the library into the R document
library(tidyverse)
library(dplyr)
library(car)
library(rsample)
install.packages("yardstick")
library("yardstick")
library(caret)

##
library(e1071)
library(ROCR)
library(hnp)
###############################################################################

###################
## LOAD CSV FILE ##
###################
# STEP 1: Set working directory of where the data file is located by going to 'Session' -> 'Set Working Directory' -> 'Choose Directory' -> choose the folder of where the data file is located.
# This enables R to know where to retrieve the data file from and make the working process easier and shareable.

# STEP 2: To load the data into R for a csv file:
NASA_NearEarthObjects <- read_csv("NASA Near-Earth Objects.csv")

##################################
## COMPLETE DATA QUALITY CHECKS ##
##################################
dim(NASA_NearEarthObjects)
str(NASA_NearEarthObjects)
NASA_NearEarthObjects$designation[!grepl("^-?[0-9.]+$", NASA_NearEarthObjects$designation)]
# Investigate what's causing the desgination column to be character not numeric
sum(duplicated(NASA_NearEarthObjects))
sum(is.na(NASA_NearEarthObjects))
colSums(is.na(NASA_NearEarthObjects))

NASA_Clean <- NASA_NearEarthObjects
NASA_Clean$name_limited <- NULL
NASA_Clean$...1 <- NULL
NASA_Clean$neo_reference_id <- NULL
NASA_Clean$name <- NULL
NASA_Clean$id <- NULL
NASA_Clean$orbit_class_description <- NULL
NASA_Clean$orbit_id <- NULL
NASA_Clean$is_sentry_object <- NULL

length(unique(NASA_Clean$designation))
NASA_Clean$designation <- NULL

length(unique(NASA_Clean$orbit_id))

colSums(is.na(NASA_Clean))
summary(NASA_Clean)

invalid_dates <- NASA_Clean %>%
  filter(first_observation_date > last_observation_date)
nrow(invalid_dates)

table(NASA_Clean$orbit_class_type)

NASA_Clean <- na.omit(NASA_Clean)
# Important to note this step was done as when it comes to predictions the columns must be of same length and there are only 16 missing values across the whole dataset (0.067%)

#####################################
## EXPLORATORY DATA ANALYSIS (EDA) ##
#####################################

ggplot(NASA_Clean, aes(x = absolute_magnitude_h)) +
  geom_histogram(binwidth = 10, fill = "slateblue", colour = "midnightblue", alpha = 0.8, na.rm = TRUE) +
  labs(title = "Distribution of absolute magnitude",
       x = "|Magnitude|", y = "Height")

ggplot(NASA_Clean, aes(x = kilometers_estimated_diameter_min, fill = is_potentially_hazardous_asteroid)) +
  geom_histogram(binwidth = 3, color = "midnightblue", alpha = 0.8) +
  facet_wrap(~ is_potentially_hazardous_asteroid, ncol = 2) + 
  scale_fill_manual(values = c(
    "FALSE" = "slateblue",
    "TRUE" = "dodgerblue3"
  )) +
  labs(
    title = "Distribution of min diameter by whether it is a potentially hazardous asteroid",
    x = "Estimated minimum diameter (km)",
    y = "Count of Asteroids"
  )

ggplot(NASA_Clean, aes(x = kilometers_estimated_diameter_max, fill = is_potentially_hazardous_asteroid)) +
  geom_histogram(binwidth = 3, color = "midnightblue", alpha = 0.8) +
  facet_wrap(~ is_potentially_hazardous_asteroid, ncol = 2) + 
  scale_fill_manual(values = c(
    "FALSE" = "slateblue",
    "TRUE" = "dodgerblue3"
  )) +
  labs(
    title = "Distribution of max diameter by whether it is a potentially hazardous asteroid",
    x = "Estimated maximum diameter (km)",
    y = "Count of Asteroids"
  )

ggplot(NASA_Clean, aes(x = orbit_class_type, fill = is_potentially_hazardous_asteroid)) +
  geom_bar(position = "fill", colour = "midnightblue", alpha = 0.8) +
  scale_fill_manual(values = c(
    "FALSE" = "slateblue",
    "TRUE" = "dodgerblue3"
  )) +
  labs(
    title = "Proportion of potentially hazardous asteroids by orbit class",
    x = "Orbit class",
    y = "Proportion"
  )

NASA_Clean %>%
  filter(is_potentially_hazardous_asteroid == "TRUE") %>%
  mutate(
    year = factor(year(first_observation_date)),
    month = month(first_observation_date, label = TRUE)) %>%
  count(year, month) %>%
  ggplot(aes(x = month, y = n, color = year, group = year)) +
  geom_line(linewidth = 1, alpha = 0.7) +
  geom_point(size = 2) +
  labs(
    title = "Potentially Hazardous Asteroids by Month (across all years)",
    x = "Month of First Observation",
    y = "Count",
    color = "Year"
  )

NASA_Clean %>%
  filter(is_potentially_hazardous_asteroid == "TRUE",
         between(year(first_observation_date), 
                 year(max(first_observation_date, na.rm = TRUE))-10, 
                 year(max(first_observation_date, na.rm = TRUE)))) %>%
  mutate(
    year = factor(year(first_observation_date)),
    month = month(first_observation_date, label = TRUE)) %>%
  count(year, month) %>%
  ggplot(aes(x = month, y = n, color = year, group = year)) +
  geom_line(linewidth = 1, alpha = 0.7) +
  geom_point(size = 2) +
  labs(
    title = "Potentially Hazardous Asteroids by Month (between 2010-2020)",
    x = "Month of First Observation (2010-2020)",
    y = "Count",
    color = "Year"
  )

NASA_Clean %>%
  filter(!is.na(first_observation_date)) %>%
  mutate(ym = floor_date(first_observation_date, "month")) %>%
  group_by(ym) %>%
  summarise(n = sum(is_potentially_hazardous_asteroid == "TRUE", na.rm = TRUE), .groups = "drop") %>%
  complete(ym = seq(min(ym), max(ym), by = "month"), fill = list(n = 0)) %>%
  group_by(month = month(ym, label = TRUE)) %>%
  summarise(avg_true = mean(n)) %>%
  ggplot(aes(x = month, y = avg_true)) +
  geom_col(fill = "slateblue", colour = "midnightblue") +
  labs(
    title = "Average Number of Potentially Hazardous Asteroids by Calendar Month",
    x = "Month of First Observation",
    y = "Average Count"
  )

NASA_Clean %>%
  filter(!is.na(first_observation_date)) %>%
  mutate(selectedyear = floor_date(first_observation_date, "year")) %>%
  group_by(selectedyear) %>%
  summarise(n = sum(is_potentially_hazardous_asteroid == "TRUE", na.rm = TRUE), .groups = "drop") %>%
  complete(selectedyear = seq(min(selectedyear), max(selectedyear), by = "year"), fill = list(n = 0)) %>%
  group_by(year = year(selectedyear)) %>%
  summarise(avg_true = mean(n)) %>%
  ggplot(aes(x = year, y = avg_true)) +
  geom_col(fill = "slateblue", colour = "midnightblue") +
  labs(
    title = "Number of Potentially Hazardous Asteroids by Year",
    x = "Year of First Observation",
    y = "Count of potentially Hazardous Asteroids"
  )

NASA_Clean %>%
  filter(!is.na(first_observation_date)) %>%
  mutate(selectedyear = floor_date(first_observation_date, "year")) %>%
  group_by(selectedyear) %>%
  summarise(total_asteroids = n(), .groups = "drop") %>%
  complete(
    selectedyear = seq(min(selectedyear), max(selectedyear), by = "year"),
    fill = list(total_asteroids = 0)
  ) %>%
  mutate(year = year(selectedyear)) %>%
  ggplot(aes(x = year, y = total_asteroids)) +
  geom_col(fill = "dodgerblue3", colour = "midnightblue") +
  labs(
    title = "Total Number of Asteroids by Year",
    x = "Year of First Observation",
    y = "Total Number of Asteroids"
  )

ggplot(NASA_Clean, aes(x = factor(is_potentially_hazardous_asteroid), y = perihelion_distance, fill = is_potentially_hazardous_asteroid, alpha = 0.8)) +
  geom_boxplot(    
    outlier.size = 0.8,
    outlier.alpha = 0.25) +
  scale_fill_manual(values = c(
    "FALSE" = "slateblue",
    "TRUE" = "dodgerblue3"
  )) +
  labs(
    title = "Perihelion Distance by Whether the Asteroid is Hazardous or Not",
    x = "Potentially Hazardous?",
    y = "Perihelion Distance"
  ) +
  guides(fill = "none", alpha = "none")

ggplot(NASA_Clean, aes(x = factor(is_potentially_hazardous_asteroid), y = aphelion_distance, fill = is_potentially_hazardous_asteroid, alpha = 0.8)) +
  geom_boxplot(    
    outlier.size = 0.8,
    outlier.alpha = 0.25) +
  scale_y_log10() +
  scale_fill_manual(values = c(
    "FALSE" = "slateblue",
    "TRUE" = "dodgerblue3"
  )) +
  labs(
    title = "Aphelion Distance by Whether the Asteroid is Hazardous or Not",
    x = "Potentially Hazardous?",
    y = "Aphelion Distance"
  ) +
  guides(fill = "none", alpha = "none")

ggplot(NASA_Clean, aes(x = factor(is_potentially_hazardous_asteroid), y = aphelion_distance, fill = is_potentially_hazardous_asteroid, alpha = 0.8)) +
  geom_boxplot(    
    outlier.size = 0.8,
    outlier.alpha = 0.25) +
  coord_cartesian(ylim = c(0, 8)) +
  scale_fill_manual(values = c(
    "FALSE" = "slateblue",
    "TRUE" = "dodgerblue3"
  )) +
  labs(
    title = "Aphelion Distance by Whether the Asteroid is Hazardous or Not (y limit of 8)",
    x = "Potentially Hazardous?",
    y = "Aphelion Distance"
  ) +
  guides(fill = "none", alpha = "none")

######################
## DATA PREPARATION ##
######################

NASA_Clean$orbit_class_type <- as.factor(NASA_Clean$orbit_class_type)

NASA_Clean$is_potentially_hazardous_asteroid <- factor(
  NASA_Clean$is_potentially_hazardous_asteroid,
  levels = c(FALSE, TRUE),
  labels = c("False", "True")
)

NASA_UdatedDataForModel <- NASA_Clean %>%
  mutate(
    first_observation_year = year(as.Date(first_observation_date)),
    observation_period_days = as.numeric(as.Date(last_observation_date) -as.Date(first_observation_date)),
    month_of_year = month(as.Date(first_observation_date))
  )
NASA_UdatedDataForModel$first_observation_date <- NULL
NASA_UdatedDataForModel$last_observation_date <- NULL

vif_test_model <- glm(
  is_potentially_hazardous_asteroid ~
    absolute_magnitude_h +
    kilometers_estimated_diameter_min + 
    kilometers_estimated_diameter_max + 
    orbit_class_type +
    perihelion_distance +
    aphelion_distance +
    first_observation_year +
    observation_period_days +
    month_of_year,
  data = NASA_UdatedDataForModel,
  family = binomial
)
car::vif(vif_test_model)

NASA_UdatedDataForModel$kilometers_estimated_diameter_max <- NULL
vif_test_model2 <- glm(
  is_potentially_hazardous_asteroid ~
    absolute_magnitude_h +
    kilometers_estimated_diameter_min + 
    orbit_class_type +
    perihelion_distance +
    aphelion_distance +
    first_observation_year +
    observation_period_days +
    month_of_year,
  data = NASA_UdatedDataForModel,
  family = binomial
)
car::vif(vif_test_model2)

str(NASA_UdatedDataForModel)
colMeans(is.na(NASA_Clean))*100
table(NASA_Clean$is_potentially_hazardous_asteroid)
dim(NASA_Clean)

set.seed(12)
data_split <- initial_split(
  data = NASA_UdatedDataForModel ,
  prop = 0.75,
  strata = is_potentially_hazardous_asteroid
)
train_data <- training(data_split)
test_data <- testing(data_split)
dim(train_data)
dim(test_data)
prop.table(table(train_data$is_potentially_hazardous_asteroid)) *100
prop.table(table(test_data$is_potentially_hazardous_asteroid)) *100

################################
## LOGISITIC REGRESSION MODEL ##
################################

logistic_model_1 <-glm(is_potentially_hazardous_asteroid ~ .,
                       data = train_data,
                       family = binomial)
summary(logistic_model_1)

logistic_model_2 <- glm(is_potentially_hazardous_asteroid ~ absolute_magnitude_h + kilometers_estimated_diameter_min + orbit_class_type + perihelion_distance + aphelion_distance + first_observation_year + observation_period_days,
                        data = train_data,
                        family = binomial)
summary(logistic_model_2)

logistic_model_3 <- glm(is_potentially_hazardous_asteroid ~ absolute_magnitude_h + kilometers_estimated_diameter_min + orbit_class_type + perihelion_distance + first_observation_year + observation_period_days,
                        data = train_data,
                        family = binomial)
summary(logistic_model_3)

stepwise_model <- step(
  logistic_model_1,
  direction = "both",
  trace = 1
)
summary(stepwise_model)

logistic_prob_train <- predict(
    stepwise_model,
    newdata = train_data,
    type = "response"
)

logistic_pred_train <- factor(
    ifelse(logistic_prob_train >= 0.5, "True", "False"),
    levels = c("False", "True")
)

logistic_cm_train <- confusionMatrix(
  logistic_pred_train,
  train_data$is_potentially_hazardous_asteroid,
  positive = "True"
)
logistic_cm_train

logistic_pred_improved_train <- factor(
  ifelse(logistic_prob_train >= 0.4, "True", "False"),
  levels = c("False", "True")
)
logistic_cm_improved_train <- confusionMatrix(
  logistic_pred_improved_train,
  train_data$is_potentially_hazardous_asteroid,
  positive = "True"
)
logistic_cm_improved_train

thresholds <- seq(0.05, 0.95, by = 0.01)
threshold_results <- data.frame(
  threshold = thresholds,
  precision = NA,
  recall = NA,
  f1 = NA
)
for (i in seq_along(thresholds)) {
  predicted_class <- ifelse(
    logistic_prob_train >= thresholds[i],
    "True",
    "False"
  )
  predicted_class <- factor(
    predicted_class,
    levels = c("False", "True")
  )
  cm <- confusionMatrix(
    predicted_class,
    train_data$is_potentially_hazardous_asteroid,
    positive = "True"
  )
  threshold_results$precision[i] <- cm$byClass["Pos Pred Value"]
  threshold_results$recall[i] <- cm$byClass["Sensitivity"]
  threshold_results$f1[i] <- cm$byClass["F1"]
}
best_threshold <- threshold_results[
  which.max(threshold_results$f1),
]
best_threshold

logistic_pred_best_threshold_train <- factor(
  ifelse(logistic_prob_train >= best_threshold$threshold, "True", "False"),
  levels = c("False", "True")
)
logistic_cm_best_threshold_train <- confusionMatrix(
  logistic_pred_best_threshold_train,
  train_data$is_potentially_hazardous_asteroid,
  positive = "True"
)
logistic_cm_best_threshold_train

install.packages("MASS")
library(MASS)

LDA_model_1 <- MASS::lda(is_potentially_hazardous_asteroid ~ absolute_magnitude_h + is_sentry_object + kilometers_estimated_diameter_min + orbit_class_type + perihelion_distance + aphelion_distance + first_observation_year + observation_period_days + month_of_year,
              data = train_data)
# NOTE WE REMOVED THE KM MAX DUE TO COLLINEARITY
LDA_model_1
lda_predictions <- predict(
  LDA_model_1,
  newdata = test_data
)
head(lda_predictions$class)

head(lda_predictions$posterior)
sum(is.na(lda_predictions$class))

lda_results <- tibble(
  truth = test_data$is_potentially_hazardous_asteroid,
  estimate = lda_predictions$class,
  .pred_Yes = lda_predictions$posterior[, "Yes"]
)
conf_mat(
  lda_results,
  truth = truth,
  estimate = estimate
)

accuracy(
  lda_results,
  truth = truth,
  estimate = estimate
)

precision(
  lda_results,
  truth = truth,
  estimate = estimate,
  event_level = "second"
)

recall(
  lda_results,
  truth = truth,
  estimate = estimate,
  event_level = "second"
)

f_meas(
  lda_results,
  truth = truth,
  estimate = estimate,
  event_level = "second"
)

roc_auc(
  lda_results,
  truth = truth,
  .pred_Yes,
  event_level = "second"
)
install.packages("tidymodels")
library("tidymodels")
threshold_results <- tibble(
  threshold = seq(0.1, 0.9, by = 0.1)
) %>%
  rowwise() %>%
  mutate(
    estimate = list(
      factor(
        ifelse(lda_results$.pred_Yes >= threshold, "Yes", "No"),
        levels = c("No", "Yes")
      )
    ),
    recall = recall_vec(
      lda_results$truth,
      estimate[[1]],
      event_level = "second"
    ),
    precision = precision_vec(
      lda_results$truth,
      estimate[[1]],
      event_level = "second"
    ),
    f1 = f_meas_vec(
      lda_results$truth,
      estimate[[1]],
      event_level = "second"
    )
  ) %>%
  ungroup() %>%
  select(threshold, recall, precision, f1)

threshold_results

actual_class <- as.character(lda_results$truth)
probability <- lda_results$.pred_Yes

thresholds <- seq(0.1, 0.9, by = 0.1)

threshold_results <- data.frame(
  threshold = thresholds,
  recall = NA_real_,
  precision = NA_real_,
  f1 = NA_real_
)

for (i in seq_along(thresholds)) {
  
  predicted_class <- ifelse(
    probability >= thresholds[i],
    "Yes",
    "No"
  )
  
  TP <- sum(predicted_class == "Yes" & actual_class == "Yes", na.rm = TRUE)
  FP <- sum(predicted_class == "Yes" & actual_class == "No", na.rm = TRUE)
  FN <- sum(predicted_class == "No" & actual_class == "Yes", na.rm = TRUE)
  
  precision_value <- if ((TP + FP) == 0) {
    NA_real_
  } else {
    TP / (TP + FP)
  }
  
  recall_value <- if ((TP + FN) == 0) {
    NA_real_
  } else {
    TP / (TP + FN)
  }
  
  f1_value <- if (is.na(precision_value) || is.na(recall_value) ||
                  (precision_value + recall_value) == 0) {
    NA_real_
  } else {
    2 * precision_value * recall_value /
      (precision_value + recall_value)
  }
  
  threshold_results$precision[i] <- precision_value
  threshold_results$recall[i] <- recall_value
  threshold_results$f1[i] <- f1_value
}

threshold_results


install.packages("randomForest")
library("randomForest")
rf_train <- train_data %>%
  dplyr::select(
    is_potentially_hazardous_asteroid,
    is_sentry_object,
    kilometers_estimated_diameter_min,
    absolute_magnitude_h,
    orbit_class_type,
    perihelion_distance,
    aphelion_distance,
    first_observation_year,
    observation_period_days,
    month_of_year
  ) %>%
  tidyr::drop_na()

rf_test <- test_data %>%
  dplyr::select(
    is_potentially_hazardous_asteroid,
    is_sentry_object,
    kilometers_estimated_diameter_min,
    absolute_magnitude_h,
    orbit_class_type,
    perihelion_distance,
    aphelion_distance,
    first_observation_year,
    observation_period_days,
    month_of_year
  ) %>%
  tidyr::drop_na()
set.seed(123)

bag_model <- randomForest(
  is_potentially_hazardous_asteroid ~ .,
  data = rf_train,
  mtry = 9,
  ntree = 500,
  importance = TRUE
)
bag_model
RF_model_1 <- randomForest(
  is_potentially_hazardous_asteroid ~ .,
  data = rf_train,
  mtry = 3,
  ntree = 500,
  importance = TRUE
)
RF_model_1

rf_tuning <- tuneRF(
  x = rf_train %>%
    dplyr::select(-is_potentially_hazardous_asteroid),
  y = rf_train$is_potentially_hazardous_asteroid,
  mtryStart = 2,
  ntreeTry = 500,
  stepFactor = 1.5,
  improve = 0.01,
  trace = TRUE,
  plot = TRUE
)
rf_tuning
plot(RF_model_1)
importance(RF_model_1)
varImpPlot(RF_model_1)

rf_predictions <- predict(
  RF_model_1,
  newdata = rf_test,
  type = "prob"
)

rf_predicted_class <- factor(
  ifelse(rf_predictions[, "Yes"] >= 0.5, "Yes", "No"),
  levels = c("No", "Yes")
)
confusionMatrix(
  rf_predicted_class,
  rf_test$is_potentially_hazardous_asteroid,
  positive = "Yes"
)

SVM_model_1 <- svm(
  is_potentially_hazardous_asteroid ~ .,
  data = train_data,
  kernel = "radial",
  cost = 1,
  gamma = 1,
  scale = TRUE,
  probability = TRUE
)
summary(SVM_model_1)
set.seed(12345)
SVM_tuning_1 <- tune(
  svm,
  is_potentially_hazardous_asteroid ~ .,
  data = train_data,
  kernel = "radial",
  ranges = list(
    cost = c(0.1, 1, 10),
    gamma = c(0.5, 1, 2, 3)
  ),
  tunecontrol = tune.control(
    sampling = "cross",
    cross = 3
  )
)
SVM_tuning_1

SVM_tuning_2 <- tune(
  svm,
  is_potentially_hazardous_asteroid ~ .,
  data = train_data,
  kernel = "radial",
  ranges = list(
    cost = c(0.1, 1, 10),
    gamma = c(1, 2, 3)
  )
)
SVM_tuning_2
SVM_tuning_3 <- tune(
  svm,
  is_potentially_hazardous_asteroid ~ .,
  data = train_data,
  kernel = "radial",
  ranges = list(
    cost = c(0.1, 1, 10),
    gamma = c(0.5, 1)
  )
)
SVM_tuning_3

SVM_model_2 <- svm(
  is_potentially_hazardous_asteroid ~ .,
  data = train_data,
  kernel = "radial",
  cost = 1,
  gamma = 0.5,
  scale = TRUE,
  probability = TRUE
)
summary(SVM_model_2)

test_clean <- na.omit(test_data)
svm.pred <- predict(
  SVM_model_2,
  newdata = test_clean
)
svm_cm <- confusionMatrix(
  data = factor(svm.pred, levels = levels(test_clean$is_potentially_hazardous_asteroid)),
  reference = test_clean$is_potentially_hazardous_asteroid,
  positive = "Yes"
)
svm_cm
