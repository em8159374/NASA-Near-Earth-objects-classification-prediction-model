#########################################################################################################
## MAST6100 FINAL PROJECT
## NASA NEAR-EARTH OBJECTS PREDICTION ANALYSIS
## Emily Nix - en288
##
## Objective: 
## To what extent can the physical and orbital characteristics of near-Earth objects predict whether they could potentially be hazardous to Earth, and how do the models covered compare in their performance?
##
## Recommended environment:
## All packages have been installed and run on R version 4.6.2, run on any version later than this.
#########################################################################################################

# This section determines if any of the packages are currently uninstalled on users device and automatically installs the pakcages that are necessary but missing
required_packages <- c(
  "tidyverse", "dplyr", "car", "rsample", "yardstick", "caret", "MASS", "e1071", "randomForest", "keras3", "ROCR")
# Identify packages that are not currently installed.
missing_packages <- required_packages[
  !required_packages %in% installed.packages()[, "Package"]]
# Install only the missing packages.
if (length(missing_packages) > 0) {install.packages(missing_packages)}

# Packages that need to be installed for this code (only need to be installed once) & the package version installed when writing this code:
# install.packages("tidyverse") 2.0.0
# install.packages("dplyr") 1.2.1
# install.packages("car") 3.1-5
# install.packages("rsample") 1.3.2
# install.packages("yardstick") 1.5.0
# install.packages("caret") 7.1-0
# install.packages("MASS") 7.3-66
# install.packages("e1071") 1.7-17
# install.packages("randomForest") 4.7-1.2
# install.packages("keras3") 1.5.1
# install.packages("ROCR") 1.0-12

# Load libraries from packages - this must be run to load the library into the R document
library(tidyverse)
library(dplyr)
library(car)
library(rsample)
library(yardstick)
library(caret)
library(MASS)
library(e1071)
library(randomForest)
library(keras3)
library(ROCR)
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
# outcome example: [1] "1979 XB"    "1982 YA" , this is just how the column is formatted so no concerns raised.
# Around 21000 observations have this structure
sum(duplicated(NASA_NearEarthObjects))
sum(is.na(NASA_NearEarthObjects))
colSums(is.na(NASA_NearEarthObjects))
# Check for duplicates and missing values - the majority of 'names_limited' is blank

NASA_Clean <- NASA_NearEarthObjects
NASA_Clean$name_limited <- NULL
NASA_Clean$...1 <- NULL
NASA_Clean$neo_reference_id <- NULL
NASA_Clean$name <- NULL
NASA_Clean$id <- NULL
NASA_Clean$orbit_class_description <- NULL
NASA_Clean$orbit_id <- NULL
NASA_Clean$is_sentry_object <- NULL
# Remove all descriptive columns that shouldn't be used to predict whether the asteroid is hazardous or not

length(unique(NASA_Clean$designation))
NASA_Clean$designation <- NULL

colSums(is.na(NASA_Clean))
summary(NASA_Clean)
# Check the structure and distribution of the cleaned data

invalid_dates <- NASA_Clean %>%
  filter(first_observation_date > last_observation_date)
nrow(invalid_dates)
# Check for invalid dates (where the first observation date is after the last observation date)

table(NASA_Clean$orbit_class_type)

NASA_Clean <- na.omit(NASA_Clean)
# Important to note this step was done as when it comes to predictions the columns must be of same length and there are only 16 missing values across the whole dataset (0.067%)

prop.table(table(NASA_Clean$is_potentially_hazardous_asteroid))*100
# Class imbalance of 91.3% False to 8.7% True

#####################################
## EXPLORATORY DATA ANALYSIS (EDA) ##
#####################################
ggplot(NASA_Clean, aes(x = kilometers_estimated_diameter_min, fill = is_potentially_hazardous_asteroid)) +
  geom_histogram(binwidth = 3, color = "midnightblue", alpha = 0.8) +
  facet_wrap(~ is_potentially_hazardous_asteroid, ncol = 2) + 
  scale_fill_manual(values = c(
    "FALSE" = "slateblue",
    "TRUE" = "dodgerblue3"
  ),
  guide = "none") +
  labs(
    title = "Distribution of min diameter by whether it is a potentially hazardous asteroid",
    x = "Estimated min diameter (km)",
    y = "Count of Asteroids"
  )
# Visual of minimum diameter per class

ggplot(NASA_Clean, aes(x = kilometers_estimated_diameter_max, fill = is_potentially_hazardous_asteroid)) +
  geom_histogram(binwidth = 3, color = "midnightblue", alpha = 0.8) +
  facet_wrap(~ is_potentially_hazardous_asteroid, ncol = 2) + 
  scale_fill_manual(values = c(
    "FALSE" = "slateblue",
    "TRUE" = "dodgerblue3"
  ),
  guide = "none") +
  labs(
    title = "Distribution of max diameter by whether it is a potentially hazardous asteroid",
    x = "Estimated maximum diameter (km)",
    y = "Count of Asteroids",
    fill = NULL
  )
# Visual of maximum diameter per class

ggplot(NASA_Clean, aes(x = orbit_class_type, fill = is_potentially_hazardous_asteroid)) +
  geom_bar(position = "fill", colour = "midnightblue", alpha = 0.8) +
  scale_fill_manual(values = c(
    "FALSE" = "slateblue",
    "TRUE" = "dodgerblue3"
  ),
  guide = "none") +
  labs(
    title = "Proportion of potentially hazardous asteroids by orbit class",
    x = "Orbit class",
    y = "Proportion"
  )
# Visual of orbit type per class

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
# Visual of positive cases in each month (across all years)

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
# Simplified visual ot only show the last 10 years of the dataset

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
# Visual for the average number of positive cases per month to see if there's a correlation between where the Earth is in its orbit around the Sun and the number of potentially hazardous asteroids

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
# Number of positive cases per year - increases dramatically after 2000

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
    title = "Total Number of Observed Asteroids by Year",
    x = "Year of First Observation",
    y = "Total Number of Asteroids"
  )
# Is this increase from the last graph just due to the use of better observational technologies? From this graph we can see all observation increased after 2000.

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
# Distribution of perihelion distance by class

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
    title = "Aphelion Distance by Whether the Asteroid is Hazardous or Not (log scale)",
    x = "Potentially Hazardous?",
    y = "Aphelion Distance"
  ) +
  guides(fill = "none", alpha = "none")
# Distribution of Aphelion distance by class (on a log scale as there's one observation that is very large)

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
# Distribution of Aphelion distance by class (y limit of 8 to see the distrbution slightly better)

######################
## DATA PREPARATION ##
######################

NASA_Clean$orbit_class_type <- as.factor(NASA_Clean$orbit_class_type)
NASA_Clean$is_potentially_hazardous_asteroid <- factor(
  NASA_Clean$is_potentially_hazardous_asteroid,
  levels = c(FALSE, TRUE),
  labels = c("False", "True")
)
# Make sure categorical variables are interpreted as factors

NASA_UdatedDataForModel <- NASA_Clean %>%
  mutate(
    first_observation_year = year(as.Date(first_observation_date)),
    observation_period_days = as.numeric(as.Date(last_observation_date) -as.Date(first_observation_date)),
    month_of_year = month(as.Date(first_observation_date))
  )
NASA_UdatedDataForModel$first_observation_date <- NULL
NASA_UdatedDataForModel$last_observation_date <- NULL
# Creat 3 new (more informative) predictors from the first and last observation dates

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
# Fit a temporary glm model to assess for collinearity between predictors
# This produces a warning message - this warning message is just due to the high multicollinearity between the two diameter predictors
car::vif(vif_test_model)

NASA_UdatedDataForModel$kilometers_estimated_diameter_min <- NULL
vif_test_model2 <- glm(
  is_potentially_hazardous_asteroid ~
    absolute_magnitude_h +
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
car::vif(vif_test_model2)
# No multicolliearity seen after removing estimated minimum diameter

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
# SPlit the data into a training and test data set ready for use on models
dim(train_data)
dim(test_data)
prop.table(table(train_data$is_potentially_hazardous_asteroid)) *100
prop.table(table(test_data$is_potentially_hazardous_asteroid)) *100
# CHeck to make sure the proportion of positive and negative response are roughly equal in both the training and test dataset

################################
## LOGISITIC REGRESSION MODEL ##
################################

logistic_model_1 <-glm(is_potentially_hazardous_asteroid ~ .,
                       data = train_data,
                       family = binomial)
summary(logistic_model_1)
# Fit the full logistic regression model

logistic_model_2 <- glm(is_potentially_hazardous_asteroid ~ absolute_magnitude_h + kilometers_estimated_diameter_max + orbit_class_type + perihelion_distance + aphelion_distance + first_observation_year + observation_period_days,
                        data = train_data,
                        family = binomial)
summary(logistic_model_2)
# Remove month_of_year as it had the greatest p-value meaning it was not statistically significant and will not contribute well to the outcome of whether an asteroid is hazardous or not

stepwise_model <- step(
  logistic_model_1,
  direction = "both",
  trace = 1
)
summary(stepwise_model)
# Stepwise selection model agrees with my decision to remove month_of_year from the model, this time based on the AIC criterion.
# This is our best logistic regression model

logistic_prob_train <- predict(
    stepwise_model,
    newdata = train_data,
    type = "response"
)
# Predict positive class probabilities using our decided logistic regression model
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
# Make predictions on the training dataset using a threshold of 0.5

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
# Experiment to see if lowering the threshold would make the trade-off between Accuracy, Sensitivity and Specificity any better

thresholds <- seq(0.05, 0.95, by = 0.01)
# This thresholds variable will be used in all 5 models
threshold_results_logistic <- data.frame(
  threshold = thresholds,
  precision = NA,
  recall = NA,
  f1 = NA
)
for (i in seq_along(thresholds)) {
  predicted_class_logistic <- ifelse(
    logistic_prob_train >= thresholds[i],
    "True",
    "False"
  )
  predicted_class_logistic <- factor(
    predicted_class_logistic,
    levels = c("False", "True")
  )
  cm_logistic <- confusionMatrix(
    predicted_class_logistic,
    train_data$is_potentially_hazardous_asteroid,
    positive = "True"
  )
  threshold_results_logistic$precision[i] <- cm_logistic$byClass["Pos Pred Value"]
  threshold_results_logistic$recall[i] <- cm_logistic$byClass["Sensitivity"]
  threshold_results_logistic$f1[i] <- cm_logistic$byClass["F1"]
}
best_threshold_logistic <- threshold_results_logistic[
  which.max(threshold_results_logistic$f1),
]
best_threshold_logistic
# This function loops through possible threshold values between 0.05 and 0.95 to determine the optimal one based on Precision, Recall and F1 score

logistic_pred_best_threshold_train <- factor(
  ifelse(logistic_prob_train >= best_threshold_logistic$threshold, "True", "False"),
  levels = c("False", "True")
)
logistic_cm_best_threshold_train <- confusionMatrix(
  logistic_pred_best_threshold_train,
  train_data$is_potentially_hazardous_asteroid,
  positive = "True"
)
logistic_cm_best_threshold_train
# we can see by comparing the 0.5 threshold outcomes to the optimal threshold outcome: the accuracy (91.1% -> 86.9%), sensitivity (13.5% -> 86.7%), specificity (98.5% -> 87.0%), so by using this new threshold of 0.16 we can increase the number of correctly identified positive cases drastically

logistic_prob_test <- predict(
  stepwise_model,
  newdata = test_data,
  type = "response"
)
logistic_pred_test <- factor(
  ifelse(logistic_prob_test >= best_threshold_logistic$threshold, "True", "False"),
  levels = c("False", "True")
)
logistic_cm_test <- confusionMatrix(
  logistic_pred_test,
  test_data$is_potentially_hazardous_asteroid,
  positive = "True"
)
logistic_cm_test
# Shows how the model performs on unseen test data 
# Accuracy - 86.4% - overall percentage of correct predictions
# Sensitivity - 83.9% - percentage of actual hazardous asteroids correctly identified
# Specificity - 86.7% - percentage of non-hazardous asteroids correctly identified

########################################
## LINEAR DISCRIMINANT ANALYSIS (LDA) ##
########################################
LDA_model_1 <- MASS::lda(is_potentially_hazardous_asteroid ~ absolute_magnitude_h + kilometers_estimated_diameter_max + orbit_class_type + perihelion_distance + aphelion_distance + first_observation_year + observation_period_days + month_of_year,
              data = train_data)
LDA_model_1
# Fit an LDA moedl with all predictors

LDA_prob_train <- predict(
  LDA_model_1,
  newdata = train_data
)$posterior[, "True"]

LDA_pred_train <- factor(
  ifelse(LDA_prob_train >= 0.5, "True", "False"),
  levels = c("False", "True")
)
LDA_cm_train <- confusionMatrix(
  LDA_pred_train,
  train_data$is_potentially_hazardous_asteroid,
  positive = "True"
)
LDA_cm_train
# Make predictions on the training dataset using the default threshold of 0.5

threshold_results_LDA <- data.frame(
  threshold = thresholds,
  precision = NA,
  recall = NA,
  f1 = NA
)
for (i in seq_along(thresholds)) {
  predicted_class_LDA <- ifelse(
    LDA_prob_train >= thresholds[i],
    "True",
    "False"
  )
  predicted_class_LDA <- factor(
    predicted_class_LDA,
    levels = c("False", "True")
  )
  cm_LDA <- confusionMatrix(
    predicted_class_LDA,
    train_data$is_potentially_hazardous_asteroid,
    positive = "True"
  )
  threshold_results_LDA$precision[i] <- cm_LDA$byClass["Pos Pred Value"]
  threshold_results_LDA$recall[i] <- cm_LDA$byClass["Sensitivity"]
  threshold_results_LDA$f1[i] <- cm_LDA$byClass["F1"]
}
best_threshold_LDA <- threshold_results_LDA[
  which.max(threshold_results_LDA$f1),
]
best_threshold_LDA
# Best threshold is 0.13 

LDA_pred_best_threshold_train <- factor(
  ifelse(LDA_prob_train >= best_threshold_LDA$threshold, "True", "False"),
  levels = c("False", "True")
)
LDA_cm_best_threshold_train <- confusionMatrix(
  LDA_pred_best_threshold_train,
  train_data$is_potentially_hazardous_asteroid,
  positive = "True"
)
LDA_cm_best_threshold_train
# comparing the statistics of the model for 0.5 threshold and best threshold:
# Accuracy - 90.6% -> 85.2%
# Sensitivity - 17.25 -> 86.3%
# Specificity - 97.6% -> 85.1%
# Major increase again by using the best threshold of 0.13

LDA_prob_test <- predict(
  LDA_model_1,
  newdata = test_data
)$posterior[, "True"]
LDA_pred_test <- factor(
  ifelse(LDA_prob_test >= best_threshold_LDA$threshold, "True", "False"),
  levels = c("False", "True")
)
LDA_cm_test <- confusionMatrix(
  LDA_pred_test,
  test_data$is_potentially_hazardous_asteroid,
  positive = "True"
)
LDA_cm_test
# Shows how the model performs on unseen test data 
# Accuracy - 91.1% - overall percentage of correct predictions
# Sensitivity - 84.3% - percentage of actual hazardous asteroids correctly identified
# Specificity - 35.1% - percentage of non-hazardous asteroids correctly identified

##################################
## SUPPORT VECTOR MACHINE (SVM) ##
##################################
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

# Next I'll tune the SVM to identify the best cost and gamma parameters to use in the model based on the trainng data
set.seed(123)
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
# If tuning_2 and tuning_3 take too long to run then can skip to line 597 - SVM_model_2 as the tuning functions are just calcualtions to find the optimal cost and gamma parameters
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
# SVM model using the best cost and gamma found in the tuning step (cost = 1, gamma = 0.5)

SVM_prob_train <- predict(
  SVM_model_2,
  newdata = train_data,
  probability = TRUE
)
SVM_prob_train <- attr(
  SVM_prob_train,
  "probabilities"
)[, "True"]

SVM_pred_train <- factor(
  ifelse(SVM_prob_train >= 0.5, "True", "False"),
  levels = c("False", "True")
)
SVM_cm_train <- confusionMatrix(
  SVM_pred_train,
  train_data$is_potentially_hazardous_asteroid,
  positive = "True"
)
SVM_cm_train
# Prediction on trsaining data using default 0.5 threshold

threshold_results_SVM <- data.frame(
  threshold = thresholds,
  precision = NA,
  recall = NA,
  f1 = NA
)
for (i in seq_along(thresholds)) {
  predicted_class_SVM <- ifelse(
    SVM_prob_train >= thresholds[i],
    "True",
    "False"
  )
  predicted_class_SVM <- factor(
    predicted_class_SVM,
    levels = c("False", "True")
  )
  cm_SVM <- confusionMatrix(
    predicted_class_SVM,
    train_data$is_potentially_hazardous_asteroid,
    positive = "True"
  )
  threshold_results_SVM$precision[i] <- cm_SVM$byClass["Pos Pred Value"]
  threshold_results_SVM$recall[i] <- cm_SVM$byClass["Sensitivity"]
  threshold_results_SVM$f1[i] <- cm_SVM$byClass["F1"]
}
best_threshold_SVM <- threshold_results_SVM[
  which.max(threshold_results_SVM$f1),
]
best_threshold_SVM

SVM_pred_best_threshold_train <- factor(
  ifelse(SVM_prob_train >= best_threshold_SVM$threshold, "True", "False"),
  levels = c("False", "True")
)
SVM_cm_best_threshold_train <- confusionMatrix(
  SVM_pred_best_threshold_train,
  train_data$is_potentially_hazardous_asteroid,
  positive = "True"
)
SVM_cm_best_threshold_train

SVM_prob_test <- predict(
  SVM_model_2,
  newdata = test_data,
  probability = TRUE
)
SVM_prob_test <- attr(
  SVM_prob_test,
  "probabilities"
)[, "True"]
SVM_pred_test <- factor(
  ifelse(SVM_prob_test >= best_threshold_SVM$threshold, "True", "False"),
  levels = c("False", "True")
)
SVM_cm_test <- confusionMatrix(
  SVM_pred_test,
  test_data$is_potentially_hazardous_asteroid,
  positive = "True"
)
SVM_cm_test

########################
## RANDOM FOREST (RF) ##
########################
set.seed(1234)
bag_model <- randomForest(
  is_potentially_hazardous_asteroid ~ .,
  data = train_data,
  mtry = 8,
  ntree = 500,
  importance = TRUE
)
bag_model

RF_model_1 <- randomForest(
  is_potentially_hazardous_asteroid ~ .,
  data = train_data,
  mtry = 3,
  ntree = 500,
  importance = TRUE
)
RF_model_1

RF_tuning <- tuneRF(
  x = train_data %>%
    dplyr::select(-is_potentially_hazardous_asteroid),
  y = train_data$is_potentially_hazardous_asteroid,
  mtryStart = 2,
  ntreeTry = 500,
  stepFactor = 1.5,
  improve = 0.01,
  trace = TRUE,
  plot = TRUE
)
RF_tuning
plot(RF_model_1)
importance(RF_model_1)
varImpPlot(RF_model_1)

RF_prob_train <- predict(
  bag_model,
  newdata = train_data,
  type = "prob"
)[, "True"]
RF_pred_train <- factor(
  ifelse(RF_prob_train >= 0.5, "True", "False"),
  levels = c("False", "True")
)
RF_cm_train <- confusionMatrix(
  RF_pred_train,
  train_data$is_potentially_hazardous_asteroid,
  positive = "True"
)
RF_cm_train

threshold_results_RF <- data.frame(
  threshold = thresholds,
  precision = NA,
  recall = NA,
  f1 = NA
)
for (i in seq_along(thresholds)) {
  predicted_class_RF <- ifelse(
    RF_prob_train >= thresholds[i],
    "True",
    "False"
  )
  predicted_class_RF <- factor(
    predicted_class_RF,
    levels = c("False", "True")
  )
  cm_RF <- confusionMatrix(
    predicted_class_RF,
    train_data$is_potentially_hazardous_asteroid,
    positive = "True"
  )
  threshold_results_RF$precision[i] <- cm_RF$byClass["Pos Pred Value"]
  threshold_results_RF$recall[i] <- cm_RF$byClass["Sensitivity"]
  threshold_results_RF$f1[i] <- cm_RF$byClass["F1"]
}
best_threshold_RF <- threshold_results_RF[
  which.max(threshold_results_RF$f1),
]
best_threshold_RF

RF_pred_best_threshold_train <- factor(
  ifelse(RF_prob_train >= best_threshold_RF$threshold, "True", "False"),
  levels = c("False", "True")
)
RF_cm_best_threshold_train <- confusionMatrix(
  RF_pred_best_threshold_train,
  train_data$is_potentially_hazardous_asteroid,
  positive = "True"
)
RF_cm_best_threshold_train

RF_prob_test <- predict(
  bag_model,
  newdata = test_data,
  type = "prob"
)[, "True"]
RF_pred_test <- factor(
  ifelse(RF_prob_test >= best_threshold_RF$threshold, "True", "False"),
  levels = c("False", "True")
)
RF_cm_test <- confusionMatrix(
  RF_pred_test,
  test_data$is_potentially_hazardous_asteroid,
  positive = "True"
)
RF_cm_test

#########################
## DEEP LEARNING MODEL ##
#########################
x_train_DL <- model.matrix(
  is_potentially_hazardous_asteroid ~ .,
  data = train_data
)[, -1]
x_test_DL <- model.matrix(
  is_potentially_hazardous_asteroid ~ .,
  data = test_data
)[, -1]

train_means_DL <- colMeans(x_train_DL)
train_sds_DL <- apply(x_train_DL, 2, sd)

x_train_DL <- scale(
  x_train_DL,
  center = train_means_DL,
  scale = train_sds_DL
)

x_test_DL <- scale(
  x_test_DL,
  center = train_means_DL,
  scale = train_sds_DL
)
y_train_DL <- ifelse(train_data$is_potentially_hazardous_asteroid == "True", 1, 0)
y_test_DL <- ifelse(test_data$is_potentially_hazardous_asteroid == "True", 1, 0)
set.seed(12345)
DL_model <- keras_model_sequential() %>%
  layer_dense(
    units = 16,
    activation = "relu",
    input_shape = ncol(x_train_DL)
  ) %>%
  layer_dense(
    units = 16,
    activation = "relu"
  ) %>%
  layer_dense(
    units = 1,
    activation = "sigmoid"
  )
DL_model %>% compile(
  optimizer = "rmsprop",
  loss = "binary_crossentropy",
  metrics = c("accuracy")
)

history_DL <- DL_model %>% fit(
  x_train_DL,
  y_train_DL,
  epochs = 20,
  batch_size = 512,
  validation_split = 0.2
)
plot(history_DL)

DL_prob_train <- as.vector(
  predict(DL_model, x_train_DL)
)
DL_pred_train <- factor(
  ifelse(DL_prob_train >= 0.5, "True", "False"),
  levels = c("False", "True")
)
DL_cm_train <- confusionMatrix(
  DL_pred_train,
  train_data$is_potentially_hazardous_asteroid,
  positive = "True"
)
DL_cm_train

threshold_results_DL <- data.frame(
  threshold = thresholds,
  precision = NA,
  recall = NA,
  f1 = NA
)
for (i in seq_along(thresholds)) {
  predicted_class_DL <- ifelse(
    DL_prob_train >= thresholds[i],
    "True",
    "False"
  )
  predicted_class_DL <- factor(
    predicted_class_DL,
    levels = c("False", "True")
  )
  cm_DL <- confusionMatrix(
    predicted_class_DL,
    train_data$is_potentially_hazardous_asteroid,
    positive = "True"
  )
  threshold_results_DL$precision[i] <- cm_DL$byClass["Pos Pred Value"]
  threshold_results_DL$recall[i] <- cm_DL$byClass["Sensitivity"]
  threshold_results_DL$f1[i] <- cm_DL$byClass["F1"]
}
best_threshold_DL <- threshold_results_DL[
  which.max(threshold_results_DL$f1),
]
best_threshold_DL

DL_pred_best_threshold_train <- factor(
  ifelse(DL_prob_train >= best_threshold_DL$threshold, "True", "False"),
  levels = c("False", "True")
)
DL_cm_best_threshold_train <- confusionMatrix(
  DL_pred_best_threshold_train,
  train_data$is_potentially_hazardous_asteroid,
  positive = "True"
)
DL_cm_best_threshold_train

DL_prob_test <- as.vector(
  predict(DL_model, x_test_DL)
)
DL_pred_test <- factor(
  ifelse(DL_prob_test >= best_threshold_DL$threshold, "True", "False"),
  levels = c("False", "True")
)
DL_cm_test <- confusionMatrix(
  DL_pred_test,
  test_data$is_potentially_hazardous_asteroid,
  positive = "True"
)
DL_cm_test

#####################
## ROC COMPARISONS ##
#####################
testdata_numeric <- ifelse(
  test_data$is_potentially_hazardous_asteroid == "True", 1, 0)
pred_logistic <- prediction(logistic_prob_test, testdata_numeric)
pred_LDA <- prediction(LDA_prob_test, testdata_numeric)
pred_RF <- prediction(RF_prob_test, testdata_numeric)
pred_SVM <- prediction(SVM_prob_test, testdata_numeric)
pred_DL <- prediction(DL_prob_test, testdata_numeric)
roc_logistic <- performance(pred_logistic, "tpr", "fpr")
roc_LDA <- performance(pred_LDA, "tpr", "fpr")
roc_RF <- performance(pred_RF, "tpr", "fpr")
roc_SVM <- performance(pred_SVM, "tpr", "fpr")
roc_DL <- performance(pred_DL, "tpr", "fpr")
auc_logistic <- performance(pred_logistic, "auc")@y.values[[1]]
auc_LDA <- performance(pred_LDA, "auc")@y.values[[1]]
auc_RF <- performance(pred_RF, "auc")@y.values[[1]]
auc_SVM <- performance(pred_SVM, "auc")@y.values[[1]]
auc_DL <- performance(pred_DL, "auc")@y.values[[1]]

plot(
  roc_logistic,
  col = "darkorchid",
  lwd = 2,
  main = "ROC Curve Comparison of the five Models"
)
plot(roc_LDA, add = TRUE, col = "deepskyblue3", lwd = 2)
plot(roc_RF, add = TRUE, col = "seagreen", lwd = 2)
plot(roc_SVM, add = TRUE, col = "sandybrown", lwd = 2)
plot(roc_DL, add = TRUE, col = "palevioletred1", lwd = 2)
abline(a = 0, b = 1, lty = 2, col = "grey")
legend(
  "bottomright",
  legend = c(
    paste("Logistic Regression (Area Under Curve =", round(auc_logistic, 3), ")"),
    paste("LDA (Area Under Curve =", round(auc_LDA, 3), ")"),
    paste("Random Forest (Area Under Curve =", round(auc_RF, 3), ")"),
    paste("SVM (Area Under Curve =", round(auc_SVM, 3), ")"),
    paste("Deep Learning (Area Under Curve =", round(auc_DL, 3), ")")
  ),
  col = c("darkorchid", "deepskyblue3", "seagreen", "sandybrown", "palevioletred1"),
  lwd = 4
)

AUC_comparison <- data.frame(
  Model = c(
    "Logistic Regression",
    "LDA",
    "Random Forest",
    "SVM",
    "Deep Learning"
  ),
  AUC = c(
    auc_logistic,
    auc_LDA,
    auc_RF,
    auc_SVM,
    auc_DL
  )
)
AUC_comparison[order(-AUC_comparison$AUC), ]

###########################################################
## POTENTIALLY HAZARDOUS ASTEROID PROBABILITY CALCULATOR ##
###########################################################

# This is tool created for the user to input the attributes of an asteroid to determine its probability of being potentially hazardous (using the bagged random forest model)
# TO USE: insert attribute next to each <- of the variable below (for orbit_class_type it needs to be within the "" provided), make sure your answer matches the accepted inputs given in the comment below each variable (capitalisation must match)
# only input is required between the ############# section below:

#############
absolute_magnitude_input <- 21
# CHOOSE: numeric (12-32)
estimated_max_diameter_input <- 9.6
# CHOOSE: numeric (0-18)
orbit_class_type_input <- "AMO"
# CHOOSE: "AMO", "APO", "ATE", "IEO"
perihelion_distance_input <- 0.199
# CHOOSE: numeric (0.09-1.3)
aphelion_distance_input <- 3.33
# CHOOSE: numeric(0.8-10)
first_observation_year_input <- 2018
# CHOOSE: numeric (1934-2020)
observation_period_days_input <- 11500
# CHOOSE: numeric (0-32000)
month_of_year_input <- 8
# CHOOSE: numeric (1-12)
#############

new_asteroid <- data.frame(
  absolute_magnitude_h = absolute_magnitude_input,
  kilometers_estimated_diameter_max = estimated_max_diameter_input,
  orbit_class_type = factor(orbit_class_type_input,
                          levels = levels(train_data$orbit_class_type)),
  perihelion_distance = perihelion_distance_input,
  aphelion_distance = aphelion_distance_input,
  first_observation_year = first_observation_year_input,
  observation_period_days = observation_period_days_input,
  month_of_year = month_of_year_input
)

hazardous_probability <- predict(
  bag_model,
  newdata = new_asteroid,
  type = "prob"
)[, "True"]

print(paste(
  "Probability of asteroid being hazardous:",
  round(hazardous_probability * 100, 2), "%"
))

