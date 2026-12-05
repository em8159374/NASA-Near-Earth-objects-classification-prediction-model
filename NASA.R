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
install.packages("MASS")
library(MASS)
library(e1071)
install.packages("randomForest")
library("randomForest")
install.packages("keras3")
library("keras3")
library(ROCR)

##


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
threshold_results_logistic <- data.frame(
  threshold = thresholds,
  precision = NA,
  recall = NA,
  f1 = NA
)
# This thresholds variable will be used in all 5 models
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

########################################
## LINEAR DISCRIMINANT ANALYSIS (LDA) ##
########################################
LDA_model_1 <- MASS::lda(is_potentially_hazardous_asteroid ~ absolute_magnitude_h + kilometers_estimated_diameter_min + orbit_class_type + perihelion_distance + aphelion_distance + first_observation_year + observation_period_days + month_of_year,
              data = train_data)
LDA_model_1

LDA_prob_train <- predict(
  LDA_model_1,
  newdata = train_data
)$posterior[, "True"]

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

SVM_prob_train <- predict(
  SVM_model_2,
  newdata = train_data,
  probability = TRUE
)
SVM_prob_train <- attr(
  SVM_prob_train,
  "probabilities"
)[, "True"]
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
  RF_model_1,
  newdata = train_data,
  type = "prob"
)[, "True"]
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
  RF_model_1,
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

set.seed(12345)
history_DL <- DL_model %>% fit(
  x_train_DL,
  y_train_DL,
  epochs = 20,
  batch_size = 512,
  validation_split = 0.2
)
plot(history_DL)
DL_probabilities <- predict(DL_model, x_test_DL)

DL_predicted_class <- ifelse(
  DL_probabilities >= 0.5,
  "True",
  "False"
)

DL_predicted_class <- factor(
  DL_predicted_class,
  levels = c("False", "True")
)

DL_confusion <- confusionMatrix(
  DL_predicted_class,
  factor(test_data$is_potentially_hazardous_asteroid, levels = c("False", "True")),
  positive = "True"
)

DL_confusion

DL_prob_train <- as.vector(
  predict(DL_model, x_train_DL)
)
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
