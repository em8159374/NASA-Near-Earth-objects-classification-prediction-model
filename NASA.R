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
library(car)
library(tidyverse)
library(caret)
library(rsample)
library(dplyr)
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
# Investigate what's causing the Desgination columns to be character not numeric
sum(is.na(NASA_NearEarthObjects))
colSums(is.na(NASA_NearEarthObjects))
NASA_NearEarthObjects$name_limited <- NULL
sum(duplicated(NASA_NearEarthObjects))
NASA_Clean <- NASA_NearEarthObjects
NASA_Clean$...1 <- NULL
NASA_Clean$neo_reference_id <- NULL
NASA_Clean$name <- NULL
NASA_Clean$id <- NULL
summary(NASA_Clean)

table(NASA_Clean$orbit_class_type)
cross_check <- NASA_Clean |>
  mutate(date_ok = last_observation_date >= first_observation_date)
cross_check[, c("id", "first_observation_date", "last_observation_date", "date_ok")]
table(NASA_Clean$orbit_class_type, useNA = "ifany")
table(NASA_Clean$orbit_class_description, useNA = "ifany")

#####################################
## EXPLORATORY DATA ANALYSIS (EDA) ##
#####################################

ggplot(NASA_Clean, aes(x = absolute_magnitude_h)) +
  geom_histogram(binwidth = 10, fill = "steelblue", colour = "white",
                 na.rm = TRUE) +
  labs(title = "Distribution of absolute magnitude",
       x = "|Magnitude|", y = "height") +
  theme_minimal()

ggplot(NASA_Clean, aes(x = kilometers_estimated_diameter_min, fill = month)) +
  geom_density(alpha = 0.4) +
  labs(title = "Temperature Distribution by Month",
       x = "Temperature (F)", y = "Density") +
  theme_minimal()

month <- factor(month(NASA_Clean$first_observation_date))


NASA_Clean %>%
  # 1. Keep only rows where the factor is "true" (adjust case if needed, e.g., "TRUE")
  filter(is_potentially_hazardous_asteroid == "true") %>%
  # 2. Group dates by month and count them
  count(month = floor_date(first_observation_date, "month")) %>%
  # 3. Plot
  ggplot(aes(x = month, y = n)) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Count of 'true' by Month",
    x = "Month",
    y = "Count"
  )
NASA_Clean %>%
  filter(!is.na(first_observation_date)) %>%
  mutate(ym = floor_date(first_observation_date, "month")) %>%
  group_by(ym) %>%
  summarise(n = sum(is_potentially_hazardous_asteroid == "Yes", na.rm = TRUE), .groups = "drop") %>%
  complete(ym = seq(min(ym), max(ym), by = "month"), fill = list(n = 0)) %>%
  group_by(month = month(ym, label = TRUE)) %>%
  summarise(avg_true = mean(n)) %>%
  ggplot(aes(x = month, y = avg_true)) +
  geom_col(fill = "mediumslateblue") +
  labs(
    title = "Average Number of Potentially Hazardous Asteroids by Calendar Month",
    x = "Month",
    y = "Average Count"
  )





######################
## DATA PREPARATION ##
######################

NASA_Clean$orbit_class_type <- as.factor(NASA_Clean$orbit_class_type)

NASA_Clean$is_sentry_object <- factor(
  NASA_Clean$is_sentry_object,
  levels = c(FALSE, TRUE),
  labels = c("No", "Yes")
)

NASA_Clean$is_potentially_hazardous_asteroid <- factor(
  NASA_Clean$is_potentially_hazardous_asteroid,
  levels = c(FALSE, TRUE),
  labels = c("No", "Yes")
)

NASA_Clean$orbit_class_description <- as.factor(NASA_Clean$orbit_class_description)

NASA_UdatedDataForModel <- NASA_Clean %>%
  mutate(
    first_observation_year = year(as.Date(first_observation_date)),
    observation_period_days = as.numeric(as.Date(last_observation_date) -as.Date(first_observation_date)),
    month_of_year = month(as.Date(first_observation_date))
  )
NASA_UdatedDataForModel$designation <- NULL
NASA_UdatedDataForModel$orbit_class_description <- NULL
NASA_UdatedDataForModel$orbit_id <- NULL
NASA_UdatedDataForModel$first_observation_date <- NULL
NASA_UdatedDataForModel$last_observation_date <- NULL

str(NASA_Clean)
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

##########################################

logistic_model_1 <-glm(is_potentially_hazardous_asteroid ~ absolute_magnitude_h + is_sentry_object + kilometers_estimated_diameter_min + kilometers_estimated_diameter_max + orbit_class_type + perihelion_distance + aphelion_distance + first_observation_year + observation_period_days + month_of_year,
                       data = train_data,
                       family = binomial)
summary(logistic_model_1)

car::vif(logistic_model_1)

logistic_model_2 <- glm(is_potentially_hazardous_asteroid ~ absolute_magnitude_h + is_sentry_object + kilometers_estimated_diameter_min + orbit_class_type + perihelion_distance + aphelion_distance + first_observation_year + observation_period_days + month_of_year,
                        data = train_data,
                        family = binomial
)
car::vif(logistic_model_2)

stepwise_model <- step(
  logistic_model_2,
  direction = "both",
  trace = 1
)
summary(stepwise_model)

neo_predictions <- test_data %>%
  mutate(
    predicted_probability = predict(
      stepwise_model,
      newdata = test_data,
      type = "response"
    )
  )

neo_predictions <- neo_predictions %>%
  mutate(
    predicted_class = factor(
      ifelse(predicted_probability >= 0.5, "Yes", "No"),
      levels = c("No", "Yes")
    )
  )
head(neo_predictions)
install.packages("Metrics")
library("Metrics")
install.packages("yardstick")
library("yardstick")
accuracy(
  neo_predictions,
  truth = is_potentially_hazardous_asteroid,
  estimate = predicted_class
)
precision(
  neo_predictions,
  truth = is_potentially_hazardous_asteroid,
  estimate = predicted_class,
  event_level = "second"
)
recall(
  neo_predictions,
  truth = is_potentially_hazardous_asteroid,
  estimate = predicted_class,
  event_level = "second"
)
conf_mat(
  neo_predictions,
  truth = is_potentially_hazardous_asteroid,
  estimate = predicted_class
)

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









