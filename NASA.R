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
    first_observation_year = year(
      as.Date(first_observation_date)
    ),
    
    observation_period_days = as.numeric(
      as.Date(last_observation_date) -
        as.Date(first_observation_date)
    )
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

logistic_model_1 <-glm(is_potentially_hazardous_asteroid ~ absolute_magnitude_h + is_sentry_object + kilometers_estimated_diameter_min + kilometers_estimated_diameter_max + orbit_class_type + perihelion_distance + aphelion_distance + first_observation_year + observation_period_days,
                    data = train_data,
                    family = binomial)
summary(logistic_model_1)

car::vif(logistic_model_1)

logistic_model_2 <- glm(is_potentially_hazardous_asteroid ~ absolute_magnitude_h + is_sentry_object + kilometers_estimated_diameter_min + orbit_class_type + perihelion_distance + aphelion_distance + first_observation_year + observation_period_days,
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

# Convert probabilities into classifications
neo_predictions <- neo_predictions %>%
  mutate(
    predicted_class = factor(
      ifelse(predicted_probability >= 0.5, "Yes", "No"),
      levels = c("No", "Yes")
    )
  )

# View predictions
head(neo_predictions)
   install.packages("Metrics")
library("Metrics")
install.packages("yardstick")
library("yardstick")
# Accuracy
accuracy(
  neo_predictions,
  truth = is_potentially_hazardous_asteroid,
  estimate = predicted_class
)

# Precision
precision(
  neo_predictions,
  truth = is_potentially_hazardous_asteroid,
  estimate = predicted_class,
  event_level = "second"
)

# Recall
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


