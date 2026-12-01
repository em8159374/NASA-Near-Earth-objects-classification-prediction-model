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










