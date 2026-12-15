

# TELCO CUSTOMER CHURN PROJECT

# PROJECT DESCRIPTION
 
# The purpose of this project is to investigate customer churn
# within a telecommunications company using classification 
# techniques in R.

# Customer churn refers to customers discontinuing their subscriptions
# or services with a company.

# The dataset contains customer demographic information, account details,
# subscribed services and customer churn status. The target variable for
# this classification project is churn, which indicates whether a customer
# has left the company (YES) or remained with the company (NO).

# STEP 1: INSTALL AND LOAD THE REQUIRED PACKAGES

# The tidyverse package provides a collection of R packages used for data
# manipulation, data cleaning and data analysis.

# It includes the readr package, which provides the read_csv() function used to
# import CSV files into R.

# The install.packages() function downloads and installs tidyverse. This only
# needs to be completed once.

# Install tidyverse package
install.packages("tidyverse")

# The library() function loads the installed package into the current R session,
# allowing its functions to be used.

# Load tidyverse package

library(tidyverse)

# step 2: IMPORT THE TELCO CUSTOMER CHURN DATASET

# The dataset is stored in CSV (Comma-Separated Values) format.The read_csv()
# function from the tidyverse readr package imports the data into R.

# The imported dataset is assigned to an object called telco_data, which allows
# us to access and analyse the information throughout the project.

# show_col_types = FALSE prevents R from displaying the
# column type information message during data import.



# Import Telco Customer Churn Dataset
telco_data <- read_csv("Telco-Customer-Churn.csv",
                       show_col_types = FALSE)

# STEP 3: VIEW THE IMPORTED DATASET

# An initial inspection is conducted to assess the organisation and general
# presentation of the imported data.

# Examining the first observations provides an opportunity to identify the 
# structure of individual records, review the representation of variables and
# identify any immediately apparent data quality concerns.

# View the dataset

View(telco_data)

# Display the first six observations

head(telco_data)

# STEP 4: ASSESSING THE DIMENSIONS OF THE DATASET:

# The dimensions of the dataset are examined to establish the overall sample
# size and number of available variables.This information provides an indication
# of the volume of customer information available for the analysis and helps
# determine the suitability of the dataset for classification modelling.

# Check dataset dimensions

dim(telco_data)

# 7043 observations of 21 variables.


# STEP 4: IDENTIFICATION OF VARIABLES

# The variable names are examined to establish the range of information
# available within the dataset.
# This is particularly important for distinguishing between potential explanatory
# variables and the response variable.

# The variable Churn is identified as the classification
# outcome, while the remaining variables provide potential
# customer-level predictors.

# Examine variable names

colnames(telco_data)


# step 5: EXAMINATION OF VARIABLE STRUCTURE AND DATA TYPES

# The underlying structure of the dataset is investigated to establish how each
# variable has been represented within the R environment.

# This includes distinguishing between numerical variables and categorical or
# character variables.

# Understanding these data types is essential when determining appropriate
# preprocessing requirements, selecting statistical methods and preparing
# variables for the classification algorithms.

# Particular attention will be given to variables that may require conversion or
# further data cleaning.

# Examine data structure

glimpse(telco_data)


# STEP 6: DESCRIPTIVE SUMMARY OF DATA:

# Descriptive statistics are generated to provide an initial understanding of 
# the distribution and characteristics of the dataset.

# Numerical variables are examined through measures including the mean, median,
# minimum and maximum values. Categorical variables are summarised according to
# their observed categories and frequencies.

# This stage provides an initial assessment of the characteristics of the 
# customer sample and may help identify unusual observations, potential
# inconsistencies and variables requiring further investigation.

# The findings will inform the subsequent data cleaning and exploratory data
# analysis stages.

# Generate summary statistics

summary(telco_data)

# STEP 7: ASSESSING MISSING VALUES:

# An assessment of missing data is conducted to determine whether any variables
# contain incomplete observations.

# Missing values may reduce the amount of information available for statistical
# modelling and can potentially introduce bias if they are not appropriately 
# addressed.

# The number of missing observations is calculated for each variable to identify
# where further investigation or preprocessing may be necessary.

colSums(is.na(telco_data))
sum(is.na(telco_data))

# We can see that there is 11 total empty cells which is far below the
# assessment brief criteria of avoiding datasets with moe than 30% observations
# containing missing data. (11/7043) is around 0.16 which is less than 0.3

str(telco_data)









