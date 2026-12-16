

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

# calculate the percentage of missing observations for each variable

missing_percentage <- colMeans(is.na(telco_data)) * 100

round(missing_percentage, 2)

# STEP 8: INVESTIGATING THE TOTALCHARGES VARIABLE

# The totalcharges variable requires particular attention because some
# some observations may contain blank entries.

# Although TotalCharges represents a numerical measure of customer expenditure,
# it may initially be imported as a character variable due to these blank values

# The variable is therefore examined before conversion to ensure that its format
# is appropriate for numerical analysis and subsequent modelling.

class(telco_data$TotalCharges)

# Examine observations where TotalCharges is blank

telco_data %>%
  filter(is.na(TotalCharges) | trimws(TotalCharges) == "") %>%
  select(customerID, tenure, MonthlyCharges, TotalCharges)

# The TotalCharges variable contains 11 missing observations, representing 
# approximately 0.16% of the dataset. No missing values were identified
# in the remaining variables.

# All 11 observations with missing TotalCharges have a tenure value of
# zero, indicating that these customers have not yet accumulated a
# period of service. Therefore, the missing values are considered
# structurally explainable rather than arbitrary.

# Given this context, replacing these missing values with zero is
# considered an appropriate data-cleaning decision. This approach
# preserves all 7,043 observations and avoids unnecessary data loss.

# STEP 9: HANDLING MISSING VALUES

# Replace missing TotalCharges values with zero only where tenure is zero.

telco_data <- telco_data %>%
  mutate(TotalCharges = if_else(is.na(TotalCharges) & tenure == 0,0,
                                TotalCharges))

# Verify that missing values have been addressed.
colSums(is.na(telco_data))

# Confirm the number of incomplete observations.
sum(!complete.cases(telco_data))

# CONFIRM DATASET DIMENSIONS:
dim(telco_data)

# STEP 10: DATA PREPERATION AND VARIABLE TRANSFORMATION

# convert categorical variables into factors.
# customerID is excluded because it is an identifier rather than a meaningful
# explanatory variable.

categorical_vars <- c(
  "gender",
  "Partner",
  "Dependents",
  "PhoneService",
  "MultipleLines",
  "InternetService",
  "OnlineSecurity",
  "OnlineBackup",
  "DeviceProtection",
  "TechSupport",
  "StreamingTV",
  "StreamingMovies",
  "Contract",
  "PaperlessBilling",
  "PaymentMethod",
  "Churn"
)

telco_data <- telco_data %>%
  mutate(across(all_of(categorical_vars), as.factor),
         
         # SeniorCitizen is coded numerically as 0 and 1,
         # but represents a binary categorical characteristic.
         
         SeniorCitizen = factor(SeniorCitizen,levels = c(0, 1),
                                labels = c("No", "Yes")))

# Inspect the updated variable types and dataset structure.
glimpse(telco_data)

# Examine the categories available for each factor.
lapply(telco_data[sapply(telco_data, is.factor)], levels)

# Examine the distribution of the target variable.
table(telco_data$Churn)

# Calculate the percentage distribution.
round(prop.table(table(telco_data$Churn)) * 100, 2)

# This means that 73.46% of customers have churned and 26.54% have remained

# Confirm dataset dimensions.
dim(telco_data)

# Confirm that no missing values remain.
colSums(is.na(telco_data))

# Check for duplicate customer identifiers.
sum(duplicated(telco_data$customerID))

# ANALYSIS:
# Categorical variables were converted into factors to ensure their appropriate
# treatment in subsequent statistical models. SeniorCitizen was also recoded as
# a binary factor, reflecting its categorical rather than continuous
# interpretation.

# The customerID variable was retained for identification and data management
# purposes but will be excluded from predictive modelling due to its lack of
# meaningful explanatory information.

# Churn was designated as the dependent variable, while the remaining customer
# characteristics will be considered as potential explanatory variables.

################################################################################
#
# SECTION 2: EXPLORATORY DATA ANALYSIS
#
################################################################################

# Distribution of the target variable: Churn

ggplot(telco_data, aes(x = Churn, fill = Churn)) +
  geom_bar() +
  labs(
    title = "Distribution of Customer Churn",
    x = "Customer Churn",
    y = "Number of Customers"
  ) +
  theme_minimal() +
  theme(legend.position = "none")













# Calculate the percentage distribution of customer churn.
round(prop.table(table(telco_data$Churn)) * 100, 2)

# Relationship between contract type and churn

ggplot(telco_data, aes(x = Contract, fill = Churn)) +
  geom_bar(position = "fill") +
  labs(
    title = "Customer Churn by Contract Type",
    x = "Contract Type",
    y = "Proportion of Customers",
    fill = "Churn"
  ) +
  scale_y_continuous(labels = scales::percent) +
  theme_minimal()











# Relationship between tenure and churn

ggplot(telco_data, aes(x = Churn, y = tenure, fill = Churn)) +
  geom_boxplot() +
  labs(
    title = "Customer Tenure by Churn Status",
    x = "Customer Churn",
    y = "Tenure (Months)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")









# Relationship between monthly charges and churn

ggplot(telco_data, aes(x = Churn, y = MonthlyCharges, fill = Churn)) +
  geom_boxplot() +
  labs(
    title = "Monthly Charges by Customer Churn",
    x = "Customer Churn",
    y = "Monthly Charges"
  ) +
  theme_minimal() +
  theme(legend.position = "none")










# Relationship between internet service and churn

ggplot(telco_data, aes(x = InternetService, fill = Churn)) +
  geom_bar(position = "fill") +
  labs(
    title = "Customer Churn by Internet Service",
    x = "Internet Service",
    y = "Proportion of Customers",
    fill = "Churn"
  ) +
  scale_y_continuous(labels = scales::percent) +
  theme_minimal()









# Relationship between payment method and churn

ggplot(telco_data, aes(x = PaymentMethod, fill = Churn)) +
  geom_bar(position = "fill") +
  labs(
    title = "Customer Churn by Payment Method",
    x = "Payment Method",
    y = "Proportion of Customers",
    fill = "Churn"
  ) +
  scale_y_continuous(labels = scales::percent) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 25, hjust = 1)
  )








# ANALYSIS:
# The exploratory analysis examines the distribution of the
# dependent variable and the relationship between customer churn
# and selected demographic, contractual and service-related
# characteristics.
#
# Bar charts are used to investigate categorical predictors,
# while boxplots are used to compare the distributions of
# continuous variables across churn categories.
#
# Proportional bar charts facilitate comparisons between
# categories by accounting for differences in group sizes.
#
# The findings provide an initial assessment of potential
# relationships between customer characteristics and churn.
# However, these visual associations do not establish causality
# and will require further investigation through classification
# modelling.

system("git --version")

system('git config --global user.email "samhyddeee@gmail.com"')

system('git config --global user.name "Sam Hyde"')

Sys.which("git")

