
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

# Approximately 73.46% of customers have remained with the company,
# while 26.54% have discontinued their services. This indicates
# a moderate class imbalance in the dependent variable.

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

# The graph indicates a clear imbalance in the target variable, with
# over 5,000 customers classified as having not churned (No), compared
# with just under 2,000 customers who have churned (Yes). This indicates
# that customer retention is more common than customer attrition within
# the dataset. The imbalance should be considered during model evaluation,
# as accuracy alone may not provide a reliable measure of performance.

# Calculate the percentage distribution of customer churn.
round(prop.table(table(telco_data$Churn)) * 100, 2)

# 73.46% for (NO) and 26.54% for (YES)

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

# Customers with month-to-month contracts exhibit the highest churn
# rate, at approximately 43%, compared with 11% for one-year contracts
# and 3% for two-year contracts. This suggests that longer contractual
# commitments are associated with greater customer retention.
# Contract type may therefore be an important predictor of customer
# churn in subsequent classification models.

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

# Customers who have not churned exhibit a substantially higher
# median tenure of approximately 38 months, compared with 10 months
# for customers who have churned. This suggests that customers with
# shorter service histories are more likely to discontinue their
# subscriptions. Tenure may therefore be an important predictor
# of customer churn and long-term customer retention.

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

# Customers who have churned exhibit higher median monthly charges
# of approximately 80, compared with 65 for customers who have not
# churned. Retained customers also demonstrate greater variability
# in monthly charges, as indicated by the wider interquartile range.
# These findings suggest an association between higher monthly
# charges and customer churn, highlighting MonthlyCharges as a
# potentially relevant predictor in subsequent classification models.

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

# Customers using fibre optic internet services exhibit the highest
# churn rate of approximately 42%, compared with 19% for DSL users
# and 7% for customers without internet services. These differences
# suggest that customer churn is associated with the type of internet
# service subscribed to. InternetService may therefore contribute
# meaningful predictive information to the classification models.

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

# Customers using electronic checks exhibit the highest churn rate
# of approximately 45%, compared with 19% for mailed checks,
# 17% for automatic bank transfers and 15% for automatic credit
# card payments. These findings suggest that automatic payment
# methods are associated with greater customer retention.
# PaymentMethod may therefore serve as a relevant predictor
# of customer churn in subsequent classification models.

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

################################################################################
#
# SECTION 3: PREPERATION FOR CLASSIFICATION MODELLING
#
################################################################################

# step 1: DEFINING THE MODELLING DATASET

# A separate modelling dataset is created to preserve the original
# cleaned dataset and ensure consistency across classification models.

# The customerID variable is excluded because it represents a unique
# customer identifier rather than a meaningful explanatory characteristic.
# Its inclusion could introduce irrelevant information into the models.

model_data <- telco_data %>%
  select(-customerID)

# Examine the dimensions and structure of the modelling dataset.

dim(model_data)
glimpse(model_data)

# step 2: PARTITIONING THE DATASET

# The modelling dataset is divided into training and testing subsets
# to facilitate model development and independent performance evaluation.

# A fixed random seed is established to ensure reproducibility
# and consistency across the classification models.

set.seed(123)

# A temporary row identifier is assigned to each observation to
# ensure that the training and testing datasets remain mutually
# exclusive during the partitioning procedure.

split_data <- model_data %>%
  mutate(row_id = row_number())

# Verify the dimensions of the temporary dataset.

dim(split_data)

# Stratified random sampling is implemented to preserve the
# proportional distribution of customer churn across both subsets.

# Approximately 80% of observations from each category of the
# dependent variable are allocated to the training dataset.

train_data <- split_data %>%
  group_by(Churn) %>%
  slice_sample(prop = 0.80) %>%
  ungroup()

# The remaining observations are allocated to the testing dataset.
# This ensures that observations used during model estimation
# are not included in the final predictive evaluation.

test_data <- split_data %>%
  filter(!row_id %in% train_data$row_id)

# Confirm that there is no overlap between the two subsets.

length(intersect(train_data$row_id, test_data$row_id))

# Remove temporary row identifiers following dataset partitioning
# to prevent their inclusion as explanatory variables.

train_data <- train_data %>%
  select(-row_id)

test_data <- test_data %>%
  select(-row_id)



# step 3: VALIDATION OF DATASET PARTIONING

# Examine the dimensions of the training and testing datasets.

dim(train_data)
dim(test_data)

# The modelling dataset was successfully partitioned into a training datset
# containing 5634 observations and a testing dataset containing 1409 
# observations, representing an approximately 80:20 allocation of the orignal
# sample.


# Examine the frequency distribution of customer churn.

table(train_data$Churn)
table(test_data$Churn)

# The training dataset contains 4139 retained customers and 1495 churned
# customers, while the testing dataset contains 1035 retained customers and 374
# churned customers.

# Assess whether stratified sampling has preserved the proportional distribution
# of the dependent variable.

round(prop.table(table(train_data$Churn)) * 100, 2)
round(prop.table(table(test_data$Churn)) * 100, 2)

# The proportional distribution of customer churn is consistent across both the
# training and testing datasets, with 73.46% of customers classified as
# non-churned and 26.54% as churned.

# These results show that stratified sampling has successfully maintained the
# original class distribution across both datasets, allowing for a fair
# comparison of model performance.

# The class imbalance should still be considered when evaluating the models,
# as accuracy alone may not reflect how well they predict customer churn.










