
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
# install.packages("tidyverse")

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
         
# SeniorCitizen is coded numerically as 0 and 1, but represents a binary
# categorical characteristic.
         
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

################################################################################
#
# SECTION 4: BINARY LOGISTIC REGRESSION (GLM)
#
################################################################################

# STEP 1: MODEL ESTIMATION

# Confirm that No is the reference category and Yes is the outcome of interest.

levels(train_data$Churn)

# STEP 2: LOGISTIC REGRESSION MODEL ESTIMATION

# The logistic regression model is fitted using the training dataset,
# consisting of 5,634 customer observations.

# All 19 explanatory variables are initially included to establish
# a comprehensive baseline model.

logistic_model <- glm(
  Churn ~ .,
  data = train_data,
  family = binomial(link = "logit")
)

# STEP 3: EXAMINATION OF MODEL RESULTS

# Generate a statistical summary of the fitted logistic regression model to
# examine coefficient estimates, standard errors,statistical significance and
# overall model fit.

summary(logistic_model)

# ANALYSIS:

# The initial logistic regression model identifies several statistically
# significant predictors of customer churn, including tenure, contract
# type, senior citizen status, payment method and total charges.

# Customers with longer tenure and longer contractual commitments
# exhibit lower estimated odds of churn, supporting the findings
# identified during exploratory data analysis.

# The reduction in deviance from 6519.5 to 4657.0 indicates that
# including the explanatory variables improves the overall model fit
# compared with the intercept-only model.

# However, seven coefficients could not be estimated due to
# singularities, indicating redundancy among certain explanatory
# variables. Further investigation is required before finalising
# the logistic regression model.

# STEP 4: INVESTIGATION OF MULTICOLLINEARITY

# The initial model contains seven coefficients that could not
# be estimated due to exact linear dependencies between predictors.

# Identify coefficients affected by singularities.

coef(logistic_model)[is.na(coef(logistic_model))]

# Examine exact linear dependencies within the fitted model.

alias(logistic_model)

# ANALYSIS:

# The results confirm perfect multicollinearity within the initial
# logistic regression model, with seven coefficients returning NA values.

# The alias analysis identifies exact linear dependencies between
# phone service, internet service and their associated service categories.

# These categories contain redundant information, preventing their
# coefficients from being estimated independently.

# Recoding the affected categories will address these dependencies
# while retaining useful explanatory information.

# STEP 5: ADRESSING REDUNDANT CATEGORICAL INFORMATION

# Identify the internet-related explanatory variables that
# contain redundant categorical information.

service_vars <- c(
  "OnlineSecurity",
  "OnlineBackup",
  "DeviceProtection",
  "TechSupport",
  "StreamingTV",
  "StreamingMovies"
)

# Define a function to recode redundant service categories while retaining
# information about service availability through the PhoneService and 
# InternetService variables.

recode_services <- function(data) {
  data %>%
    mutate(
      across(
        all_of(service_vars),
        ~ factor(if_else(. == "No internet service",
                         "No", as.character(.)))
      ),
      MultipleLines = factor(
        if_else(MultipleLines == "No phone service",
                "No", as.character(MultipleLines))))}

# Apply the same recoding procedure to the training and testing datasets to
# ensure consistency during modelling.

train_glm <- recode_services(train_data)
test_glm <- recode_services(test_data)

# Verify that the redundant categories have been removed.

lapply(train_glm[service_vars], levels)

levels(train_glm$MultipleLines)

# Confirm that all observations and explanatory variables
# have been retained following the transformation.

dim(train_glm)
dim(test_glm)

# Check that no missing values have been introduced.

sum(is.na(train_glm))
sum(is.na(test_glm))

# STEP 6: REVISED LOGISTIC REGRESSION MODEL

# Re-estimate the logistic regression model following the treatment of redundant
# categorical information.

logistic_model_refined <- glm(
  Churn ~ .,
  data = train_glm,
  family = binomial(link = "logit"))

# Examine the statistical summary of the revised model.

summary(logistic_model_refined)

# Verify whether the previously identified singularities have been successfully
# resolved.

sum(is.na(coef(logistic_model_refined)))

# Examine whether any exact linear dependencies remain.

alias(logistic_model_refined)

# Check whether the model has successfully converged.

logistic_model_refined$converged

# ANALYSIS:

# The revised model has successfully resolved all seven singularities, with no
# remaining undefined coefficients.

# The unchanged deviance and AIC values show that recoding the redundant
# categories has preserved the original model fit.

# Although the model has successfully converged, further checks are needed to
# assess multicollinearity between the remaining explanatory variables.

# step 7: ASSESSMENT OF MULTICOLLINEARITY

# Although perfect multicollinearity has been resolved, strong relationships
# may still exist between explanatory variables.

# The Variance Inflation Factor (VIF) is used to assess whether
# these relationships may affect the reliability of the
# estimated regression coefficients.

# Install and load the required package.

# install.packages("car")

library(car)

# Calculate the generalised variance inflation factors for the revised logistic
# regression model.

vif_results <- vif(logistic_model_refined)

# Display the results.

vif_results

# ANALYSIS:

# The VIF results show that multicollinearity remains between several 
# explanatory variables, particularly MonthlyCharges, which has the highest
# adjusted GVIF of 26.11.

# This is likely due to the relationship between customer charges, tenure and
# service subscriptions.

# As the primary objective is predicting customer churn, all explanatory
# variables are retained in the revised model.

# However, the remaining multicollinearity is acknowledged as a limitation when
# interpreting individual coefficients.

# STEP 8: MODEL PREDICTIONS

# Generate predicted probabilities of customer churn using the revised logistic 
# regression model and testing dataset.

logistic_probabilities <- predict(
  logistic_model_refined,
  newdata = test_glm,
  type = "response")

# Examine the first six predicted probabilities.

head(logistic_probabilities)

# Apply a classification threshold of 0.5 to convert predicted probabilities
# into binary churn classifications.

logistic_predictions <- factor(
  ifelse(logistic_probabilities >= 0.5, "Yes", "No"),
  levels = c("No", "Yes"))

# Examine the distribution of predicted classifications.

table(logistic_predictions)

# STEP 9: MODEL PERFORMANCE EVALUATION

# Construct a confusion matrix to compare predicted
# classifications against actual customer churn outcomes.

logistic_cm <- table(
  Actual = test_glm$Churn,
  Predicted = logistic_predictions
)

logistic_cm

# The confusion matrix shows that the model correctly classified 1153 out of
# 1409 customers, achieving an accuracy of 81.83%.

# However, 153 customers who churned were incorrectly classified as retained, 
# suggesting that the model is more effective at identifying customers who
# remain with the company.

# Extract values from the confusion matrix.

TN <- logistic_cm["No", "No"]
FP <- logistic_cm["No", "Yes"]
FN <- logistic_cm["Yes", "No"]
TP <- logistic_cm["Yes", "Yes"]

# Calculate classification performance metrics.

logistic_accuracy <- (TP + TN) / sum(logistic_cm)

logistic_precision <- TP / (TP + FP)

logistic_recall <- TP / (TP + FN)

logistic_specificity <- TN / (TN + FP)

logistic_f1 <- 2 * (logistic_precision * logistic_recall) /
  (logistic_precision + logistic_recall)

# Create a summary table of the performance metrics.

logistic_metrics <- data.frame(
  Accuracy = logistic_accuracy,
  Precision = logistic_precision,
  Recall = logistic_recall,
  Specificity = logistic_specificity,
  F1_Score = logistic_f1)

# Display the results to four decimal places.

round(logistic_metrics, 4)

# ANALYSIS:

# The logistic regression model achieved an accuracy of 81.83%,
# with a precision of 68.21% and an F1-score of 63.32%.

# However, the lower recall of 59.09% compared to a specificity
# of 90.05% shows that the model is better at identifying
# retained customers than those who churn.

# This highlights why accuracy alone is not sufficient when
# evaluating performance on an imbalanced dataset.

# ROC CURVE AND AREA UNDER THE CURVE (AUC)

# Install and load the required package.

# install.packages("pROC")

library(pROC)

# Generate the ROC curve using predicted probabilities.

logistic_roc <- roc(
  response = test_glm$Churn,
  predictor = logistic_probabilities,
  levels = c("No", "Yes"),
  direction = "<"
)

# Calculate the Area Under the Curve (AUC).

auc(logistic_roc)

# Plot the ROC curve.

plot(
  logistic_roc,
  col = "steelblue",
  lwd = 2,
  main = "ROC Curve - Logistic Regression",
  legacy.axes = TRUE
)

# ANALYSIS:

# The ROC curve remains well above the diagonal reference line,
# indicating that the model performs better than random classification.

# An AUC of 0.8465 demonstrates a good ability to distinguish
# between customers who churn and those who remain with the company.

################################################################################
#
# SECTION 5: DECISION TREE CLASSIFICATION
#
################################################################################

# STEP 1: INSTALL REQUIRED PACKAGES

# install.packages("rpart")
# install.packages("rpart.plot")

# Load the required packages.

library(rpart)
library(rpart.plot)

# STEP 2: DECISION TREE MODEL ESTIMATION

# Fit the decision tree model using the training dataset, including all 19
# explanatory variables.

# The classification method is specified because customer churn is represented
# as a binary categorical outcome.

set.seed(123)

tree_model <- rpart(
  Churn ~ .,
  data = train_data,
  method = "class",
  parms = list(split = "gini")
)

# Examine the fitted decision tree model.

print(tree_model)

# ANALYSIS:

# Contract type is selected as the first split, suggesting that it plays an 
# important role in predicting customer churn.

# Customers with month-to-month contracts, fibre optic internet and shorter
# tenure exhibit higher probabilities of churn.

# These findings support the relationships identified during exploratory data
# analysis.

# STEP 3: DECISION TREE VISUALISATION

# Visualise the fitted decision tree to examine its structure, classification
# rules and predicted outcomes.

rpart.plot(
  tree_model,
  type = 2,
  extra = 104,
  fallen.leaves = TRUE,
  main = "Decision Tree - Customer Churn"
)

# ANALYSIS:

# The decision tree identifies contract type as the primary
# variable for separating customers based on churn.

# Customers with longer contractual commitments demonstrate lower churn
# probabilities, while customers with monthly contracts, fibre optic internet
# and shorter tenure demonstrate the highest probability of churn.

# The visualisation highlights how interactions between explanatory variables
# contribute to churn predictions.

# STEP 4: ASSESSMENT OF TREE COMPLEXITY

# Examine the complexity parameter table to assess model complexity and 
# cross-validation error.

printcp(tree_model)

# ANALYSIS:

# The results show that the tree with three splits has the lowest
# cross-validation error at a CP value of 0.010702.

# Although the larger tree performs better on the training data, it performs
# slightly worse during cross-validation.

# Therefore, the tree will be pruned to reduce unnecessary complexity and
# minimise the risk of overfitting.

# STEP 5: PRUNING THE DECSION TREE

# Identify the complexity parameter associated with the lowest cross-validation
# error.

optimal_cp <- tree_model$cptable[
  which.min(tree_model$cptable[, "xerror"]), "CP"
]

optimal_cp

# Prune the original decision tree using the selected complexity parameter.

tree_model_pruned <- prune(tree_model, cp = optimal_cp)

# Examine the structure of the pruned decision tree.

print(tree_model_pruned)

# Visualise the pruned decision tree.

rpart.plot(
  tree_model_pruned,
  type = 2,
  extra = 104,
  fallen.leaves = TRUE,
  main = "Pruned Decision Tree - Customer Churn"
)

# ANALYSIS:

# Pruning has reduced the decision tree from five splits to three, making the
# model simpler and easier to interpret.

# Contract type, internet service and tenure remain the key variables used to
# predict customer churn.

# The pruned tree is selected as the final model due to its lower
# cross-validation error and reduced complexity.

# STEP 6: MODEL PREDICTIONS

# Generate predicted probabilities of customer churn using the pruned decision
# tree and testing dataset.

tree_probabilities <- predict(
  tree_model_pruned,
  newdata = test_data,
  type = "prob"
)[, "Yes"]

# Examine the first six predicted probabilities.

head(tree_probabilities)

# Convert predicted probabilities into binary classifications using a 
# classification threshold of 0.5.

tree_predictions <- factor(
  ifelse(tree_probabilities >= 0.5, "Yes", "No"),
  levels = c("No", "Yes")
)

# Examine the distribution of predicted classifications.

table(tree_predictions)

# ANALYSIS:

# The decision tree predicts that 1198 customers will remain
# with the company, while 211 customers will churn.

# The relatively low proportion of predicted churn cases
# suggests that the model may struggle to identify customers
# who actually churn. This will be examined through the
# confusion matrix and classification metrics.

# step 7: MODEL PERFOMANCE EVALUATION

# Construct a confusion matrix to compare the predicted classifications against
# the actual customer churn outcomes.

tree_cm <- table(
  Actual = test_data$Churn,
  Predicted = tree_predictions
)

tree_cm

# ANALYSIS:

# The decision tree correctly classified 1114 out of 1409 customers, achieving
# an accuracy of 79.06%.

# However, 229 customers who actually churned were incorrectly classified as
# retained, highlighting the model's difficulty in identifying customer churn.

# Extract the classification outcomes from the confusion matrix.

tree_TN <- tree_cm["No", "No"]
tree_FP <- tree_cm["No", "Yes"]
tree_FN <- tree_cm["Yes", "No"]
tree_TP <- tree_cm["Yes", "Yes"]

# Calculate the classification performance metrics.

tree_accuracy <- (tree_TP + tree_TN) / sum(tree_cm)

tree_precision <- tree_TP / (tree_TP + tree_FP)

tree_recall <- tree_TP / (tree_TP + tree_FN)

tree_specificity <- tree_TN / (tree_TN + tree_FP)

tree_f1 <- 2 * (tree_precision * tree_recall) /
  (tree_precision + tree_recall)

# Combine the performance metrics into a summary table.

tree_metrics <- data.frame(
  Accuracy = tree_accuracy,
  Precision = tree_precision,
  Recall = tree_recall,
  Specificity = tree_specificity,
  F1_Score = tree_f1
)

# Display the performance metrics to four decimal places.

round(tree_metrics, 4)

# ANALYSIS:

# The decision tree achieved an accuracy of 79.06% and a precision of 68.72%.

# However, the low recall of 38.77% compared to a specificity of 93.62% shows
# that the model is much better at identifying retained customers.

# This highlights the limitations of relying solely on accuracy when evaluating
# an imbalanced dataset.

# Generate the ROC curve using predicted probabilities.

tree_roc <- roc(
  response = test_data$Churn,
  predictor = tree_probabilities,
  levels = c("No", "Yes"),
  direction = "<"
)

# Calculate the area under the ROC curve.

auc(tree_roc)

# Visualise the ROC curve for the decision tree.

plot(
  tree_roc,
  col = "steelblue",
  lwd = 2,
  main = "ROC Curve - Decision Tree",
  legacy.axes = TRUE
)

# ANALYSIS:

# The ROC curve lies above the diagonal reference line, showing that the
# decision tree performs better than random guessing.

# With an AUC of 0.7955, the model is reasonably good at distinguishing between
# customers who churn and those
# who remain with the company.

# The curve is less smooth than the logistic regression curve because the pruned
# tree produces fewer distinct predicted probabilities.

################################################################################
#
# SECTION 6:DEEP NEURAL NETWORK CLASSIFICATION
#
################################################################################

# STEP 1: INSTALL AND LOAD REQUIRED PACKAGES:

# install.packages("keras3")
# install.packages("tensorflow")

# Load the required packages.

library(keras3)
library(tensorflow)

# Install Keras and its TensorFlow backend.

# reticulate::install_python(version = "3.11.9")

# keras3::install_keras(backend = "tensorflow")

# reticulate::virtualenv_starter(all = TRUE)


# verification of installation

library(keras3)
library(tensorflow)

tensorflow::tf_config()

# STEP 2: VERIFICATION OF EXISTING DATASETS

# Verify that the original training and testing datasets remain available
# following the automatic R session restart.

dim(train_data)
dim(test_data)

# Using the same training and testing datasets across all three classification
# models ensures consistency and supports a fair comparison of model performance.

# STEP 3: DATA PREPARATION, NUMERICAL ENCODING AND SCALING

# Unlike the previous two models, neural networks require numerical inputs. 
# Therefore, the categorical variables need to be encoded and the numerical 
# variables scaled before training the model.

# Split the existing training data into an 80% training subset and a 20% 
# validation subset.

# The validation data will help monitor how well the model learns and whether
# it begins to overfit during training.The original testing data will remain
# unchanged and will only be used to evaluate the final model.

set.seed(123)

# Create a temporary row identifier to keep track of observations.

# Reload tidyverse following the R session restart to access the functions
# required for data preparation.

library(tidyverse)

dnn_data <- train_data %>%
  mutate(row_id = row_number())

# Select 80% of the observations from each churn category to maintain a similar
# class distribution.

dnn_train <- dnn_data %>%
  group_by(Churn) %>%
  slice_sample(prop = 0.80) %>%
  ungroup()

# Use the remaining observations for validation.

dnn_validation <- dnn_data %>%
  filter(!row_id %in% dnn_train$row_id)

# Remove the temporary row identifier as it is no longer needed.

dnn_train <- dnn_train %>%
  select(-row_id)

dnn_validation <- dnn_validation %>%
  select(-row_id)

# Check the size of each dataset.

dim(dnn_train)
dim(dnn_validation)
dim(test_data)

# Check whether the proportion of churned and retained customers remains similar
# across both subsets.

round(prop.table(table(dnn_train$Churn)) * 100, 2)
round(prop.table(table(dnn_validation$Churn)) * 100, 2)

# ANALYSIS:
# The original training data has been successfully divided into 4,507 training 
# observations and 1,127 validation observations, while the testing data remains
# unchanged. Both subsets have almost identical churn proportions, showing that
# stratified sampling has preserved the original class distribution.

# STEP 4:  NUMERICAL ENCODING OF CATEGORICAL VARIABLES

# Convert categorical variables into binary columns (0 and 1) so the neural
# network can process them without assuming an order between categories.

# Separate the explanatory variables from the target variable.

dnn_train_x <- dnn_train %>% select(-Churn)
dnn_validation_x <- dnn_validation %>% select(-Churn)
dnn_test_x <- test_data %>% select(-Churn)

# Identify the categorical predictors.

dnn_categorical <- sapply(dnn_train_x, is.factor)

# Retain all categories when encoding the predictors.

dnn_contrasts <- lapply(
  dnn_train_x[dnn_categorical],
  contrasts,
  contrasts = FALSE
)

# Apply the same encoding across all three datasets.

x_train <- model.matrix(
  ~ . - 1,
  data = dnn_train_x,
  contrasts.arg = dnn_contrasts)

x_validation <- model.matrix(
  ~ . - 1,
  data = dnn_validation_x,
  contrasts.arg = dnn_contrasts)

x_test <- model.matrix(
  ~ . - 1,
  data = dnn_test_x,
  contrasts.arg = dnn_contrasts)

# Check the dimensions of the encoded datasets.

dim(x_train)
dim(x_validation)
dim(x_test)

# Check that the encoded columns match across all datasets.

identical(colnames(x_train), colnames(x_validation))
identical(colnames(x_train), colnames(x_test))

# Number of predictors before encoding.

ncol(dnn_train_x)

# Number of predictors after encoding.

ncol(x_train)

# ANALYSIS:
# Encoding increased the number of predictors from 19 to 46 without changing the
# number of observations. All three datasets contain the same predictor columns,
# ensuring consistency during training and evaluation.

# STEP 5: SCALING NUMERICAL PREDICTORS

# Scale the continuous predictors to prevent differences in measurement scales
# from affecting model training.

# Identify the continuous numerical predictors.

numeric_vars <- c("tenure", "MonthlyCharges", "TotalCharges")

# Calculate the mean and standard deviation using only the neural network 
# training data.

dnn_means <- colMeans(x_train[, numeric_vars])
dnn_sds <- apply(x_train[, numeric_vars], 2, sd)

# Scale the training predictors.

x_train[, numeric_vars] <- scale(
  x_train[, numeric_vars],
  center = dnn_means,
  scale = dnn_sds)

# Apply the same scaling to the validation data.

x_validation[, numeric_vars] <- scale(
  x_validation[, numeric_vars],
  center = dnn_means,
  scale = dnn_sds)

# Apply the same scaling to the testing data.

x_test[, numeric_vars] <- scale(
  x_test[, numeric_vars],
  center = dnn_means,
  scale = dnn_sds)

# Check the mean and standard deviation after scaling.

round(colMeans(x_train[, numeric_vars]), 4)
round(apply(x_train[, numeric_vars], 2, sd), 4)

# Check for missing values after preprocessing.

sum(is.na(x_train))
sum(is.na(x_validation))
sum(is.na(x_test))

# ANALYSIS:
# All three numerical predictors have been successfully
# standardised to a mean of 0 and a standard deviation of 1
# in the training data.
# No missing values were introduced during preprocessing.

# STEP 6: ENCODING THE TARGET VARIABLE

# Convert the target variable into binary numerical values, where 0 represents
# retained customers and 1 represents churn.

y_train <- as.numeric(dnn_train$Churn == "Yes")
y_validation <- as.numeric(dnn_validation$Churn == "Yes")
y_test <- as.numeric(test_data$Churn == "Yes")

# Check the distribution of the encoded target variable.

table(y_train)
table(y_validation)
table(y_test)

# Check that the number of target values matches the number of observations
# in each input matrix.

length(y_train) == nrow(x_train)
length(y_validation) == nrow(x_validation)
length(y_test) == nrow(x_test)

# ANALYSIS:
# The target variable has been successfully converted into binary values while
# preserving the original class distribution.The number of target values matches
# the number of observations in each dataset.

# STEP 7: CONSTRUCTION OF THE DEEP NEURAL NETWORK

# Set a seed to support reproducibility.

keras3::set_random_seed(123)

# Build a neural network with two hidden layers. ReLU helps the model learn more
# complex relationships, while sigmoid estimates the probability of a customer
# churning.

dnn_model <- keras_model_sequential() %>%
  layer_dense(units = 32, activation = "relu",
              input_shape = c(ncol(x_train))) %>%
  layer_dense(units = 16, activation = "relu") %>%
  layer_dense(units = 1, activation = "sigmoid")

# Display the network architecture and model parameters.

summary(dnn_model)

# ANALYSIS:
# The model contains two hidden layers with 32 and 16 neurons, followed by a
# single output neuron. A total of 2,049 trainable parameters will be adjusted
# during training to improve the model's predictions.

# STEP 8: COMPILING THE NEURAL NETWORK

# Use Adam to update the model's weights and biases. Binary cross-entropy
# measures prediction error, while accuracy monitors performance during training.

dnn_model %>% compile(
  optimizer = "adam",
  loss = "binary_crossentropy",
  metrics = c("accuracy"))

# step 9: TRAINING AND VALIDATION OF THE DEEP NEURAL NETWORK

# Use early stopping to reduce the risk of overfitting by monitoring validation
# loss during training.

early_stopping <- callback_early_stopping(
  monitor = "val_loss",
  patience = 10,
  restore_best_weights = TRUE)

# Train the model using the training dataset and monitor its performance on the
# validation dataset.

dnn_history <- dnn_model %>% fit(
  x_train, y_train,
  epochs = 100,
  batch_size = 32,
  validation_data = list(x_validation, y_validation),
  callbacks = list(early_stopping),
  verbose = 1)

# ANALYSIS:
# Training stopped after 18 epochs as validation loss was no longer improving.
# Training accuracy increased from 72.75% to 81.70%. Early stopping reduced the
# risk of overfitting by restoring the weights from the best performing epoch.

# STEP 10: VISUALISING TRAINING AND VALIDATION PERFORMANCE

# Plot training and validation accuracy and loss to assess learning progress
# and potential overfitting.

plot(dnn_history)

# ANALYSIS:
# Training and validation accuracy gradually stabilise at around 81%. Training 
# loss continues to decrease, while validation loss begins to increase slightly
# after the initial improvement.This suggests early signs of overfitting,
# supporting the use of early stopping.

# STEP 11:  GENERATING PREDICTIONS

# Generate predicted churn probabilities using the testing data.

dnn_probabilities <- as.numeric(predict(dnn_model, x_test))

# Display the first six predicted probabilities.

head(dnn_probabilities)

# Convert probabilities into classifications using a threshold of 0.5.

dnn_predictions <- factor(ifelse(dnn_probabilities >= 0.5, "Yes", "No"),
                          levels = c("No", "Yes"))

# Examine the distribution of predicted classifications.

table(dnn_predictions)

# STEP 11: MODEL PERFORMANCE EVALUATION

# CONFUSION MATRIX

# Compare the predicted classifications with the actual churn outcomes in the
# testing dataset.

dnn_cm <- table(Actual = test_data$Churn,
                Predicted = dnn_predictions)

dnn_cm

# ANALYSIS:
# The model correctly classified 1,132 customers and incorrectly classified 277
# customers. The model performs better at identifying retained customers than
# those who churn.

# CLASSIFICATION PERFORMANCE METRICS

# Extract values from the confusion matrix.

dnn_TN <- dnn_cm["No", "No"]
dnn_FP <- dnn_cm["No", "Yes"]
dnn_FN <- dnn_cm["Yes", "No"]
dnn_TP <- dnn_cm["Yes", "Yes"]

# Calculate classification performance metrics.
dnn_accuracy <- (dnn_TP + dnn_TN) / sum(dnn_cm)
dnn_precision <- dnn_TP / (dnn_TP + dnn_FP)
dnn_recall <- dnn_TP / (dnn_TP + dnn_FN)
dnn_specificity <- dnn_TN / (dnn_TN + dnn_FP)
dnn_f1 <- 2 * (dnn_precision * dnn_recall) / (dnn_precision + dnn_recall)

# Combine the performance metrics into a summary table.

dnn_metrics <- data.frame(
  Accuracy = dnn_accuracy,
  Precision = dnn_precision,
  Recall = dnn_recall,
  Specificity = dnn_specificity,
  F1_Score = dnn_f1)

# Display the performance metrics.

round(dnn_metrics, 4)

# ANALYSIS:
# The model achieved an accuracy of 80.34% and an F1-score of 60.03%. The higher
# specificity compared to recall shows that the model is better at identifying
# retained customers than those who churn. This may be partly influenced by the
# class imbalance.

# ROC CURVE AND AUC

# Calculate the ROC curve using the predicted churn probabilities.

dnn_roc <- roc(response = test_data$Churn,
               predictor = dnn_probabilities,
               levels = c("No", "Yes"),
               direction = "<")

# Calculate the area under the ROC curve.

auc(dnn_roc)

# Plot the ROC curve.

plot(dnn_roc, col = "steelblue", lwd = 2,
     main = "ROC Curve - Deep Neural Network",
     legacy.axes = TRUE)

# ANALYSIS:
# The ROC curve lies well above the diagonal reference line, showing that the
# model performs better than random guessing. An AUC of 0.8446 indicates that
# the neural network is good at distinguishing between customers who churn
# and those who remain with the company.

################################################################################
#
# SECTION 7: 
#
################################################################################

# Compare the predictive performance of the three classification models using
# the same testing dataset and evaluation metrics.

# STEP 1: CREATING A PERFORMANCE COMPARISON TABLE

# Combine the performance metrics from all three models.

model_comparison <- rbind(logistic_metrics,
                          tree_metrics,
                          dnn_metrics)

# Add the corresponding model names.

model_comparison$Model <- c("Logistic Regression",
                            "Decision Tree",
                            "Deep Neural Network")

# Add the AUC value for each model

model_comparison$AUC <- c(as.numeric(auc(logistic_roc)),
                          as.numeric(auc(tree_roc)),
                          as.numeric(auc(dnn_roc)))

# Rearrange the columns so the model name appears first.

model_comparison <- model_comparison %>% select(Model, everything())

# Round the performance metrics to four decimal places.

model_comparison <- model_comparison %>%
  mutate(across(where(is.numeric), ~ round(.x, 4)))

# Display the model comparison table.

model_comparison

# ANALYSIS:
# Logistic regression achieved the highest accuracy, recall, F1-score and AUC
# across the three models. The decision tree achieved the highest precision and
# specificity but had the lowest recall. The neural network performed similarly
# to logistic regression in terms of AUC.

# STEP 2: VISUALISING CLASSIFICATION PERFORMANCE

# Reshape the comparison table for visualisation.

comparison_long <- model_comparison %>%
  pivot_longer(cols = -Model,
               names_to = "Metric",
               values_to = "Score")

# Create a grouped bar chart to compare model performance.

ggplot(comparison_long, aes(x = Metric, y = Score, fill = Model)) +
  geom_col(position = "dodge") +
  labs(title = "Classification Model Performance Comparison",
       x = "Performance Metric",
       y = "Score",
       fill = "Model") +
  scale_y_continuous(limits = c(0, 1)) +
  theme_minimal() +
  theme(legend.position = "bottom")

# ANALYSIS:
# Logistic regression and the neural network show similar performance across
# most evaluation metrics. The decision tree achieved the highest specificity
# but performed considerably worse in terms of recall. All three models are 
# better at identifying retained customers than those who churn.

# STEP 3: COMPARING ROC CURVES

# Plot the ROC curve for logistic regression.

plot(logistic_roc, col = "steelblue", lwd = 2,
     main = "ROC Curve Comparison",
     legacy.axes = TRUE)

# Add the decision tree and neural network ROC curves.

plot(tree_roc, col = "tomato", lwd = 2, add = TRUE)
plot(dnn_roc, col = "forestgreen", lwd = 2, add = TRUE)

# Add a legend to identify each model and its AUC value.

legend("bottomright",
       legend = c("Logistic Regression (AUC = 0.8465)",
                  "Decision Tree (AUC = 0.7955)",
                  "Deep Neural Network (AUC = 0.8446)"),
       col = c("steelblue", "tomato", "forestgreen"),
       lwd = 2,
       cex = 0.8,
       bty = "n")

# ANALYSIS:
# All three models perform better than random guessing. Logistic regression and
# the neural network show very similar performance, with AUC values of 0.8465
# and 0.8446 respectively. The decision tree achieved the lowest AUC of 0.7955,
# indicating a weaker ability to distinguish between retained and churned
# customers.

################################################################################
#
# SECTION 8: CONCLUSION AND KEY FINDINGS
#
################################################################################

# SUMMARY OF KEY FINDINGS

# This project examined customer churn through the application
# of three classification models: logistic regression,
# decision tree and deep neural network.

# The exploratory data analysis highlighted several variables
# associated with customer churn, including contract type,
# tenure, monthly charges, internet service and payment method.

# Logistic regression provided the strongest overall performance,
# achieving an accuracy of 81.83% and an AUC of 0.8465.
# The neural network produced similar results, with an accuracy
# of 80.34% and an AUC of 0.8446.

# The decision tree was particularly effective at identifying
# retained customers but was less successful at identifying
# those who churned.

# Across all three models, retained customers were classified
# more successfully than churned customers. This may be partly
# attributed to the unequal distribution of churn outcomes
# within the dataset.

# MODEL SELECTION AND JUSTIFICATION

# Based on the evaluation results, logistic regression was selected as the most
# suitable model for predicting customer churn.

# The model achieved the highest accuracy, recall, F1-score and AUC, providing
# a better overall balance between identifying retained and churned customers.

# Although the neural network produced similar results, its additional
# complexity did not lead to an improvement in predictive performance.

# Logistic regression also offers greater interpretability, making it easier to
# understand how customer characteristics are associated with churn.

# However, the small difference in AUC between logistic regression and the
# neural network does not necessarily indicate a statistically significant
# difference.

# Considering predictive performance, model complexity and interpretability,
# logistic regression was considered the most appropriate model for this project.

# LIMITATIONS AND FUTURE IMPROVEMENTS

# One of the main limitations of this project was the class imbalance, as
# retained customers accounted for a much larger proportion of the dataset than
# churned customers. This may have contributed to the lower recall across
# all three classification models.

# Multicollinearity was also identified within the logistic regression model,
# which may affect the reliability and interpretation of individual coefficient
# estimates.

# The decision tree may have oversimplified some relationships, while the neural
# network required greater computational resources and was more difficult to
# interpret.

# Further improvements could include addressing class imbalance, exploring
# alternative classification thresholds and carrying out more extensive
# hyperparameter tuning.

# Future research could also use additional customer data to assess whether
# the models perform equally well across different customer populations.




