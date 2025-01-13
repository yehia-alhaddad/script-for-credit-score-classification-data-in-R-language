#-----------------------------
# Goup members names and Tpnums
# Mohammadomar Hashemi, TP074353
# Abu Hurrairah, TP073259
# JAWITUR RAHMAN MOHD SULTAN, TP068115 
# Yehia Rasheed Yehia Al Haddad, TP072510






# Call lib
library(ggplot2)
library(dplyr)
library(stringr)
library(na.tools)
library(crayon)
library(reader)
library(tidyr)
library(readxl)
library(grid)
library(DataExplorer)
library(class)
library(randomForest)
library(caret)
library(ggplot2)
library(e1071)
library(tidyverse)
library(xgboost)
library(corrplot)
library(rpart)
library(rpart.plot)

#===============================Data importing==================================
# Read file into df
filepath = "/Users/m7md3/Desktop/R assigment question /5. credit score classification data.csv"
df = read.csv(filepath)



#=============================Function==========================================

# Grouping the dataframe by Customer_ID
grouped_df <- df %>%
  group_by(Customer_ID)


# Function to fill NA values with the most frequent value
fill_na_with_mode <- function(column) {
  # Find the mode (most frequent value) in the column
  mode_value <- names(sort(table(column), decreasing = TRUE))[1]
  
  # Replace NA values with the mode
  column[is.na(column)] <- mode_value
  
  # Return the modified column
  return(column)
}

# Function to round off salary figures to two decimal points
round_off_values <- function(salary) {
  # Round the values in the vector to 2 decimal places
  rounded_salary <- round(salary, 2)
  
  # Return the rounded values
  return(rounded_salary)
}


# Function to substitute all values with the mode
substitute_all_with_mode <- function(vector) {
  # Calculate the mode (most frequent value) in the vector
  mode_val <- names(sort(table(vector), decreasing = TRUE))[1]
  
  # Replace all values in the vector with the mode
  vector[] <- mode_val
  
  # Return the modified vector
  return(vector)
}


# Function to eliminate underscores from strings
eliminate_underscore <- function(vector) {
  # Replace underscores with an empty string
  modified_vector <- gsub("_", "", vector)
  
  # Return the modified vector
  return(modified_vector)
}


# Function to eliminate negative signs from values
eliminate_negative_signs <- function(vector) {
  # Replace negative signs with an empty string
  positive_vector <- gsub("-", "", vector)
  
  # Return the modified vector
  return(positive_vector)
}


# Function to adjust age values
adjust_age <- function(age_vector) {
  # Convert the input to numeric
  age_numeric <- as.numeric(age_vector)
  
  # Set any values less than 18 to 18
  age_numeric[age_numeric < 18] <- 18
  
  # Return the adjusted age values
  return(age_numeric)
}


# Function to convert credit history age to total months
credit_history_to_months <- function(age_strings) {
  # Initialize a numeric vector to store total months
  months_total <- numeric(length(age_strings))
  
  # Loop through each age string
  for (i in seq_along(age_strings)) {
    if (!is.na(age_strings[i])) {
      # Split the string into years and months components
      age_parts <- strsplit(age_strings[i], " Years and | Months")[[1]]
      years <- as.numeric(age_parts[1])
      months <- as.numeric(age_parts[2])
      
      # Calculate total months and store in the vector
      months_total[i] <- years * 12 + months
    } else {
      months_total[i] <- NA
    }
  }
  
  # Return the vector with total months
  return(months_total)
}


# Function to replace NA values in credit_history_age column
replace_na_credit_age <- function(age_vector) {
  for (i in seq_along(age_vector)) {
    if (is.na(age_vector[i])) {
      if (i > 1 && !is.na(age_vector[i - 1])) {
        # Replace NA by taking the previous row + 1
        age_vector[i] <- age_vector[i - 1] + 1
      } else if (i < length(age_vector) && !is.na(age_vector[i + 1])) {
        # Replace NA by taking the next row - 1
        age_vector[i] <- age_vector[i + 1] - 1
      }
    }
  }
  
  return(age_vector)
}

# Function to convert age to months
convert_age_to_months <- function(age_vector) {
  return((age_vector - 18) * 12)
}

# Function to update credit history age if age in months is smaller
update_credit_history_age <- function(age, credit_history_age) {
  months_age <- age_to_months(age)
  revised_credit_history_age <- ifelse(months_age < credit_history_age, months_age, credit_history_age)
  return(revised_credit_history_age)
}

# Function to check for specific payment behaviors
contains_payment_behaviour <- function(vector) {
  grepl("High_spent_Small_value_payments|High_spent_Medium_value_payments|High_spent_Large_value_payments|Low_spent_Small_value_payments|Low_spent_Medium_value_payments|Low_spent_Large_value_payments", vector)
}

# Function to replace zero and negative values with one
replace_zero_and_negatives <- function(values) {
  values[values <= 0] <- 1
  return(values)
}

# Function to replace empty strings with "Not Specified"
fill_empty_with_default <- function(values) {
  values <- ifelse(values == "" | is.na(values), "Not Specified", values)
  return(values)
}

# Function to count the number of loan types
count_loan_types <- function(loan_string) {
  loan_list <- strsplit(loan_string, pattern = ",\\s*")[[1]]
  loan_count <- length(loan_list)
  return(loan_count)
}


# Function to substitute underscores with NA in the Occupation column
substitute_underscore_with_na <- function(vector) {
  # Replace strings composed entirely of underscores with NA
  vector <- ifelse(grepl("^_+$", vector), NA, vector)
  return(vector)
}


#==========================Data Cleaning/Pre-processing=========================

#---------------------------Clean Occupation-----------------------------

# Impute the Occupation column by replacing underscores with NA and filling NAs with the mode
df_imputed <- df_grouped %>%
  mutate(Occupation = substitute_underscore_with_na(Occupation),
         Occupation = fill_na_with_mode(Occupation)) %>%
  ungroup()

# Update the original df's Occupation column with the cleaned values
df$Occupation <- df_imputed$Occupation



#---------------------------Clean Num_Bank_Accounts----------------------

# Clean the Num_Bank_Accounts column by replacing different values with the mode 
# and ensuring no zeros or negative values
df_imputed <- df_grouped %>%
  mutate(Num_Bank_Accounts = substitute_all_with_mode(Num_Bank_Accounts),
         Num_Bank_Accounts = replace_zero_and_negatives(Num_Bank_Accounts)) %>%
  ungroup()

# Update the original df's Num_Bank_Accounts column with the cleaned values
df$Num_Bank_Accounts <- df_imputed$Num_Bank_Accounts
df$Num_Bank_Accounts <- as.numeric(df$Num_Bank_Accounts)

#---------------------------Clean Num_Credit_Card------------------------

# Clean the Num_Credit_Card column by ensuring no zeros or negative values 
# and replacing different values with the mode
df_imputed <- df_grouped %>%
  mutate(Num_Credit_Card = replace_zero_and_negatives(Num_Credit_Card),
         Num_Credit_Card = substitute_all_with_mode(Num_Credit_Card)) %>%
  ungroup()

# Update the original df's Num_Credit_Card column with the cleaned values
df$Num_Credit_Card <- df_imputed$Num_Credit_Card
df$Num_Credit_Card <- as.numeric(df$Num_Credit_Card)



#---------------------------Clean Interest_Rate--------------------------

# Clean the Interest_Rate column by replacing different values with the mode
df_imputed <- df_grouped %>%
  mutate(Interest_Rate = substitute_all_with_mode(Interest_Rate)) %>%
  ungroup()

# Update the original df's Interest_Rate column with the cleaned values
df$Interest_Rate <- df_imputed$Interest_Rate
df$Interest_Rate <- as.numeric(df$Interest_Rate)

#----------------------Clean Num_of_Loan and Type_of_Loan----------------
df_imputed <- df_grouped %>%
  mutate(Type_of_Loan = replace_empty_with_not_specified(Type_of_Loan),
         Num_of_Loan = sapply(Type_of_Loan, count_types_of_loan)) %>%
  ungroup()

# Replace df$Num_of_Loan with df_imputed%Num_of_Loan
df$Num_of_Loan <- df_imputed$Num_of_Loan
# Replace df$Type_of_Loan with df_imputed%Type_of_Loan
df$Type_of_Loan <- df_imputed$Type_of_Loan


#-----------------------Clean Num_of_Delayed_Payment---------------------

# Remove extraneous characters like underscores and dashes
df$Num_of_Delayed_Payment <- as.integer(gsub("[_-]", "", df$Num_of_Delayed_Payment))

# Replace values above 30 and null values with NA
df$Num_of_Delayed_Payment <- replace(df$Num_of_Delayed_Payment, df$Num_of_Delayed_Payment >= 30, NA)

# Impute NA values with the median of the column
median_value <- median(df$Num_of_Delayed_Payment, na.rm = TRUE)
df$Num_of_Delayed_Payment <- replace(df$Num_of_Delayed_Payment, is.na(df$Num_of_Delayed_Payment), median_value)


#----------------------------Total_EMI_per_month-------------------------

# Replace value "0" and values above 2000 with NA
df$Total_EMI_per_month <- replace(df$Total_EMI_per_month, df$Total_EMI_per_month == "0", NA)
df$Total_EMI_per_month <- replace(df$Total_EMI_per_month, df$Total_EMI_per_month > 2000, NA)

# Round the values to 2 decimal places
df$Total_EMI_per_month <- round(df$Total_EMI_per_month, 2)

# Impute NA values with the mean of the column
mean_value <- mean(df$Total_EMI_per_month, na.rm = TRUE)
df$Total_EMI_per_month <- replace(df$Total_EMI_per_month, is.na(df$Total_EMI_per_month), mean_value)


#-----------------------------Num_Credit_Inquiries-----------------------

# Replace values above 17 with NA
df$Num_Credit_Inquiries <- replace(df$Num_Credit_Inquiries, df$Num_Credit_Inquiries > 17, NA)

# Impute NA values with the median of the column
median_value <- median(df$Num_Credit_Inquiries, na.rm = TRUE)
df$Num_Credit_Inquiries <- replace(df$Num_Credit_Inquiries, is.na(df$Num_Credit_Inquiries), median_value)


#-----------------------------Payment_Behaviour--------------------------

# Replace unknown values with NA
df$Payment_Behaviour <- ifelse(contains_payment_behaviour(df$Payment_Behaviour), df$Payment_Behaviour, NA)

# Group data by Customer_ID
df_grouped <- df %>%
  group_by(Customer_ID)

# Impute missing values in the Payment_Behaviour column with the mode
df_imputed <- df_grouped %>%
  mutate(Payment_Behaviour = fill_na_with_mode(Payment_Behaviour)) %>%
  ungroup()

# Update the original df's Payment_Behaviour column with the imputed values
df$Payment_Behaviour <- df_imputed$Payment_Behaviour


#-----------------------------Changed_Credit_Limit-----------------------

# Replace values less than 0 with NA
df$Changed_Credit_Limit <- ifelse(as.numeric(df$Changed_Credit_Limit) < 0, NA, df$Changed_Credit_Limit)

# Impute NA values with the median of the column
median_value <- median(df$Changed_Credit_Limit, na.rm = TRUE)
df$Changed_Credit_Limit <- replace(df$Changed_Credit_Limit, is.na(df$Changed_Credit_Limit), median_value)



#---------------------------Delay_from_due_date--------------------------

# Replace negative values with 0
df$Delay_from_due_date[df$Delay_from_due_date < 0] <- 0

#---------------------------Payment_of_Min_Amount------------------------

# Replace 'NM' with 'No'
df$Payment_of_Min_Amount <- gsub("NM", "No", df$Payment_of_Min_Amount)

#---------------------------Credit_Mix-----------------------------------

# Group data by Customer_ID
df_grouped <- df %>%
  group_by(Customer_ID)

# Clean and impute the Credit_Mix column
df_imputed <- df_grouped %>%
  mutate(Credit_Mix = remove_underscore(Credit_Mix),
         Credit_Mix = replace(Credit_Mix, Credit_Mix == "", NA),
         Credit_Mix = fill_na_with_mode(Credit_Mix)) %>%
  ungroup()

# Update the original df's Credit_Mix column with the cleaned values
df$Credit_Mix <- df_imputed$Credit_Mix

# Summarize the Credit_Mix column
Credit_Mix_summary <- df %>%
  group_by(Credit_Mix) %>%
  summarise(Count = n())


#------------------------Amount_invested_monthly-------------------------

# Convert empty and unknown values to NA
df$Amount_invested_monthly[df$Amount_invested_monthly == ""] <- NA
df$Amount_invested_monthly[df$Amount_invested_monthly == "__10000__"] <- NA

# Convert Amount_invested_monthly to numeric type
df$Amount_invested_monthly <- as.numeric(df$Amount_invested_monthly)

# Calculate the mean Amount_invested_monthly for each Customer_ID
customer_mean_aim <- df %>%
  group_by(Customer_ID) %>%
  summarise(mean_amount = mean(Amount_invested_monthly, na.rm = TRUE))

# Merge the mean values back into the original dataframe
df <- df %>%
  left_join(customer_mean_aim, by = "Customer_ID")

# Impute NA values in Amount_invested_monthly with the mean values for each Customer_ID
df <- df %>%
  mutate(Amount_invested_monthly = ifelse(is.na(Amount_invested_monthly), mean_amount, Amount_invested_monthly)) %>%
  select(-mean_amount)  # Remove the temporary column

# Format Amount_invested_monthly to two decimal places
df$Amount_invested_monthly <- sprintf("%.2f", df$Amount_invested_monthly)

# Convert Amount_invested_monthly back to numeric
df$Amount_invested_monthly <- as.numeric(df$Amount_invested_monthly)


#-----------------------Monthly_Balance----------------------------------

# Convert empty and unknown values to NA
df$Monthly_Balance[df$Monthly_Balance == ""] <- NA
df$Monthly_Balance[df$Monthly_Balance == "__-333333333333333333333333333__"] <- NA

# Convert Monthly_Balance to numeric type
df$Monthly_Balance <- as.numeric(df$Monthly_Balance)

# Calculate the mean Monthly_Balance for each Customer_ID
customer_mean_mb <- df %>%
  group_by(Customer_ID) %>%
  summarise(mean_balance = mean(Monthly_Balance, na.rm = TRUE))

# Merge the mean values back into the original dataframe
df <- df %>%
  left_join(customer_mean_mb, by = "Customer_ID")

# Impute NA values in Monthly_Balance with the mean values for each Customer_ID
df <- df %>%
  mutate(Monthly_Balance = ifelse(is.na(Monthly_Balance), mean_balance, Monthly_Balance)) %>%
  select(-mean_balance)  # Remove the temporary column

# Format Monthly_Balance to two decimal places
df$Monthly_Balance <- sprintf("%.2f", df$Monthly_Balance)

# Convert Monthly_Balance back to numeric
df$Monthly_Balance <- as.numeric(df$Monthly_Balance)



#-------------------------------Clean Age--------------------------------

# Apply cleaning functions to the Age column
df_imputed <- df_grouped %>%
  mutate(Age = eliminate_negative_signs(Age),
         Age = remove_underscore(Age),
         Age = substitute_all_with_mode(Age),
         Age = adjust_age(Age)) %>%
  ungroup()

# Update the original df's Age column with the cleaned values
df$Age <- df_imputed$Age


#-----------------------Clean Monthly_Inhand_Salary----------------------

# Apply cleaning functions to the Monthly_Inhand_Salary column
df_imputed <- df_grouped %>%
  mutate(Monthly_Inhand_Salary = fill_na_with_mode(Monthly_Inhand_Salary),
         Monthly_Inhand_Salary = substitute_all_with_mode(Monthly_Inhand_Salary),
         Monthly_Inhand_Salary = round_off_values(as.numeric(Monthly_Inhand_Salary))) %>%
  ungroup()

# Update the original df's Monthly_Inhand_Salary column with the cleaned values
df$Monthly_Inhand_Salary <- df_imputed$Monthly_Inhand_Salary


#---------------------------Clean Annual_Income--------------------------

# Apply cleaning functions to the Annual_Income column
df_imputed <- df_grouped %>%
  mutate(Annual_Income = fill_na_with_mode(Annual_Income),
         Annual_Income = eliminate_underscore(Annual_Income),
         Annual_Income = substitute_all_with_mode(Annual_Income),
         Annual_Income = round_off_values(as.numeric(Annual_Income))) %>%
  ungroup()

# Update the original df's Annual_Income column with the cleaned values
df$Annual_Income <- df_imputed$Annual_Income


#----------------------------Clean Outstanding_Debt----------------------

# Apply cleaning functions to the Outstanding_Debt column
df_imputed <- df_grouped %>%
  mutate(Outstanding_Debt = eliminate_underscore(Outstanding_Debt),
         Outstanding_Debt = substitute_all_with_mode(Outstanding_Debt),
         Outstanding_Debt = round_off_values(as.numeric(Outstanding_Debt))) %>%
  ungroup()

# Update the original df's Outstanding_Debt column with the cleaned values
df$Outstanding_Debt <- df_imputed$Outstanding_Debt

#-------------------------Clean Credit_History_Age-----------------------

# Apply cleaning functions to the Credit_History_Age column
df_imputed <- df_grouped %>%
  mutate(Credit_History_Age = fill_na_with_mode(Credit_History_Age),
         Credit_History_Age = credit_history_to_months(Credit_History_Age),
         Credit_History_Age = impute_na_credit_age(Credit_History_Age)) %>%
  ungroup()

# Update the original df's Credit_History_Age column with the cleaned values
df$Credit_History_Age <- df_imputed$Credit_History_Age

# Ensure Credit_History_Age does not exceed the age in months
df$Credit_History_Age <- update_credit_history_age(df$Age, df$Credit_History_Age)

#---------------------Clean Credit_Utilization_Ratio---------------------

# Apply cleaning functions to the Credit_Utilization_Ratio column
df_imputed <- df_grouped %>%
  mutate(Credit_Utilization_Ratio = round_off_values(Credit_Utilization_Ratio)) %>%
  ungroup()

# Update the original df's Credit_Utilization_Ratio column with the cleaned values
df$Credit_Utilization_Ratio <- df_imputed$Credit_Utilization_Ratio



#---------------------------------------------------------------------------
# Mohammadomar Hashemi-----TP074353--------Analysis
#Objective:To investigate the Impact of Payment Behavior on Credit Score


#==========================Data Preprocessing==========================

# Convert categorical variables to numeric
data$Credit_Score_Num <- as.numeric(factor(data$Credit_Score, levels = c("Poor", "Standard", "Good")))
data$Payment_Behaviour_Num <- as.numeric(factor(data$Payment_Behaviour, levels = unique(data$Payment_Behaviour)))

# Check the converted columns
head(data[, c("Credit_Score", "Credit_Score_Num", "Payment_Behaviour", "Payment_Behaviour_Num")])

#==========================Analysis 1: Data Visualization==========================

# Distribution of Monthly Salary
ggplot(data, aes(x = Monthly_Inhand_Salary)) + 
  geom_histogram(binwidth = 500, fill = "blue", color = "black") + 
  theme_minimal() + 
  labs(title = "Distribution of Monthly Inhand Salary", x = "Monthly Inhand Salary", y = "Frequency")

# Distribution of EMI Payment
ggplot(data, aes(x = Total_EMI_per_month)) + 
  geom_histogram(binwidth = 10, fill = "green", color = "black") + 
  theme_minimal() + 
  labs(title = "Distribution of Total EMI per Month", x = "Total EMI per Month", y = "Frequency")

#==========================Analysis 2: Relationship Analysis==========================

# Relationship between Monthly Salary and Credit Score
ggplot(data, aes(x = Credit_Score, y = Monthly_Inhand_Salary, fill = Credit_Score)) +
  geom_boxplot() +
  ggtitle("Monthly Inhand Salary vs Credit Score") +
  xlab("Credit Score") +
  ylab("Monthly Inhand Salary") +
  scale_fill_brewer(palette = "Set3")

#==========================Analysis 3: Correlation Analysis==========================

# Correlation analysis
cor_matrix <- cor(data[, c("Monthly_Inhand_Salary", "Total_EMI_per_month", "Payment_Behaviour_Num", "Credit_Score_Num")])
print(cor_matrix)

#---------------------------------Extra Feuaters---------------------------------

#==========================Data Preprocessing==========================

# Convert categorical variables to numeric
data$Credit_Score_Num <- as.numeric(factor(data$Credit_Score, levels = c("Poor", "Standard", "Good")))
data$Payment_Behaviour_Num <- as.numeric(factor(data$Payment_Behaviour, levels = unique(data$Payment_Behaviour)))

# Check for missing values and remove them
data <- na.omit(data)

#==========================Extra Feature 1: Logistic Regression==========================

# Create a binary credit score variable
data$Credit_Score_Binary <- ifelse(data$Credit_Score_Num == 3, 1, 0)

# Fit a logistic regression model
log_model <- glm(Credit_Score_Binary ~ Monthly_Inhand_Salary + Total_EMI_per_month + Payment_Behaviour_Num, data = data, family = binomial)

# Display a summary of the logistic regression model
summary(log_model)

#==========================Extra Feature 2: Principal Component Analysis (PCA)==========================

# Scale the relevant numeric data
data_scaled <- scale(data[, c("Monthly_Inhand_Salary", "Total_EMI_per_month", "Payment_Behaviour_Num")])

# Perform PCA on the scaled data
pca_result <- prcomp(data_scaled, center = TRUE, scale. = TRUE)

# Display a summary of the PCA results
summary(pca_result)

# Plot the PCA results
plot(pca_result, type = "l")

#==========================Extra Feature 3: Random Forest Analysis==========================

# Convert Credit_Score_Num to a factor for classification
data$Credit_Score_Num <- as.factor(data$Credit_Score_Num)

# Set seed for reproducibility
set.seed(123)

# Split data into training and testing sets (80-20 split)
train_index <- sample(seq_len(nrow(data)), size = 0.8 * nrow(data))
train_data <- data[train_index, ]
test_data <- data[-train_index, ]

# Fit a random forest model to the training data
rf_model <- randomForest(Credit_Score_Num ~ Monthly_Inhand_Salary + Total_EMI_per_month + Payment_Behaviour_Num, data = train_data, importance = TRUE)

# Predict on the test data
rf_pred <- predict(rf_model, test_data)

# Generate a confusion matrix to evaluate the model
confusion_matrix <- table(test_data$Credit_Score_Num, rf_pred)
print(confusion_matrix)

# Calculate and print the accuracy of the model
accuracy <- sum(diag(confusion_matrix)) / sum(confusion_matrix)
print(paste("Accuracy:", round(accuracy, 2)))

# Display variable importance
importance(rf_model)
varImpPlot(rf_model)





#---------------------------------------------------------------------------
# Yehia Rasheed Yehia Al Haddad-----TP072510--------Analysis
# Objective: To investigate the effect of occupation on annual income

df <- df %>%
  mutate(
    Occupation = as.factor(Occupation),
    credit_score = as.factor(Credit_Score),
    payment_behaviour = as.factor(Payment_Behaviour)
  )

#---------------------------------Feature Engineering---------------------------------
df <- df %>%
  mutate(annual_savings = (Monthly_Inhand_Salary * 12) - (Total_EMI_per_month * 12))

#---------------------------------Exploratory Data Analysis---------------------------------
ggplot(df, aes(x = Occupation, y = Annual_Income)) +
  geom_boxplot() +
  labs(title = "Distribution of Annual Income by Occupation",
       x = "Occupation",
       y = "Annual Income")

#---------------------------------Analysis of Occupation and Annual Income---------------------------------
occupation_income <- df %>%
  group_by(Occupation) %>%
  summarize(
    mean_income = mean(Annual_Income, na.rm = TRUE),
    sd_income = sd(Annual_Income, na.rm = TRUE),
    median_income = median(Annual_Income, na.rm = TRUE),
    count = n()
  )

#---------------------------------Hypothesis Testing: ANOVA---------------------------------
anova_result <- aov(Annual_Income ~ Occupation, data = df)
summary(anova_result)

#---------------------------------Correlation Analysis---------------------------------
cor_data <- df %>%
  select(Interest_Rate, Monthly_Inhand_Salary, Total_EMI_per_month, annual_savings, credit_score)

cor_matrix <- cor(cor_data %>% select(-credit_score), use = "complete.obs")
corrplot::corrplot(cor_matrix, method = "circle", type = "upper")

#---------------------------------Multicollinearity Check---------------------------------
alias_check_model <- lm(credit_score_binary ~ Interest_Rate + Monthly_Inhand_Salary + Total_EMI_per_month + payment_behaviour + annual_savings, data = df)
vif_data <- vif(alias_check_model)

# Remove highly correlated predictors if any
if(any(vif_data > 5)) {
  high_vif_predictors <- names(vif_data[vif_data > 5])
  df <- df %>%
    select(-one_of(high_vif_predictors))
}

#---------------------------------Standardize the Data---------------------------------
df_standardized <- df %>%
  mutate(across(c(Interest_Rate, Monthly_Inhand_Salary, Total_EMI_per_month, annual_savings), scale))

#---------------------------------Logistic Regression Model---------------------------------
logistic_model <- glm(credit_score_binary ~ Interest_Rate + Monthly_Inhand_Salary + Total_EMI_per_month + payment_behaviour + annual_savings, 
                      data = df_standardized, 
                      family = binomial,
                      control = glm.control(maxit = 100))
summary(logistic_model)

#---------------------------------Random Forest Model---------------------------------
set.seed(123)
rf_model <- randomForest(credit_score ~ Interest_Rate + Monthly_Inhand_Salary + Total_EMI_per_month + payment_behaviour + annual_savings, data = df, ntree = 500, 
                         importance = TRUE)

# Feature Importance
varImpPlot(rf_model)

#---------------------------------Extra Features---------------------------------
# Visualizing credit score distribution by payment behaviour
ggplot(df, aes(x = payment_behaviour, fill = credit_score)) +
  geom_bar(position = "dodge") +
  labs(title = "Credit Score Distribution by Payment Behaviour",
       x = "Payment Behaviour",
       y = "Count")

# Adding interaction term to the logistic regression model
logistic_model_interaction <- glm(credit_score_binary ~ Interest_Rate * Monthly_Inhand_Salary + Total_EMI_per_month + payment_behaviour + annual_savings, 
                                  data = df_standardized, 
                                  family = binomial,
                                  control = glm.control(maxit = 100))
summary(logistic_model_interaction)

# Decision Tree Model
tree_model <- rpart(credit_score ~ Interest_Rate + Monthly_Inhand_Salary + Total_EMI_per_month + payment_behaviour + annual_savings, data = df, method = "class")
rpart.plot::rpart.plot(tree_model)



#========================== Abu Hurrairah TP073259 ==========================
#Objective : To investigate the relationship between monthly in-hand salary andmonthly EMI payments



# Load the dataset
data <- read_excel("C:\\Users\\Abu Hurrairah\\Downloads\\my_data.xlsx")

# Remove rows with missing values
data <- na.omit(data)

# Display the first few rows of the dataset
head(data)

# Descriptive Statistics
summary(data$Monthly_Inhand_Salary)
summary(data$Total_EMI_per_month)

# Correlation Analysis
correlation <- cor(data$Monthly_Inhand_Salary, data$Total_EMI_per_month)
print(paste("Correlation: ", correlation))

# Scatter Plot with Regression Line
ggplot(data, aes(x = Monthly_Inhand_Salary, y = Total_EMI_per_month)) +
  geom_point() +
  geom_smooth(method = "lm", col = "blue", se = FALSE) +
  labs(title = "Scatter Plot of Monthly In-hand Salary vs. Total EMI per Month",
       x = "Monthly In-hand Salary",
       y = "Total EMI per Month")

# Linear Regression Analysis
model <- lm(Total_EMI_per_month ~ Monthly_Inhand_Salary, data = data)
summary(model)

# Save the plot
ggsave("scatter_plot.png")

# Install the openxlsx package if not already installed
install.packages("openxlsx")

# Load the openxlsx package
library(openxlsx)


#Extra Feature


# Outlier Detection and Removal
outlier_detection <- function(data, variable) {
  # Calculate the first and third quartiles
  Q1 <- quantile(data[[variable]], 0.25)
  Q3 <- quantile(data[[variable]], 0.75)
  
  # Calculate the interquartile range (IQR)
  IQR <- Q3 - Q1
  
  # Define the lower and upper bounds for outliers
  lower_bound <- Q1 - 1.5 * IQR
  upper_bound <- Q3 + 1.5 * IQR
  
  # Identify outliers
  outliers <- data[[variable]] < lower_bound | data[[variable]] > upper_bound
  
  # Remove outliers from the dataset
  data_filtered <- data[!outliers, ]
  
  # Print message indicating the number of outliers removed
  cat("Number of outliers removed for variable", variable, ":", sum(outliers), "\n")
  
  return(data_filtered)
}

# Apply outlier detection and removal to Monthly In-hand Salary and Total EMI per Month variables
data <- outlier_detection(data, "Monthly_Inhand_Salary")
data <- outlier_detection(data, "Total_EMI_per_month")

# Save the filtered dataset
write.xlsx(data, "filtered_data.xlsx", rowNames = FALSE)



#========================== JAWITUR RAHMAN MOHD SULTAN (TP068115) ==========================
#OBJECTIVE: To investigate the impact of credit score on interest rate



# Load the data
file_path <- 'C:/Users/Abu Hurrairah/Downloads/my_data.xlsx'  # Using forward slashes for file path
data <- read_excel(file_path)

# Descriptive statistics for credit score and monthly balance
desc_stats <- data %>%
  select(Credit_Score, Monthly_Balance) %>%
  summary()

# Print descriptive statistics
print(desc_stats)

# Plot the distribution of Credit Scores
ggplot(data, aes(x = Credit_Score)) +
  geom_bar() +
  ggtitle('Distribution of Credit Scores') +
  xlab('Credit Score') +
  ylab('Count')

# Box plot for Credit Score vs Monthly Balance
ggplot(data, aes(x = Credit_Score, y = Monthly_Balance)) +
  geom_boxplot() +
  ggtitle('Credit Score vs Monthly Balance') +
  xlab('Credit Score') +
  ylab('Monthly Balance')

# Calculate Debt to Income Ratio
data <- data %>%
  mutate(Debt_to_Income_Ratio = Outstanding_Debt / Annual_Income)

# Box plot for Credit Score vs Debt to Income Ratio
ggplot(data, aes(x = Credit_Score, y = Debt_to_Income_Ratio)) +
  geom_boxplot() +
  ggtitle('Credit Score vs Debt to Income Ratio') +
  xlab('Credit Score') +
  ylab('Debt to Income Ratio')

# Display the first few rows with the new feature
head(data %>% select(Credit_Score, Monthly_Balance, Debt_to_Income_Ratio))


#Extra Feature



# Calculate Credit Utilization Ratio (assuming Credit_Utilization_Ratio is not already in the dataset)
# Credit Utilization Ratio = (Outstanding Debt / (Annual Income / 12)) * 100
data <- data %>%
  mutate(Credit_Utilization_Ratio = (Outstanding_Debt / (Annual_Income / 12)) * 100)

# Descriptive statistics for new feature
desc_stats_utilization <- data %>%
  select(Credit_Utilization_Ratio) %>%
  summary()

# Print descriptive statistics for the new feature
print(desc_stats_utilization)

# Box plot for Credit Score vs Credit Utilization Ratio
ggplot(data, aes(x = Credit_Score, y = Credit_Utilization_Ratio)) +
  geom_boxplot() +
  ggtitle('Credit Score vs Credit Utilization Ratio') +
  xlab('Credit Score') +
  ylab('Credit Utilization Ratio')

# Scatter plot for Monthly Balance vs Credit Utilization Ratio
ggplot(data, aes(x = Credit_Utilization_Ratio, y = Monthly_Balance, color = Credit_Score)) +
  geom_point() +
  ggtitle('Monthly Balance vs Credit Utilization Ratio') +
  xlab('Credit Utilization Ratio') +
  ylab('Monthly Balance')











