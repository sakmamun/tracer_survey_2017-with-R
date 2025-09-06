###############################################################################
# Descriptive Analysis of World Bank Bangladesh Tracer Survey (2017)
# Data Published: 2019
# Analyst: [Md Shamsul Arifeen Khan Mamun]
# Date: [23 June 2024]
###############################################################################

# ----------------------
# 1. Load Required Libraries
# ----------------------
library(dplyr)    # For data manipulation (filter, mutate, summarize)
library(tidyr)    # For data tidying (though not explicitly used in this snippet)
library(ggplot2)  # For data visualization (highly recommended for descriptive analysis)
library(skimr)    # For quick and informative data summaries (optional but very useful)

# ----------------------
# 2. Data Cleaning Function & Initial Application
# ----------------------

# Define a function to standardize various representations of missing values
clean_null_values <- function(x) {
  x[x %in% c("#Null!", "NULL", "null", "NA", "N/A", "", " ")] <- NA
  return(x)
}

# Apply the cleaning function to the entire raw dataset
# This creates a new, cleaner version without altering the original 'dataset'
dataset_clean <- dataset %>%
  mutate(across(everything(), clean_null_values))


# ----------------------
# 3. Select and Rename Key Variables for Analysis
# ----------------------

# Create a new dataframe with only the variables of interest, using clear names.
# This makes subsequent code easier to write and read.
dataset_subset <- dataset_clean %>%
  select(
    gender = g1_2,                         # Demographic
    degree = g1_20,                        # Education
    subjects = g1_21,                      # Education
    marital_status = g1_23,                # Demographic
    work_experience = g2_8,                # Work History
    cgpa = g3_1,                           # Education (Academic Performance)
    current_employment_status = g4_2,      # Labor Market Outcome
    months_to_first_job = g5_1,            # Labor Market Outcome (Transition)
    employer_type = g5_3,                  # Labor Market Outcome (Job Characteristic)
    job_search_method = g5_8,              # Labor Market Outcome (Search Strategy)
    monthly_income = g5_21,                # Labor Market Outcome (Earnings)
    employment_sector = g12_10,            # Labor Market Outcome (Sector)
    hh_head = g12_1,                       # Household Characteristic
    hh_members = g12_2,                    # Household Characteristic
    father_edu = g12_5,                    # Socioeconomic Background
    father_work = g12_7,                   # Socioeconomic Background
    father_occup = g12_9,                  # Socioeconomic Background
    age = age,                             # Demographic
    age_2 = age_2                          # Demographic (Squared term for models?)
  )

# ----------------------
# 4. Specific Variable Cleaning and Type Conversion
# ----------------------

# It's efficient to handle all mutations in a single pipe.
# This avoids creating multiple intermediate objects.

dataset_analysis <- dataset_subset %>%
  mutate(
    months_to_first_job = as.numeric(ifelse(months_to_first_job == "#Null!", 0, months_to_first_job)),
    monthly_income = as.numeric(ifelse(monthly_income == "#Null!", 0, monthly_income)),
    job_search_method = factor(ifelse(job_search_method == "#Null!", "0", job_search_method)),
    employer_type = factor(ifelse(employer_type == "#Null!", "0", employer_type)),
    gender = factor(gender),
    degree = factor(degree),
    subjects = factor(subjects),
    marital_status = factor(marital_status),
    current_employment_status = factor(current_employment_status),
    employment_sector = factor(employment_sector),
    hh_head = factor(hh_head),
    father_work = factor(father_work),
    father_occup = factor(father_occup),
  )
    
    # Convert ordered categorical variables to ordered factors (if applicable)
    # Example: father_edu might have a natural order (e.g., "None" < "Primary" < "Secondary" < "Tertiary")
    # father_edu = factor(father_edu, ordered = TRUE, levels = c("None", "Primary", "Secondary", "Tertiary"))
  

dataset_analysis <- dataset_analysis %>%
  mutate(
    gender = factor(gender,
                    levels = c(1, 2),
                    labels = c("Male", "Female")),
  degree = factor(degree,
                    levels = c(1, 2, 3, 97),
                    labels = c("Degree Pass", "Honour's", "Masters", "Others")),
    subjects =factor (subjects,
                      levels= c(2,2801, 2151, 1601, 1901,2501,2351,1101, 2101),
                      labels =c("BSS", "Chemistry", "Social Work", "Islamic Studies", "Politial Science", "Accounting", "Marketing", "English","Sociology")),
    marital_status = factor(marital_status,
                     levels = c(1,2,3,4,5),
                     labels = c("unmarried", "married", "Divorced", "widowed", "separated")),
  )

# ----------------------
# 5. Recode Key Variables for Analysis
# ----------------------

# Recode the detailed employment status into a standardized tripartite variable.
# This is a standard practice in labor economics to categorize the working-age population.
# Original Variable: current_employment_status (likely a detailed survey question)
# New Variable:     employment_status_binary (a derived, analysis-ready variable)

dataset_analysis <- dataset_analysis %>%
  mutate(
    employment_status_binary = case_when(
      # Condition 1: EMPLOYED (Code = 1)
     # Codes 1, 2, 3 from the original variable map to 'Employed'.
      current_employment_status %in% c(1, 2, 3) ~ 1,
      
      # Condition 2: UNEMPLOYED (Code = 0)
      # According to the ILO standard, unemployed means without work, currently available to work, and actively seeking work.
      # This includes codes for laid off, seeking work for the first time, etc. (5, 6, 7, 9, 10).
      # Code 97 typically represents "Other"; we include it here based on the project definition.
      current_employment_status %in% c(5, 6, 7, 9, 10, 97) ~ 0,
      
      # Condition 3: NOT IN THE LABOR FORCE - NILF (Code = 2)
      # Includes those who are not working and not seeking work (e.g., full-time students, homemakers, retired, disabled).
      # Codes 4 and 8 from the original variable map to this category.
      current_employment_status %in% c(4, 8) ~ 2,
      
      # SAFETY NET CONDITION: Handles any unexpected or missing values.
      # If a value in `current_employment_status` is NA or doesn't match any above condition,
      # it will be explicitly set to NA in the new variable. This prevents silent errors.
      TRUE ~ NA_real_
    ),
    
    # Convert the numeric codes into a categorical (factor) variable with clear labels.
    # This step is CRUCIAL for interpretation in tables and plots.
    # levels: defines the original numeric codes (0, 1, 2) we assigned above.
    # labels: defines the human-readable names for those codes.
    employment_status_binary = factor(employment_status_binary,
                                      levels = c(0, 1, 2),
                                      labels = c("Unemployed", "Employed", "NILF")) # NILF = Not in the Labor Force
  )

# ----------------------
# 6. Verify the Recoding
# ----------------------

# It is essential to create a cross-tabulation to ensure the recoding was performed correctly.
# This table compares the original values against the new values to spot any mapping errors.
print("Cross-Tabulation of Original vs. Recoded Employment Status:")
table(Original = dataset_analysis$current_employment_status,
      Recoded = dataset_analysis$employment_status_binary,
      useNA = "always") # 'useNA' shows a count of any missing values in either variable.

# Get a simple frequency table of the new, cleaner variable for analysis.
print("Frequency of Recoded Employment Status:")
table(dataset_analysis$employment_status_binary, useNA = "always")
# ----------------------
# 5. Descriptive Analysis
# ----------------------

# Get a comprehensive overview of the final dataset
# Shows number of rows, missing values, and summaries for each variable type
print("Overview of the Analysis Dataset:")
skimr::skim(dataset_analysis)

# --- Categorical Variables (Frequencies & Proportions) ---
cat_vars <- c("gender", "degree", "current_employment_status", "employer_type", "job_search_method")

lapply(dataset_analysis[cat_vars], function(x) {
  tbl <- table(x, useNA = "always") # 'useNA' includes missing values in the count
  prop_tbl <- prop.table(tbl)
  return(list(Frequency = tbl, Proportion = round(prop_tbl * 100, 2)))
})

# --- Numeric Variables (Summary Statistics) ---
num_vars <- c("work_experience", "cgpa", "months_to_first_job", "monthly_income", "age", "hh_members")

# Basic summary (Min, Q1, Median, Mean, Q3, Max, NA count)
summary(dataset_analysis[num_vars])

# More robust summary using dplyr (can handle groups easily)
dataset_analysis %>%
  select(all_of(num_vars)) %>%
  summarise(across(everything(),
                   list(
                     Mean = ~mean(., na.rm = TRUE),
                     SD = ~sd(., na.rm = TRUE),
                     Median = ~median(., na.rm = TRUE),
                     Min = ~min(., na.rm = TRUE),
                     Max = ~max(., na.rm = TRUE),
                     NAs = ~sum(is.na(.))
                   ), .names = "{.col}_{.fn}"
  ))

# ----------------------
# 6. Basic Visualization 
# ----------------------

# Frequency table of income categories
dataset_analysis %>%
  mutate(
    income_category = case_when(
      is.na(monthly_income) ~ "Missing",
      monthly_income == 0 ~ "Zero",
      monthly_income <= 1000 ~ "Low (<=1000)",
      monthly_income <= 3000 ~ "Medium (1001-3000)",
      TRUE ~ "High (>3000)"
    )
  ) %>%
  count(income_category) %>%
  mutate(percentage = n / sum(n) * 100) %>%
  knitr::kable(caption = "Income Categories in dataset3")

# Statistical test for normality
shapiro.test(dataset_analysis$monthly_income) # Warning: may not work with large N


########################################################################################

# Histogram of a key numeric variable: Monthly Income
# Note: The distribution of income is often right-skewed.
ggplot(dataset_analysis, aes(x = monthly_income)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "black") +
  labs(title = "Distribution of Monthly Income",
       x = "Monthly Income (BDT?)", # Add currency unit if known
       y = "Count") +
  theme_minimal()


# Boxplot (better for showing outliers)
ggplot(dataset_analysis, aes(y = monthly_income)) +
  geom_boxplot(fill = "lightgreen") +
  labs(title = "Boxplot of Monthly Income in dataset3",
       y = "Monthly Income") +
  theme_minimal()

employment_status_binary


# Bar plot of a key categorical variable: Employment Status
ggplot(dataset_analysis, aes(x = employment_status_binary)) +
  geom_bar(fill = "coral") +
  labs(title = "Current Employment Status of Graduates",
       x = "Status",
       y = "Count") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) # Rotate labels if long


-----------------------------------------------------------------------------------

# Instead of count generate percentage on Y axis
# Calculate the percentages first
plot_data <- dataset_analysis %>%
  count(employment_status_binary) %>% # Count the number in each category
  mutate(percentage = n / sum(n) * 100) # Calculate the percentage

# View the data to be plotted
print(plot_data)

# Create the bar plot with percentages on the Y-axis
ggplot(plot_data, aes(x = employment_status_binary, y = percentage)) +
  geom_bar(stat = "identity", fill = "steelblue") + # Use 'identity' to plot the exact 'y' value
  geom_text(aes(label = sprintf("%.1f%%", percentage)), # Add text labels on bars
            vjust = -0.5, # Position the text just above the bar
            size = 3.5) +
  labs(title = "Current Employment Status of Graduates",
       x = "Employment Status",
       y = "Percentage (%)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
--------------------------------------------------------------------------------

# Boxplot: Income by Gender (Example of a bivariate relationship)
ggplot(dataset_analysis, aes(x = gender, y = monthly_income, fill = gender)) +
  geom_boxplot() +
  labs(title = "Monthly Income by Gender",
       x = "Gender",
       y = "Monthly Income") +
  theme_minimal()

# Enhanced density plot with better handling of income distribution
ggplot(dataset_analysis, aes(x = monthly_income, fill = gender)) +
  geom_density(alpha = 0.6, color = NA) +  # Remove outline for cleaner look
  labs(title = "Income Distribution by Gender",
       subtitle = "Density of Monthly Income Levels",
       x = "Monthly Income (Taka)",
       y = "Density",
       fill = "Gender",
       caption = "Source: World Bank Bangladesh Tracer Survey (2017)") +
  theme_minimal() +
  theme(legend.position = "bottom") +
  scale_fill_manual(values = c("Male" = "steelblue", "Female" = "coral"))  # Custom colors

# Converting to log variable

dataset_analysis <- dataset_analysis %>%
  mutate(
    logIncome = log(monthly_income + 1)
  )

## Create a Scatter Plot
ggplot(dataset_analysis, aes(x = monthly_income, y = logIncome)) +
  geom_point(alpha = 0.3) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red") + # Highlight 0 on x-axis
  labs(title = "Relationship: Income vs. log(Income + 1)",
       x = "Monthly Income",
       y = "log(Monthly Income + 1)") +
  theme_minimal()



ggplot(dataset_analysis, aes(x = logIncome)) +
  geom_histogram(aes(y = ..density..), 
                 bins = 30, 
                 fill = "steelblue", 
                 color = "white", 
                 alpha = 0.8) +
  geom_density(color = "red", linewidth = 1) +
  labs(title = "Distribution of Log-Transformed Monthly Income",
       x = "Log(Monthly Income)",
       y = "Density") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(hjust = 0.5))



#################################################################
# 7. Mincer Wage Equation
##################################
library(stargazer)
library(modelsummary)
library(pandoc)
library(sandwich)
library(flextable)

-----------------------------------------------------------------------
# Example
mincer_model <- lm(logIncome ~ age + age_2 + gender + degree + father_edu, 
                   data = dataset_analysis)
# Now this will work:
coeftest(mincer_model, vcov = vcovHC(mincer_model, type = "HC1"))


# Save a publication-ready table as a Word file
output_path <- "G:/College Studies_using_R Studio/wage_equation.docx"
modelsummary(
  mincer_model,
  vcov = vcovHC(mincer_model, type = "HC1"),
  output = output_path,
  statistic = "({std.error})",
  stars = TRUE,
  coef_rename = TRUE
)
-----------------------------------------------------------------
# Mincer_model reestimated without "subjects" variable
mincer_model2 <- lm(logIncome ~ age + age_2 + gender + degree + father_edu, 
                    data = dataset_analysis) 

# Now this will work:
coeftest(mincer_model2, vcov = vcovHC(mincer_model, type = "HC1"))
output_path <- "G:/College Studies_using_R Studio/wage_equation2.docx"
modelsummary(
  mincer_model2,
  vcov = vcovHC(mincer_model, type = "HC1"),
  output = output_path,
  statistic = "({std.error})",
  stars = TRUE,
  coef_rename = TRUE
)