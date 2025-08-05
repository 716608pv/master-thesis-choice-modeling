# Rotterdam School of Management, Erasmus University
# MScBA Master in Management
# MSc Thesis
# Stars, Opinions, and Price: Consumer Trade-offs in E-Commerce
# Student: Pablo Valdés (716608)

#------------------------------------------------------
# Clear the global environment

remove(list=ls())
cat("\f")

#------------------------------------------------------
# Package loading

# install.packages("ggplot2", dependencies = TRUE)
library(ggplot2)

# install.packages("RColorBrewer", dependencies = TRUE)
library(RColorBrewer)

# install.packages("psych", dependencies = TRUE)
library(psych)

# install.packages("stargazer", dependencies = TRUE)
library(stargazer)

# install.packages("plyr", dependencies = TRUE)
library(plyr)

# install.packages("car", dependencies = TRUE)
library(car)

# install.packages("readxl", dependencies = TRUE)
library(readxl)

# install.packages("ppcor", dependencies = TRUE)
library(ppcor)

# install.packages("lm.beta", dependencies = TRUE)
library(lm.beta)

# install.packages("rpart", dependencies = TRUE)   
library(rpart)

# install.packages("rpart.plot", dependencies = TRUE) 
library(rpart.plot)

# install.packages("ROCR", dependencies = TRUE)
library(ROCR)

# install.packages("randomForest", dependencies = TRUE)
library(randomForest) 

# install.packages("gbm", dependencies = TRUE)
library(gbm)

# install.packages("textclean", dependencies = TRUE)
library(textclean)

# install.packages("stringr", dependencies = TRUE)
library(stringr)

# install.packages("tm", dependencies = TRUE)
library(tm)

# install.packages("class", dependencies = TRUE)
library(class)

# install.packages("mlogit", dependencies = TRUE)
library(mlogit)

# install.packages("survival", dependencies = TRUE)
library(survival)

# install.packages("dplyr", dependencies = TRUE)
library(dplyr)

#------------------------------------------------------
### Preliminaries

# --- 1. Define the results directory ---
# This will create a "Results" folder inside the project directory
# wherever the user runs the script.
dirRslt <- "Results/"
dir.create(dirRslt, showWarnings = FALSE)


# --- 2. Load datasets using relative paths ---
# This assumes the CSV files are in the SAME folder as this R script.
data00 <- read.csv2(file = "02 22062025 150 responses.csv", stringsAsFactors = FALSE)
data00_questionnaire <- read.csv2(file = "02 22062025 150 responses questionnaire.csv", stringsAsFactors = FALSE)


# --- 3. Initial Data Diagnostics (Good practice to keep) ---
print("Dimensions of the main dataset (data00):")
print(dim(data00))

print("Column names in data00:")
print(colnames(data00))

print(paste("Unique Respondents in data00:", length(unique(data00$Respondent))))
print(paste("Unique Questions in data00:", length(unique(data00$Question))))

print("Structure of key variables:")
str(data00[, c("Respondent", "Question", "Chosen")])

print("Summary of 'Chosen' variable:")
table(data00$Chosen, useNA = "ifany")

#------------------------------------------------------
# Data preparation and cleaning for experiment

# Data Cleaning Step 1: For each respondent and question, check if at least one option was chosen.
# This creates a summary indicating if each specific question was answered by each respondent.
respondent_question_summary <- data00 %>%
  dplyr::group_by(Respondent, Question) %>%
  dplyr::summarise(answered_this_question = any(Chosen), .groups = 'drop')

# Data Cleaning Step 2: For each respondent, count the total number of unique questions they answered.
respondent_completeness <- respondent_question_summary %>%
  dplyr::group_by(Respondent) %>%
  dplyr::summarise(questions_answered = sum(answered_this_question), .groups = 'drop')

# Data Cleaning Step 3: Identify the respondents who answered exactly 18 questions.
complete_respondents <- respondent_completeness %>%
  dplyr::filter(questions_answered == 18) %>%
  dplyr::pull(Respondent) # Extracts the Respondent IDs as a vector

# Data Cleaning Step 4: Filter the original dataframe to keep only the data from complete respondents.
# This overvwrites the 'data00' dataframe.
data00 <- data00 %>%
  dplyr::filter(Respondent %in% complete_respondents)

# Conversion of variable types
data00$Price <- as.numeric(gsub(",", ".", data00$Price))
data00$ReviewValence <- as.numeric(gsub(",", ".", data00$ReviewValence))
data00$ReviewVolume <- as.numeric(gsub(",", "", data00$ReviewVolume))
data00$ReviewVolume_log <- log(data00$ReviewVolume)
data00$Chosen <- as.logical(data00$Chosen)
data00$Product <- as.factor(data00$Product)
data00$NecessityLevel <- as.factor(data00$NecessityLevel)
data00$SearchExperience <- as.factor(data00$SearchExperience)
data00$BaselinePrice <- as.factor(data00$BaselinePrice)
data00$PriceLevel <- as.factor(data00$PriceLevel)

# Set baselines on factors
data00$NecessityLevel <- relevel(data00$NecessityLevel, ref = "Low")
data00$SearchExperience <- relevel(data00$SearchExperience, ref = "Experience")
data00$PriceLevel <- relevel(data00$PriceLevel, ref = "Low")

#------------------------------------------------------
# Data preparation and cleaning for questionnaire

data00_questionnaire <- data00_questionnaire %>%
  rename(
    AgeGroup = Q19,
    ShoppingFrequency = Q20,
    ReviewReading = Q21,
    PriceQualityAttitude = Q22,
    ReviewEffectiveness = Q23)

data00_questionnaire <- data00_questionnaire %>%
  mutate(
    # Convert the 'age_group' column
    AgeGroup = factor(AgeGroup, 
                       levels = c(1, 2, 3, 4, 5), 
                       labels = c("18-24", "25-34", "35-44", "55+", "Prefer not to say")),
    
    # Convert the 'shopping_frequency' column
    ShoppingFrequency = factor(ShoppingFrequency,
                                levels = c(1, 2, 3, 4, 5),
                                labels = c("Multiple times a week", "Once a week", "2-3 times a month", "Once a month", "Rarely/Never")),
    
    # Convert the 'review_reading' column
    ReviewReading = factor(ReviewReading,
                            levels = c(1, 2, 3, 4, 5),
                            labels = c("Always", "Usually", "Sometimes", "Rarely", "Never")),
    
    # Convert the 'price_quality_attitude' column
    PriceQualityAttitude = factor(PriceQualityAttitude,
                                    levels = c(1, 2, 3, 4, 5),
                                    labels = c("Price is much more important", "Price is slightly more important", "Price and quality are equally important", "Quality is slightly more important", "Quality is much more important")),
    
    # Convert the 'review_effectiveness' column
    ReviewEffectiveness = factor(ReviewEffectiveness,
                                  levels = c(1, 2, 3, 4, 5),
                                  labels = c("Not effective at all", "Somewhat ineffective", "Neutral", "Somewhat effective", "Very effective")))

# 1. Use summary() to see the counts for each new label
summary(data00_questionnaire)

# 2. Use str() to check the data structure of each column
str(data00_questionnaire)

# 3. View the data directly to see the text labels
head(data00_questionnaire)

# Use na.omit to remove rows with any NAs
data00_questionnaire <- na.omit(data00_questionnaire)

#------------------------------------------------------
# Initial conditional logit model

# Create unique choice set identifier
data00$choice_set <- paste(data00$Respondent, data00$Question, sep = "-")

# Run conditional logit model with strata
model <- clogit(Chosen ~ Price + ReviewValence + ReviewVolume + strata(choice_set), data = data00)

# View results
summary(model)

#------------------------------------------------------
# Initial conditional logit model with standardized coefficients

# Example for standardizing 
data00$Price_std <- scale(data00$Price)
data00$ReviewValence_std <- scale(data00$ReviewValence)
data00$ReviewVolume_std <- scale(data00$ReviewVolume)

# Run conditional logit model with strata
model_std <- clogit(Chosen ~ Price_std + ReviewValence_std + ReviewVolume_std + strata(choice_set), data = data00) # 

# View results
summary(model_std)

#------------------------------------------------------
# HYPOTHEIS TESTING

# H1: Price will have a negative main effect on purchase intention.
# H2: Review valence will have a positive main effect on purchase intention.
# H3: Review volume will have a positive main effect on purchase intention.
model_H1_H2_H3 <- clogit(Chosen ~ Price + ReviewValence + ReviewVolume + strata(choice_set), data = data00)
summary(model_H1_H2_H3)

stargazer(model_H1_H2_H3, 
          type = "html", 
          title = "Main Effects of Product Cues on Purchase Intention",
          dep.var.labels = "Choice of Product",
          covariate.labels = c("Price", "Review Valence", "Review Volume"),
          out = paste0(dirRslt,"model_H1_H2_H3.doc"))

stargazer(model_H1_H2_H3, model_std,
          type = "html",
          title = "Main Effects of Product Cues on Purchase Intention",
          dep.var.labels = "Choice of Product",
          covariate.labels = c("Price (Unstandardized)", "Review Valence (Unstandardized)", "Review Volume (Unstandardized)",
                               "Price (Standardized)", "Review Valence (Standardized)", "Review Volume (Standardized)"),
          column.labels = c("Unstandardized Model", "Standardized Model"),
          align = TRUE,
          out = paste0(dirRslt,"model_H1_H2_H3 VS standardized.doc"))

# H4: The negative effect of price on purchase intention will be attenuated by higher review valence.
# H5: The positive effect of review valence on purchase intention will be stronger when review volume is high.
model_H4_H5 <- clogit(Chosen ~ Price * ReviewValence + ReviewValence * ReviewVolume_log + strata(choice_set), data = data00)
summary(model_H4_H5)

stargazer(model_H4_H5, 
          type = "html", 
          title = "Interaction Effects Between Product Cues",
          dep.var.labels = "Choice of Product",
          covariate.labels = c("Price", "Review Valence", "Log of Review Volume",
                               "Price * Review Valence",
                               "Review Valence * Log of Review Volume"),
          out = paste0(dirRslt,"model_H4_H5.doc"))

# H6: The positive influence of review valence on purchase intention will be stronger for experience goods than for search goods.
# H7: The negative influence of price on purchase intention will be stronger for search goods than for experience goods.
model_H6_H7 <- clogit(Chosen ~ (Price + ReviewValence + ReviewVolume_log) * SearchExperience + strata(choice_set), data = data00)
summary(model_H6_H7)

stargazer(model_H6_H7,
          type = "html",
          title = "Moderating Effect of Product Type (Search vs. Experience Goods)",
          dep.var.labels = "Choice of Product",
          
          # Labels for all variables, including interactions
          covariate.labels = c("Price", "Review Valence", "Log of Review Volume",
                               "Search Good", "Price * Search Good",
                               "Review Valence * Search Good",
                               "Log of Review Volume * Search Good"),
          
          out = paste0(dirRslt, "model_H6_H7.doc"))

# H8: The negative influence of price on purchase intention will be stronger for high-need goods than for low-need goods.
# H9: The positive influence of review valence and review volume on purchase intention will be stronger for low-need goods than for high-need goods.
model_H8_H9 <- clogit(Chosen ~ (Price + ReviewValence + ReviewVolume_log) * NecessityLevel + strata(choice_set), data = data00)
summary(model_H8_H9)

stargazer(model_H8_H9,
          type = "html",
          title = "Moderating Effect of Necessity Level",
          dep.var.labels = "Choice of Product",
          
          # Labels for all variables, including interactions
          covariate.labels = c("Price", "Review Valence", "Log of Review Volume", "High-Need", "Medium-Need",
                               "Price * High-Need", "Price * Medium-Need",
                               "Review Valence * High-Need", "Review Valence * Medium-Need",
                               "Log of Review Volume * High-Need", "Log of Review Volume * Medium-Need"),
          
          out = paste0(dirRslt, "model_H8_H9.doc"))

# H10: The positive impact of review volume on purchase intention will exhibit diminishing returns. 
# H11: The positive impact of review valence on purchase intention will exhibit diminishing returns.

# Option 1: 16-level factor for ReviewValence
data00$ReviewValence_factor <- as.factor(data00$ReviewValence)
model_H10_H11 <- clogit(Chosen ~ Price + ReviewValence_factor + ReviewVolume_log + strata(choice_set), data = data00)
summary(model_H10_H11)

stargazer(model_H10_H11,
          type = "html",
          title = "Analysis of Non-Linear Effects (Diminishing Returns)",
          dep.var.labels = "Choice of Product",
          covariate.labels = c("Price",
                               "Rating: 3.0 Stars", "Rating: 3.1 Stars", 
                               "Rating: 3.2 Stars", "Rating: 3.3 Stars",
                               "Rating: 3.4 Stars", "Rating: 3.5 Stars",
                               "Rating: 3.6 Stars", "Rating: 3.7 Stars",
                               "Rating: 3.8 Stars", "Rating: 3.9 Stars",
                               "Rating: 4.0 Stars", "Rating: 4.1 Stars",
                               "Rating: 4.3 Stars", "Rating: 4.4 Stars",
                               "Rating: 4.5 Stars", "Rating: 4.6 Stars",
                               "Log of Review Volume"),
          single.row = TRUE,
          out = paste0(dirRslt, "model_H10_H11.doc"))

# Option 2: Create Three Groups (Binning)
# Create the new 3-level factor
data00 <- data00 %>%
  mutate(
    RatingGroup = case_when(
      ReviewValence <= 3.5 ~ "Low (3.0-3.5)",
      ReviewValence <= 4.0 ~ "Medium (3.6-4.0)",
      TRUE                ~ "High (4.1-4.6)"))

# Convert to factor and set the baseline
data00$RatingGroup <- as.factor(data00$RatingGroup)
data00$RatingGroup <- relevel(data00$RatingGroup, ref = "Low (3.0-3.5)")

# Build the model
model_H10_H11_grouped <- clogit(Chosen ~ Price + RatingGroup + ReviewVolume_log + strata(choice_set), 
                        data = data00)

summary(model_H10_H11_grouped)

stargazer(model_H10_H11_grouped,
          type = "html",
          title = "Analysis of Non-Linear Effects (Diminishing Returns)",
          covariate.labels = c("Price",
                               "Rating Group: Medium (3.6-4.0)",
                               "Rating Group: High (4.1-4.6)",
                               "Log of Review Volume"),
          single.row = TRUE,
          out = paste0(dirRslt, "model_H10_H11_grouped.doc"))

#------------------------------------------------------
# MERGING EXPERIMENT AND QUESTIONNAIRE DATASETS

data00_merged <- left_join(data00, data00_questionnaire, by = "Respondent")

# Check the first few rows to ensure the new columns (e.g., PriceQualityAttitude) are there
head(data00_merged)

#------------------------------------------------------
# [ROBUSTNESS CHECK] Split-half validation

# Get a vector of all unique respondent IDs
all_respondents <- unique(data00$Respondent)

# Check how many unique respondents you have
num_respondents <- length(all_respondents)
print(paste("Total number of unique respondents:", num_respondents))

# Set a seed so the random split is the same every time you run the code
set.seed(123) 

# Randomly sample half of the respondent IDs for the first group
respondents_half1 <- sample(all_respondents, size = round(num_respondents / 2))

# The second group will be all the respondents NOT in the first group
respondents_half2 <- all_respondents[!all_respondents %in% respondents_half1]

# Check the sizes of your two groups
print(paste("Number of respondents in Half 1:", length(respondents_half1)))
print(paste("Number of respondents in Half 2:", length(respondents_half2)))

# Create the first dataset using respondents from the first half
data00_half1 <- data00 %>%
  filter(Respondent %in% respondents_half1)

# Create the second dataset using respondents from the second half
data00_half2 <- data00 %>%
  filter(Respondent %in% respondents_half2)

# --- Run model on the first half ---
model_H1_H2_H3_half1 <- clogit(Chosen ~ Price + ReviewValence + ReviewVolume + strata(choice_set), 
                      data = data00_half1)

# --- Run model on the second half ---
model_H1_H2_H3_half2 <- clogit(Chosen ~ Price + ReviewValence + ReviewVolume + strata(choice_set), 
                      data = data00_half2)

# View the summaries to compare them
summary(model_H1_H2_H3_half1)
summary(model_H1_H2_H3_half2)

stargazer(model_H1_H2_H3_half1, model_H1_H2_H3_half2,
          type = "html",
          title = "Table B1: Split-Half Validation for Main Effects Model",
          dep.var.labels = "Choice of Product",
          covariate.labels = c("Price", "Review Valence", "Review Volume"),
          column.labels = c("Sample Half 1", "Sample Half 2"),
          out = paste0(dirRslt, "appendix_b1_split_half.doc")
)

#------------------------------------------------------
# [ROBUSTNESS CHECK] Models with removed products

# 1. Create a dataset excluding "Vacuum"
data00_no_Vacuum <- data00 %>%
  filter(Product != "Vacuum")

# 2. Create a dataset excluding "Food processor"
data00_no_Food_processor <- data00 %>%
  filter(Product != "Food processor")

# 3. Create a dataset excluding "Bluetooth speaker"
data00_no_Bluetooth_speaker <- data00 %>%
  filter(Product != "Bluetooth speaker")

# Model 1: Run on the data without "Vacuum"
model_no_Vacuum <- clogit(Chosen ~ Price + ReviewValence + ReviewVolume + strata(choice_set), 
                          data = data00_no_Vacuum)

# Model 2: Run on the data without "Food processor"
model_no_Food_processor <- clogit(Chosen ~ Price + ReviewValence + ReviewVolume + strata(choice_set), 
                                  data = data00_no_Food_processor)

# Model 3: Run on the data without "Bluetooth speaker"
model_no_Bluetooth_speaker <- clogit(Chosen ~ Price + ReviewValence + ReviewVolume + strata(choice_set), 
                                     data = data00_no_Bluetooth_speaker)

# View each summary individually
summary(model_no_Vacuum)
summary(model_no_Food_processor)
summary(model_no_Bluetooth_speaker)

stargazer(model_no_Vacuum, model_no_Food_processor, model_no_Bluetooth_speaker,
          type = "html",
          title = "Table B2: Leave-One-Out Validation for Main Effects Model",
          dep.var.labels = "Choice of Product",
          covariate.labels = c("Price", "Review Valence", "Review Volume"),
          
          # Use column.labels for the three remaining models
          column.labels = c("No Vacuum", "No Food Processor", "No Bluetooth Speaker"),
          
          # This is the key fix: omit the stats that cause the error
          omit.stat = c("rsq", "max.rsq", "ll"),
          
          out = paste0(dirRslt, "appendix_b2_leave_one_out.doc")
)

#------------------------------------------------------
# [ROBUSTNESS CHECK] Mixed Logit Model

# Convert the data into the special mlogit format
# We need to tell the function the names of the key columns.
data00_mlogit <- mlogit.data(
  data = data00,
  choice = "Chosen",             # The column that indicates the choice (TRUE/FALSE)
  shape = "long",                # Your data is already in a "long" format
  alt.var = "Options",             # The column that identifies the alternatives (e.g., "Option A")
  chid.var = "choice_set"        # The column that identifies the choice task
)

# You can view the first few rows of this new object to see the format
# It will have a new 'chid' and 'alt' column structure.
head(data00_mlogit)

# We specify which coefficients should be random using the `rpar` argument.
# 'n' stands for a normal distribution, which is a standard choice.
# This model may take a few moments to run as it's computationally intensive.
model_mixed_logit <- mlogit(
  Chosen ~ Price + ReviewValence + ReviewVolume, 
  data = data00_mlogit,
  rpar = c(Price = 'n', ReviewValence = 'n', ReviewVolume = 'n') # Make all three parameters random
)

# View the summary of the results
summary(model_mixed_logit)

mixed_logit_summary <- capture.output(summary(model_mixed_logit))

# Save the captured summary to a text file
writeLines(mixed_logit_summary, con = paste0(dirRslt, "appendix_b3_mixed_logit_summary.txt"))

#------------------------------------------------------
# [ROBUSTNESS CHECK] Model with PriceQualityAttitude (Q22) as moderator

# Create the moderator variable
data00_merged <- data00_merged %>%
  mutate(
    # Use case_when for clear, readable logic
    PriceSensitiveGroup = case_when(
      PriceQualityAttitude == "Price is much more important" | PriceQualityAttitude == "Price is slightly more important" ~ "PriceSensitive",
      TRUE ~ "Other" # TRUE ~ acts as an else condition, capturing all other responses
    )
  )

# Convert this new variable to a factor and set "Other" as the reference level
# This is crucial for interpreting the model output correctly.
data00_merged$PriceSensitiveGroup <- as.factor(data00_merged$PriceSensitiveGroup)
data00_merged$PriceSensitiveGroup <- relevel(data00_merged$PriceSensitiveGroup, ref = "Other")

# Check the new variable to make sure it worked
# This will show you how many choice observations fall into each group.
table(data00_merged$PriceSensitiveGroup)

# --- Build the interaction model ---
# We control for the main effects of ReviewValence and ReviewVolume_log as well.
model_PriceQualityAttitude <- clogit(
  Chosen ~ Price * PriceSensitiveGroup + ReviewValence + ReviewVolume_log + strata(choice_set),
  data = data00_merged
)

# View the results
summary(model_PriceQualityAttitude)

stargazer(model_PriceQualityAttitude,
          type = "html",
          title = "Moderating Effect of Price Sensitivity Attitude",
          dep.var.labels = "Choice of Product",
          
          # Provide clear names for the variables in the model
          covariate.labels = c("Price", "Price Sensitive Group",
                               "Review Valence", 
                               "Log of Review Volume",
                               "Price * Price Sensitive Group"),
          out = paste0(dirRslt, "model_PriceQualityAttitude.doc"))

#------------------------------------------------------
# [ROBUSTNESS CHECK] Model with AgeGroup (Q19) as a control variable

# Set "25-34" as the reference level for the factor
data00_merged$AgeGroup <- relevel(data00_merged$AgeGroup, ref = "25-34")

# We should also filter out the "Prefer not to say" category for this analysis
# as it doesn't represent a specific age group.
data00_merged_filtered_age <- data00_merged %>%
  filter(AgeGroup != "Prefer not to say")

# This model includes the original H4/H5 interactions, PLUS interactions
# that control for the moderating effect of AgeGroup on the main attributes.
model_AgeGroup <- clogit(
  Chosen ~ 
    # Original interactions for H4 and H5
    Price * ReviewValence + ReviewValence * ReviewVolume_log + 
    
    # New control interactions for AgeGroup
    Price:AgeGroup + ReviewValence:AgeGroup + ReviewVolume_log:AgeGroup +
    
    # Strata for the choice sets
    strata(choice_set), 
  
  data = data00_merged_filtered_age
)

# View the results
summary(model_AgeGroup)

# Compare this model with the one built for H4 and H5
stargazer(model_H4_H5, model_AgeGroup, 
          type = "text", # Use "html" or "latex" for exporting
          title = "Comparison of Models: Base vs. Age-Controlled",
          dep.var.labels = "Choice of Product",
          covariate.labels = c("Price", "Review Valence", "Log of Review Volume", 
                               "Price * Review Valence", 
                               "Review Valence * Log of Review Volume",
                               # Add labels for your new age-related interactions here
                               "Price * Age: 18-24",
                               "Price * Age: 35-44", 
                               # ... continue for all other age interactions ...
                               "Valence * Age: 18-24"
                               # ... etc ...
          ),
          out = paste0(dirRslt,"comparison model_H4_H5 controlled by AgeGroup.doc")) # Optional: saves the table to a file

#------------------------------------------------------
# [ROBUSTNESS CHECK] Model with ReviewReading (Q21) as moderator

# --- Create the moderator variable for Q21 ---
data00_merged <- data00_merged %>%
  mutate(
    ReviewReaderGroup = case_when(
      ReviewReading == "Always" ~ "AlwaysReads",
      TRUE ~ "Other" # Everyone else
    )
  )

# Convert to a factor and set "Other" as the baseline for comparison
data00_merged$ReviewReaderGroup <- as.factor(data00_merged$ReviewReaderGroup)
data00_merged$ReviewReaderGroup <- relevel(data00_merged$ReviewReaderGroup, ref = "Other")

# Check the new variable to see the group sizes
table(data00_merged$ReviewReaderGroup)

# --- Build the interaction model ---
model_ReviewReading <- clogit(
  Chosen ~ (ReviewValence + ReviewVolume_log) * ReviewReaderGroup + Price + strata(choice_set),
  data = data00_merged
)

# View the results
summary(model_ReviewReading)

stargazer(model_ReviewReading,
          type = "html",
          title = "Moderating Effect of Review Reading Frequency",
          dep.var.labels = "Choice of Product",
          
          # Provide clear names for the variables in the model, in order
          covariate.labels = c("Review Valence",
                               "Log of Review Volume",
                               "Always Reads Group", "Price",
                               "Review Valence * Always Reads Group",
                               "Log of Review Volume * Always Reads Group"),
          
          out = paste0(dirRslt, "model_ReviewReading_interaction.doc"))

#------------------------------------------------------
# [ROBUSTNESS CHECK] Model with ReviewEffectiveness (Q23) as moderator

# --- Create the moderator variable for Q21 ---
data00_merged <- data00_merged %>%
  mutate(
    ReviewTrustGroup = case_when(
      ReviewEffectiveness == "Very effective" ~ "HighTrust",
      TRUE ~ "Other" # Everyone else
    )
  )

# Convert to a factor and set "Other" as the baseline for comparison
data00_merged$ReviewTrustGroup <- as.factor(data00_merged$ReviewTrustGroup)
data00_merged$ReviewTrustGroup <- relevel(data00_merged$ReviewTrustGroup, ref = "Other")

# Check the new variable to see the group sizes
table(data00_merged$ReviewTrustGroup)

# --- Build the interaction model ---
model_ReviewEffectiveness <- clogit(
  Chosen ~ (ReviewValence + ReviewVolume_log) * ReviewTrustGroup + Price + strata(choice_set),
  data = data00_merged
)

# View the results
summary(model_ReviewEffectiveness)

stargazer(model_ReviewEffectiveness,
          type = "html",
          title = "Moderating Effect of Perceived Review Effectiveness",
          dep.var.labels = "Choice of Product",
          
          # Provide clear names for the variables in the model, in order
          covariate.labels = c("Review Valence",
                               "Log of Review Volume", "High Trust Group",
                               "Price",
                               "Review Valence * High Trust Group",
                               "Log of Review Volume * High Trust Group"),
          
          out = paste0(dirRslt, "model_ReviewEffectiveness_interaction.doc")
)

#------------------------------------------------------
# [MULTICOLLINEARITY] Correlation Matrix

# Select only the numeric predictor variables from your dataset
numeric_predictors <- data00 %>%
  select(Price, ReviewValence, ReviewVolume, ReviewVolume_log)

# Calculate the correlation matrix
correlation_matrix <- cor(numeric_predictors)

# Print the matrix, rounding to 2 decimal places for clarity
print(round(correlation_matrix, 2))

#------------------------------------------------------
# [MULTICOLLINEARITY] Variance Inflation Factor (VIF)

# --- Test the main effects model (model_H1_H2_H3) ---

# 1. Create a dummy linear model with the same predictors
# We use 'Price' as a placeholder outcome, but any numeric variable would work.
dummy_lm_main <- lm(Price ~ ReviewValence + ReviewVolume, data = data00)

# 2. Calculate the VIF scores on this dummy model
vif(dummy_lm_main)


# --- Test an interaction model (e.g., model_H4_H5) ---

# 1. Create a dummy linear model that includes the interaction term
dummy_lm_interaction <- lm(Price ~ ReviewValence * ReviewVolume_log, data = data00)

# 2. Calculate the VIF scores
vif(dummy_lm_interaction)

# --- Correctly Testing VIF for the Interaction Model ---

# 1. Mean-center the predictor variables
# This creates new columns where each value is subtracted from the mean of its column
data00_centered <- data00 %>%
  mutate(
    ReviewValence_c = ReviewValence - mean(ReviewValence),
    ReviewVolume_log_c = ReviewVolume_log - mean(ReviewVolume_log)
  )

# 2. Create the dummy linear model using the CENTERED variables
dummy_lm_interaction_centered <- lm(Price ~ ReviewValence_c * ReviewVolume_log_c, data = data00_centered)

# 3. Calculate the VIF on this corrected model
vif(dummy_lm_interaction_centered)

# Create a text file to save all VIF results
vif_file_path <- paste0(dirRslt, "appendix_b4_vif_results.txt")

# Capture and save the VIF for the main effects model
vif_main <- capture.output(vif(dummy_lm_main))
writeLines("--- VIF for Main Effects Model (H1, H2, H3) ---", con = vif_file_path)
write(vif_main, file = vif_file_path, append = TRUE)
write("\n", file = vif_file_path, append = TRUE) # Add a space

# Capture and save the VIF for the centered interaction model
vif_interaction <- capture.output(vif(dummy_lm_interaction_centered))
# FIXED: Changed writeLines() to write() to correctly use the 'file' and 'append' arguments.
write("--- VIF for Interaction Model (H4, H5) with Centered Variables ---", file = vif_file_path, append = TRUE)
write(vif_interaction, file = vif_file_path, append = TRUE)

#------------------------------------------------------
# DESCRIPTIVE STATISTICS OF QUESTIONNAIRE

summary(data00_questionnaire)

# --- Frequency Counts ---
table(data00_questionnaire$AgeGroup)
table(data00_questionnaire$ShoppingFrequency)
table(data00_questionnaire$ReviewReading)
table(data00_questionnaire$PriceQualityAttitude)
table(data00_questionnaire$ReviewEffectiveness)

# --- Proportions/Percentages ---
# The prop.table() function converts a frequency table to proportions.
# Multiply by 100 to get percentages.
prop.table(table(data00_questionnaire$AgeGroup)) * 100

# --- Bar Chart for Age Group ---
plot_age_group <- ggplot(data00_questionnaire, aes(x = AgeGroup)) +
  geom_bar(fill = "steelblue") +
  labs(title = "Distribution of Respondent Age Groups", x = "Age Group", y = "Count") +
  theme_minimal()
ggsave(
  filename = paste0(dirRslt, "chart_age_group.png"), 
  plot = plot_age_group,
  width = 8, 
  height = 5, 
  dpi = 300 # Use 300 dpi for high-quality printing
)

# --- Bar Chart for Shopping Frequency ---
plot_shopping_frequency <- ggplot(data00_questionnaire, aes(x = ShoppingFrequency)) +
  geom_bar(fill = "#FF9999") +
  labs(title = "Frequency of Online Shopping", x = "Shopping Frequency", y = "Count") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) # Rotate x-axis labels for readability
ggsave(
  filename = paste0(dirRslt, "chart_shopping_frequency.png"),
  plot = plot_shopping_frequency,
  width = 8, height = 6, dpi = 300 # A bit taller to accommodate rotated labels
)

# --- Bar Chart for Review Reading Habits ---
plot_review_reading <- ggplot(data00_questionnaire, aes(x = ReviewReading)) +
  geom_bar(fill = "darkgreen") +
  labs(title = "Frequency of Reading Reviews Before Purchase", x = "Review Reading Frequency", y = "Count") +
  theme_minimal()
ggsave(
  filename = paste0(dirRslt, "chart_review_reading.png"),
  plot = plot_review_reading,
  width = 8, height = 5, dpi = 300
)

# --- Bar Chart for Price vs. Quality Attitude ---
plot_price_quality <- ggplot(data00_questionnaire, aes(x = PriceQualityAttitude)) +
  geom_bar(fill = "purple") +
  labs(title = "Stated Importance of Price vs. Quality", x = "Attitude", y = "Count") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) # Rotate labels
ggsave(
  filename = paste0(dirRslt, "chart_price_quality.png"),
  plot = plot_price_quality,
  width = 8, height = 6, dpi = 300
)

# --- Bar Chart for Belief in Review Effectiveness ---
plot_review_effectiveness <- ggplot(data00_questionnaire, aes(x = ReviewEffectiveness)) +
  geom_bar(fill = "orange") +
  labs(title = "Perceived Effectiveness of Customer Reviews", x = "Perceived Effectiveness", y = "Count") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) # Rotate labels
ggsave(
  filename = paste0(dirRslt, "chart_review_effectiveness.png"),
  plot = plot_review_effectiveness,
  width = 8, height = 6, dpi = 300
)

#------------------------------------------------------
# DESCRIPTIVE STATISTICS OF EXPERIMENT

# Select only the key numeric experimental variables from your data00 dataframe
experimental_vars <- data00 %>%
  select(Price, ReviewValence, ReviewVolume)

# --- Define the output file path ---
# This assumes 'dirRslt' is already defined
output_file <- paste0(dirRslt, "table_descriptive_stats_experiment.doc")


# --- Generate the descriptive statistics table ---
stargazer(experimental_vars, # Use the dataframe of variables here
          type = "html",
          title = "Descriptive Statistics of Experimental Attributes",
          
          # Provide clear names for the variables
          covariate.labels = c("Price (€)", "Review Valence (Star Rating)", "Review Volume"),
          
          # Optional: Specify which stats you want to see. This is a good academic selection.
          summary.stat = c("n", "mean", "sd", "min", "max"),
          
          # Save the table to your results folder
          out = output_file
)
