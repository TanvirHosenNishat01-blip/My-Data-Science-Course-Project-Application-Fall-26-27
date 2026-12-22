raw_df <- read.csv("C:/Users/shekh/Downloads/archive/loan_approval_dataset.csv", stringsAsFactors = FALSE)
names(raw_df) <- trimws(names(raw_df))

raw_df$education <- trimws(raw_df$education)
raw_df$self_employed <- trimws(raw_df$self_employed)
raw_df$loan_status <- trimws(raw_df$loan_status)

raw_df$income_annum[c(10, 25, 45, 120, 250, 500, 800, 1100, 1500, 2000)] <- NA
raw_df$cibil_score[c(15, 30, 85, 210, 430, 750, 950)] <- NA
raw_df$residential_assets_value[c(5, 50, 100, 300, 600)] <- NA

dups <- raw_df[c(2, 12, 22, 32, 42), ]
final_modified_df <- rbind(raw_df, dups)

write.csv(final_modified_df, "loan_approval_project_dataset.csv", row.names = FALSE)



df <- read.csv("loan_approval_project_dataset.csv", stringsAsFactors = FALSE)
dim(df)
colSums(is.na(df))
sum(duplicated(df))


#Task 1

df <- read.csv("loan_approval_project_dataset.csv", stringsAsFactors = FALSE)

dim(df)

str(df)

head(df, 5)

tail(df, 5)

summary(df)

table(df$loan_status)

prop.table(table(df$loan_status)) * 100


#Task 2

colSums(is.na(df))

which(is.na(df$income_annum))
which(is.na(df$cibil_score))
which(is.na(df$residential_assets_value))

df_discarded <- na.omit(df)
dim(df_discarded)
colSums(is.na(df_discarded))

df_imputed <- df

mean_income <- mean(df_imputed$income_annum, na.rm = TRUE)
df_imputed$income_annum[is.na(df_imputed$income_annum)] <- mean_income

median_cibil <- median(df_imputed$cibil_score, na.rm = TRUE)
df_imputed$cibil_score[is.na(df_imputed$cibil_score)] <- median_cibil

median_res_assets <- median(df_imputed$residential_assets_value, na.rm = TRUE)
df_imputed$residential_assets_value[is.na(df_imputed$residential_assets_value)] <- median_res_assets

colSums(is.na(df_imputed))
dim(df_imputed)



#Task 3

q1_comm <- quantile(df_imputed$commercial_assets_value, 0.25)
q3_comm <- quantile(df_imputed$commercial_assets_value, 0.75)
iqr_comm <- q3_comm - q1_comm

lower_comm <- q1_comm - 1.5 * iqr_comm
upper_comm <- q3_comm + 1.5 * iqr_comm

q1_comm
q3_comm
iqr_comm
lower_comm
upper_comm

outliers_comm <- df_imputed$commercial_assets_value[df_imputed$commercial_assets_value < lower_comm | df_imputed$commercial_assets_value > upper_comm]
length(outliers_comm)
head(outliers_comm, 10)

df_trimmed <- df_imputed[df_imputed$commercial_assets_value >= lower_comm & df_imputed$commercial_assets_value <= upper_comm, ]
dim(df_trimmed)

df_capped <- df_imputed
df_capped$commercial_assets_value[df_capped$commercial_assets_value > upper_comm] <- upper_comm
df_capped$commercial_assets_value[df_capped$commercial_assets_value < lower_comm] <- lower_comm

summary(df_imputed$commercial_assets_value)
summary(df_capped$commercial_assets_value)


#Task 4: Attribute Conversion

df_capped$cibil_category <- cut(df_capped$cibil_score, 
                                breaks = c(-Inf, 599, 749, Inf), 
                                labels = c("Poor", "Good", "Excellent"))

table(df_capped$cibil_category)
class(df_capped$cibil_category)

df_capped$education_num <- ifelse(df_capped$education == "Graduate", 1, 0)

table(df_capped$education_num)
class(df_capped$education_num)

df_capped$loan_status_num <- ifelse(df_capped$loan_status == "Approved", 1, 0)

table(df_capped$loan_status_num)
class(df_capped$loan_status_num)

head(df_capped[, c("cibil_score", "cibil_category", "education", "education_num", "loan_status", "loan_status_num")], 6)


#Task 5 

min_income <- min(df_capped$income_annum)
max_income <- max(df_capped$income_annum)

min_income
max_income

df_capped$income_norm <- (df_capped$income_annum - min_income) / (max_income - min_income)

summary(df_capped$income_annum)
summary(df_capped$income_norm)

head(df_capped[, c("loan_id", "income_annum", "income_norm")], 6)

df_capped$education_num <- ifelse(df_capped$education == "Graduate", 1, 0)
table(df_capped$education_num)
class(df_capped$education_num)

df_capped$loan_status_num <- ifelse(df_capped$loan_status == "Approved", 1, 0)
table(df_capped$loan_status_num)
class(df_capped$loan_status_num)

head(df_capped[, c("cibil_score", "cibil_category", "education", "education_num", "loan_status", "loan_status_num")], 6)



# Task 6: Detecting and Removing Duplicate Rows

duplicate_count <- sum(duplicated(df_capped))

duplicate_count

df_no_duplicates <- df_capped[!duplicated(df_capped), ]

dim(df_no_duplicates)

sum(duplicated(df_no_duplicates))


# Task 7: Applying Filtering Methods

approved_loans <- subset(df_no_duplicates, loan_status == "Approved")

dim(approved_loans)

high_cibil <- subset(df_no_duplicates, cibil_score >= 750)

dim(high_cibil)

approved_high_cibil <- subset(df_no_duplicates, 
                              loan_status == "Approved" & cibil_score >= 750)

dim(approved_high_cibil)

head(approved_high_cibil)



# Task 8: Detecting and Handling Invalid Data

numeric_columns <- sapply(df_no_duplicates, is.numeric)

invalid_counts <- sapply(df_no_duplicates[, numeric_columns], 
                         function(x) sum(x < 0, na.rm = TRUE))

invalid_counts

median_residential <- median(
  df_no_duplicates$residential_assets_value[
    df_no_duplicates$residential_assets_value >= 0
  ], na.rm = TRUE
)

df_clean <- df_no_duplicates

df_clean$residential_assets_value[
  df_clean$residential_assets_value < 0
] <- median_residential

remaining_invalid <- sapply(df_clean[, numeric_columns],
                            function(x) sum(x < 0, na.rm = TRUE))

remaining_invalid

summary(df_clean$residential_assets_value)


#Task 9: Applying Feature Engineering
df_featured <- df_clean

df_featured$total_assets <- df_featured$residential_assets_value +
  df_featured$commercial_assets_value +
  df_featured$luxury_assets_value +
  df_featured$bank_asset_value

summary(df_featured$total_assets)

head(df_featured[, c("residential_assets_value",
                     "commercial_assets_value",
                     "luxury_assets_value",
                     "bank_asset_value",
                     "total_assets")])


#Task 10: Comparing Class Distribution Before and After Dataset Balancing

set.seed(123)

before_balancing <- table(df_featured$loan_status)
before_balancing

approved <- subset(df_featured, loan_status == "Approved")
rejected <- subset(df_featured, loan_status == "Rejected")

approved_under <- approved[
  sample(seq_len(nrow(approved)), nrow(rejected)), ]

df_under <- rbind(approved_under, rejected)

under_distribution <- table(df_under$loan_status)
under_distribution

rejected_over <- rejected[
  sample(seq_len(nrow(rejected)), nrow(approved), replace = TRUE), ]

df_over <- rbind(approved, rejected_over)

over_distribution <- table(df_over$loan_status)
over_distribution

before_percentage <- prop.table(before_balancing) * 100
under_percentage <- prop.table(under_distribution) * 100
over_percentage <- prop.table(over_distribution) * 100

before_percentage
under_percentage
over_percentage


#Task 11: Splitting the Dataset into Training and Testing Sets

set.seed(123)

train_index <- sample(seq_len(nrow(df_featured)),
                      size = floor(0.80 * nrow(df_featured)))

train_data <- df_featured[train_index, ]
test_data <- df_featured[-train_index, ]

approved_train <- subset(train_data, loan_status == "Approved")
rejected_train <- subset(train_data, loan_status == "Rejected")

rejected_train_over <- rejected_train[
  sample(seq_len(nrow(rejected_train)),
         nrow(approved_train),
         replace = TRUE), ]

train_data <- rbind(approved_train, rejected_train_over)

dim(train_data)
dim(test_data)

prop.table(table(train_data$loan_status)) * 100
prop.table(table(test_data$loan_status)) * 100


#Task 12: Comparing Mean and Median Imputation Methods

income_original <- df$income_annum

mean_income <- mean(income_original, na.rm = TRUE)
median_income <- median(income_original, na.rm = TRUE)

income_mean_imputed <- income_original
income_mean_imputed[is.na(income_mean_imputed)] <- mean_income

income_median_imputed <- income_original
income_median_imputed[is.na(income_median_imputed)] <- median_income

sum(is.na(income_original))

mean_income
median_income

sd(income_original, na.rm = TRUE)
sd(income_mean_imputed)
sd(income_median_imputed)

summary(income_original)
summary(income_mean_imputed)
summary(income_median_imputed)


#Task 13: Calculating Descriptive Statistics by Target Class

numeric_vars <- c("no_of_dependents",
                  "income_annum",
                  "loan_amount",
                  "loan_term",
                  "cibil_score",
                  "residential_assets_value",
                  "commercial_assets_value",
                  "luxury_assets_value",
                  "bank_asset_value",
                  "total_assets")

mean_by_class <- aggregate(df_featured[, numeric_vars],
                           by = list(loan_status = df_featured$loan_status),
                           FUN = mean)

median_by_class <- aggregate(df_featured[, numeric_vars],
                             by = list(loan_status = df_featured$loan_status),
                             FUN = median)

sd_by_class <- aggregate(df_featured[, numeric_vars],
                         by = list(loan_status = df_featured$loan_status),
                         FUN = sd)

mean_by_class
median_by_class
sd_by_class


#Task 14: Comparing Average Values Across Two Categories

average_income <- aggregate(income_annum ~ self_employed,
                            data = df_featured,
                            FUN = mean)

average_income


#Task 15: Comparing Variability Across Different Categories

variability <- aggregate(loan_amount ~ self_employed,
                         data = df_featured,
                         FUN = function(x) sd(x))

variability$variance <- aggregate(loan_amount ~ self_employed,
                                  data = df_featured,
                                  FUN = var)$loan_amount

variability$iqr <- aggregate(loan_amount ~ self_employed,
                             data = df_featured,
                             FUN = IQR)$loan_amount

variability$range <- aggregate(loan_amount ~ self_employed,
                               data = df_featured,
                               FUN = function(x) diff(range(x)))$loan_amount

variability