# IDS Final Lab Exam - Bank Marketing Dataset
# Topic: Statistical Analysis of Bank Customer Behavior

# Step 1: Import CSV dataset
bank <- read.csv("bank-full.csv", sep = ";", header = TRUE)

print("1. Dataset Information")
print(head(bank))
print(dim(bank))
str(bank)

# Convert selected categorical columns to factors
bank$job <- factor(bank$job)
bank$housing <- factor(bank$housing)
bank$education <- factor(bank$education)
bank$y <- factor(bank$y)

# Step 2: Pearson Correlation (Numerical vs Numerical)
# Find the linear relationship between age and account balance
print("2. Pearson Correlation: Age vs Balance")
pearson <- cor(bank$age, bank$balance, method = "pearson")
print(pearson)

# Step 3: ANOVA (Numerical vs Categorical)
# Compare the mean account balance among different job groups
print("3. ANOVA: Balance vs Job")
anova_result <- aov(balance ~ job, data = bank)
print(summary(anova_result))

# Step 4: Chi-square (Categorical vs Categorical)
# Check the association between housing loan and deposit subscription
print("4. Chi-square: Housing Loan vs Deposit Subscription")
chi_table <- table(bank$housing, bank$y)
print(chi_table)
chi_result <- chisq.test(chi_table, correct = FALSE)
print(chi_result)

# Step 5: Mutual Information (Categorical vs Categorical)
# Measure how much education tells us about deposit subscription
print("5. Mutual Information: Education vs Deposit Subscription")
mi_table <- table(bank$education, bank$y)
print(mi_table)

# Convert counts into joint and marginal probabilities
p_xy <- prop.table(mi_table)
p_x <- rowSums(p_xy)
p_y <- colSums(p_xy)
p_independent <- outer(p_x, p_y)

# MI = sum of P(x,y) * log(P(x,y) / (P(x)*P(y)))
# Use only positive joint probabilities to avoid log(0)
valid <- p_xy > 0
mi_result <- sum(p_xy[valid] * log(p_xy[valid] / p_independent[valid]))
print(mi_result)  # Unit: nats (natural logarithm)

print("All four statistical methods completed.")
