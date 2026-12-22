project_name <- "Employee Performance Analysis"
current_year <- 2026
is_active <- TRUE

print(paste("Starting:", project_name, "-", current_year))

emp_id <- 101:110
emp_names <- c("Alice", "Bob", "Charlie", "Diana", "Ethan", 
               "Fiona", "George", "Hannah", "Ian", "Julia")
departments <- c("Sales", "IT", "HR", "Sales", "IT", 
                 "Marketing", "Sales", "HR", "IT", "Marketing")
salaries <- c(55000, 72000, 48000, 61000, 85000, 
              52000, 59000, NA, 78000, 54000)
years_exp <- c(2, 5, 1, 4, 8, 2, 3, 2, 6, 3)

emp_data <- data.frame(
  ID = emp_id,
  Name = emp_names,
  Department = departments,
  Salary = salaries,
  Experience = years_exp,
  stringsAsFactors = FALSE
)

View(emp_data)
head(emp_data, 5)
str(emp_data)
summary(emp_data)

sum(is.na(emp_data$Salary)) 

median_sal <- median(emp_data$Salary, na.rm = TRUE)
emp_data$Salary[is.na(emp_data$Salary)] <- median_sal

emp_data$Bonus <- emp_data$Salary * 0.10
emp_data$Total_Comp <- emp_data$Salary + emp_data$Bonus

it_team <- subset(emp_data, Department == "IT")
high_earners <- emp_data[emp_data$Salary > 60000, ]

emp_data <- emp_data[order(-emp_data$Salary), ]

emp_data$Level <- NA

for (i in 1:nrow(emp_data)) {
  if (emp_data$Experience[i] >= 5) {
    emp_data$Level[i] <- "Senior"
  } else if (emp_data$Experience[i] >= 3) {
    emp_data$Level[i] <- "Mid-Level"
  } else {
    emp_data$Level[i] <- "Junior"
  }
}

calculate_net_pay <- function(gross_pay, tax_rate = 0.20) {
  net <- gross_pay * (1 - tax_rate)
  return(net)
}

emp_data$Net_Pay <- calculate_net_pay(emp_data$Total_Comp)

avg_salary_dept <- aggregate(Salary ~ Department, data = emp_data, FUN = mean)
print(avg_salary_dept)

correlation <- cor(emp_data$Experience, emp_data$Salary)
print(paste("Correlation between Experience and Salary:", round(correlation, 2)))

salary_model <- lm(Salary ~ Experience, data = emp_data)
summary(salary_model)

par(mfrow = c(1, 2))

barplot(
  avg_salary_dept$Salary,
  names.arg = avg_salary_dept$Department,
  col = c("steelblue", "coral", "seagreen", "goldenrod"),
  main = "Avg Salary by Dept",
  xlab = "Department",
  ylab = "Salary ($)",
  ylim = c(0, 90000)
)

plot(
  emp_data$Experience, 
  emp_data$Salary,
  pch = 19,
  col = "darkblue",
  main = "Experience vs. Salary",
  xlab = "Years of Experience",
  ylab = "Salary ($)"
)
abline(salary_model, col = "red", lwd = 2)

par(mfrow = c(1, 1))

write.csv(emp_data, "cleaned_employee_data.csv", row.names = FALSE)

print("Script execution complete!")
