
# 1. SETUP ENVIRONMENT & LOAD LIBRARIES
# ------------------------------------------------------------------------------
# Clear existing workspace memory to start fresh
rm(list = ls())

# Set random seed for reproducible synthetic data generation
set.seed(42)

# ==============================================================================
# 2. GENERATE SYNTHETIC DATASET
# ==============================================================================
# Define categories for income and expenses
income_sources <- c("Salary", "Freelance", "Investment", "Gift")
expense_categories <- c("Rent", "Groceries", "Utilities", "Entertainment", "Transport", "Healthcare")

# Generate 150 random transaction records spanning 3 months
n_records <- 150

transaction_dates <- seq(as.Date("2026-01-01"), as.Date("2026-03-31"), by = "day")
sampled_dates <- sample(transaction_dates, n_records, replace = TRUE)

# Determine transaction types (Income vs Expense) with 80% weight on expenses
trans_types <- sample(c("Income", "Expense"), n_records, replace = TRUE, prob = c(0.2, 0.8))

# Assign categories and amounts based on type
categories <- character(n_records)
amounts <- numeric(n_records)

for(i in 1:n_records) {
  if(trans_types[i] == "Income") {
    categories[i] <- sample(income_sources, 1)
    amounts[i] <- round(runif(1, min = 500, max = 3500), 2)
  } else {
    categories[i] <- sample(expense_categories, 1)
    amounts[i] <- round(runif(1, min = 20, max = 800), 2)
  }
}

# Create the master Data Frame
finance_data <- data.frame(
  TransactionID = 1:n_records,
  Date = sampled_dates,
  Type = as.factor(trans_types),
  Category = as.factor(categories),
  Amount = amounts
)

# Sort dataset chronologically by date
finance_data <- finance_data[order(finance_data$Date), ]
rownames(finance_data) <- NULL

cat("=== Dataset Successfully Generated ===\n")
cat("Total Transactions Recorded:", nrow(finance_data), "\n\n")

# ==============================================================================
# 3. DATA CLEANING & VALIDATION
# ==============================================================================
# Check for missing values and remove duplicates if any
missing_count <- sum(is.na(finance_data))
cat("Missing Values Detected:", missing_count, "\n")

finance_data <- unique(finance_data)
cat("Duplicate Records Removed. Clean Dataset Rows:", nrow(finance_data), "\n\n")

# ==============================================================================
# 4. FINANCIAL CALCULATIONS & SUMMARY METRICS
# ==============================================================================
# Total Income and Total Expense
total_income <- sum(finance_data$Amount[finance_data$Type == "Income"])
total_expense <- sum(finance_data$Amount[finance_data$Type == "Expense"])
net_savings <- total_income - total_expense
savings_rate <- (net_savings / total_income) * 100

cat("=========================================\n")
cat("         FINANCIAL SUMMARY REPORT        \n")
cat("=========================================\n")
cat(sprintf("Total Income  : $%.2f\n", total_income))
cat(sprintf("Total Expense : $%.2f\n", total_expense))
cat(sprintf("Net Savings   : $%.2f\n", net_savings))
cat(sprintf("Savings Rate  : %.1f%%\n", savings_rate))
cat("=========================================\n\n")

# Expense breakdown by category
expense_subset <- finance_data[finance_data$Type == "Expense", ]
category_spending <- aggregate(Amount ~ Category, data = expense_subset, FUN = sum)
category_spending$Percentage <- round((category_spending$Amount / total_expense) * 100, 2)

cat("--- Expense Breakdown by Category ---\n")
print(category_spending)
cat("\n")

# ==============================================================================
# 5. DATA VISUALIZATION (PLOTTING)
# ==============================================================================
# ==============================================================================
# 5. DATA VISUALIZATION (SAVING TO PNG)
# ==============================================================================
# Open a PNG graphics device to save the chart file
png("finance_charts.png", width = 1000, height = 500, res = 100)

# Set up a 2-panel plotting window
par(mfrow = c(1, 2), mar = c(5, 4, 4, 2) + 0.1)

# Plot 1: Overall Income vs Expense Bar Chart
summary_values <- c(total_income, total_expense)
barplot(summary_values, 
        names.arg = c("Total Income", "Total Expense"),
        col = c("#2E7D32", "#C62828"),
        main = "Income vs. Expense",
        ylab = "Amount ($)",
        ylim = c(0, max(summary_values) * 1.2),
        las = 1,
        border = "black")

# Plot 2: Category-wise Expense Bar Chart
barplot(category_spending$Amount, 
        names.arg = category_spending$Category,
        col = rainbow(nrow(category_spending)),
        main = "Expenses by Category",
        ylab = "Amount ($)",
        las = 2,
        cex.names = 0.8,
        border = "black")

# Close the graphics device and save the file
dev.off()

cat("Charts successfully saved as 'finance_charts.png' in your project folder!\n")

# ==============================================================================
# 6. BUDGET ALERTS & THRESHOLD CHECKING
# ==============================================================================
budget_limit <- 15000.00

cat("--- Budget Status Check ---\n")
if(total_expense > budget_limit) {
  cat(sprintf("[WARNING] Expenses ($%.2f) exceeded budget limit ($%.2f)!\n", total_expense, budget_limit))
} else {
  cat(sprintf("[SUCCESS] Expenses ($%.2f) are within the safe budget limit ($%.2f).\n", total_expense, budget_limit))
}