install.packages("dplyr")
install.packages("ggplot2")
library(dplyr)
library(ggplot2)

# 1. Load data
expenses <- read.csv("my_expenses.csv")

# 2. Clean data
expenses_clean <- expenses %>%
  mutate(
    Category = tolower(trimws(Category)),
    Category = ifelse(Category == "groceries", "food", Category),
    Date = as.Date(Date),
    Month = format(Date, "%b %Y")
  ) %>%
  filter(!is.na(Amount) & Amount != "")

# Chart 1: Spending by Category
by_category <- expenses_clean %>%
  group_by(Category) %>%
  summarise(Total = sum(Amount))

ggplot(by_category, aes(x = reorder(Category, -Total), y = Total)) +
  geom_col(fill = "steelblue") +
  labs(title = "Where my money went", x = "Category", y = "Total Spent (Rs.)") +
  theme_minimal()

# Chart 2: Monthly Trend
by_month <- expenses_clean %>%
  group_by(Month) %>%
  summarise(Total = sum(Amount))

by_month$Month <- factor(by_month$Month, levels = c("Jan 2025", "Feb 2025", "Mar 2025"))

ggplot(by_month, aes(x = Month, y = Total, group = 1)) +
  geom_line(color = "darkred") +
  geom_point() +
  labs(title = "Monthly Spending Trend", x = "Month", y = "Total Spent (Rs.)") +
  theme_minimal()