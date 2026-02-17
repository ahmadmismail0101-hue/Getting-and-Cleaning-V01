# ==================================================
# Data Analysis Project
# Author: Student
# Description: GDP data manipulation and reshaping
# ==================================================

# ------------------------------
# 1. Load Libraries
# ------------------------------
library(dplyr)
library(tidyr)

# ------------------------------
# 2. Create Dataset
# ------------------------------
gdp_data <- tibble(
  Country = c("United States", "Germany", "France", "India", "Egypt", "Brazil"),
  CountryCode = c("USA", "DEU", "FRA", "IND", "EGY", "BRA"),
  GDP_Rank = c(1, 4, 6, 5, 45, 9),
  GDP_Value = c(21400000, 4200000, 3000000, 3200000, 400000, 1800000),
  Income_Group = c(
    "High income: OECD",
    "High income: OECD",
    "High income: OECD",
    "Lower middle income",
    "Lower middle income",
    "Upper middle income"
  ),
  Year = 2020
)

cat("\n=== Original Dataset ===\n")
print(gdp_data)

# ------------------------------
# 3. Data Selection
# ------------------------------
selected_data <- gdp_data %>%
  select(Country, GDP_Rank, Income_Group)

cat("\n=== Selected Columns ===\n")
print(selected_data)

# ------------------------------
# 4. Filtering Top GDP Countries
# ------------------------------
top_gdp <- gdp_data %>%
  filter(GDP_Rank <= 10)

cat("\n=== Top GDP Countries ===\n")
print(top_gdp)

# ------------------------------
# 5. Sorting Data
# ------------------------------
sorted_data <- gdp_data %>%
  arrange(GDP_Rank)

cat("\n=== Sorted by GDP Rank ===\n")
print(sorted_data)

# ------------------------------
# 6. Summary Statistics
# ------------------------------
gdp_summary <- gdp_data %>%
  group_by(Income_Group) %>%
  summarise(
    Average_GDP_Rank = mean(GDP_Rank),
    Total_GDP = sum(GDP_Value),
    Country_Count = n(),
    .groups = "drop"
  )

cat("\n=== GDP Summary by Income Group ===\n")
print(gdp_summary)

# ------------------------------
# 7. Data Validation Check
# ------------------------------
if (any(is.na(gdp_data))) {
  warning("Dataset contains missing values!")
} else {
  cat("\nNo missing values detected.\n")
}

# ------------------------------
# 8. Reshape Data: Long Format
# ------------------------------
long_data <- gdp_data %>%
  pivot_longer(
    cols = c(GDP_Rank, GDP_Value),
    names_to = "Indicator",
    values_to = "Value"
  )

cat("\n=== Long Format Data ===\n")
print(long_data)

# ------------------------------
# 9. Reshape Data: Wide Format
# ------------------------------
wide_data <- long_data %>%
  pivot_wider(
    names_from = Indicator,
    values_from = Value
  )

cat("\n=== Wide Format Data ===\n")
print(wide_data)

# ------------------------------
# 10. Export Results (Optional)
# ------------------------------
# write.csv(sorted_data, "sorted_gdp_data.csv", row.names = FALSE)

cat("\n=== Project completed successfully ===\n")
