# Load necessary libraries
library(dplyr)
library(readr)
library(purrr)

read.csv("/Users/marvinwaraschitz/Desktop/Tonechka my love/Italy new data/merged_returns.csv")

# Sort by Date (just in case)
merged_data <- merged_data %>% arrange(Date)

# Compute log returns (excluding Date column)
log_returns <- merged_data %>%
  mutate(across(-Date, ~ log(. / lag(.)), .names = "logret_{.col}")) %>%
  select(Date, starts_with("logret_")) %>%
  rename_with(~ gsub("logret_", "", .), starts_with("logret_")) %>%
  filter(!is.na(Date))  # drop first row with NA returns

# View first few rows
print(head(log_returns))

# Save to CSV
write_csv(log_returns, "/Users/marvinwaraschitz/Desktop/Tonechka my love/Italy new data/log_returns.csv")