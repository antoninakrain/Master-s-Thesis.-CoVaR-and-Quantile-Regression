
# Load required package
install.packages("quantreg")
library(quantreg)

# Load your dataset
system_log_df <- read.csv("/Users/antoninakrain/Desktop/UK new data/system_returns.csv")

# Parameters
window_size <- 100
quantile_level <- 0.05

# Initialize a vector to store VaR estimates
VaR_system <- rep(NA, nrow(system_log_df))

# Rolling window loop
for (i in window_size:nrow(system_log_df)) {
  
  # Select only the SystemReturn column in the current window
  window_data <- system_log_df[(i - window_size + 1):i, "SystemReturn", drop = FALSE]
  
  # Run quantile regression with intercept only
  fit <- rq(SystemReturn ~ 1, data = window_data, tau = quantile_level)
  
  # Save the estimated 5% quantile (VaR)
  VaR_system[i] <- coef(fit)[1]
}

# Add VaR estimates to your original dataset
system_log_df$VaR_system <- VaR_system

# View the first few rows
head(system_log_df)

write.csv(system_log_df,"/Users/antoninakrain/Desktop/UK new data/VaR_syst.csv")