library(quantreg)
library(dplyr)

library(progress)


# Parameters
window_size <- 100
quantile_level <- 0.05

institution_log_df <- read.csv("/Users/antoninakrain/Desktop/Italy new data/log_returns.csv")
system_log_df <- read.csv("/Users/antoninakrain/Desktop/Italy new data/system_returns.csv")
institution_var_df <- read.csv("/Users/antoninakrain/Desktop/Italy new data/Institution_VaRs.csv")  

#str(institution_var_df$Date)
institution_log_df$Date <- as.Date(institution_log_df$Date)
system_log_df$Date <- as.Date(system_log_df$Date)
institution_var_df$Date <- as.Date(institution_var_df$Date)

institution_log_df <- institution_log_df %>% arrange(Date)
system_log_df <- system_log_df %>% arrange(Date)
institution_var_df <- institution_var_df %>% arrange(Date)

institution_log_df$Date <- as.Date(institution_log_df$Date, format="%Y-%m-%d")
system_log_df$Date <- as.Date(system_log_df$Date, format="%Y-%m-%d")
institution_var_df$Date <- as.Date(institution_var_df$Date, format="%Y-%m-%d")
institution_var_df <- institution_var_df %>% relocate(Date, .before = 1)


merged_data <- merge(institution_log_df, system_log_df, by = "Date")

#View(merged_data)

CoVaR_results <- list()
tickers <- colnames(institution_log_df)[-1]  # Drop Date
pb <- progress_bar$new(total = length(tickers), clear = FALSE)

for (ticker in tickers) {
  pb$tick()
  message(paste("Processing:", ticker))
  
  CoVaR_vec <- rep(NA, nrow(merged_data))
  
  for (i in window_size:nrow(merged_data)) {
    window_data <- merged_data[(i - window_size + 1):i, c("Date", ticker, "system_return")]
    colnames(window_data) <- c("Date", "InstitutionReturn", "SystemReturn")
    window_data <- na.omit(window_data)
    
    if (nrow(window_data) < window_size) next
    
    fit <- rq(SystemReturn ~ InstitutionReturn, data = window_data, tau = quantile_level)
    
    date_i <- window_data$Date[nrow(window_data)]
    VaR_i <- institution_var_df %>%
      filter(Date == date_i) %>%
      select(all_of(ticker)) %>% 
      unlist() %>%
      as.numeric()
    
    if (length(VaR_i) == 0 || is.na(VaR_i)) {
      message(paste("No VaR value found for ticker:", ticker, "on Date:", date_i))
      next
    }
    
    intercept <- coef(fit)[1]
    beta <- coef(fit)[2]
    CoVaR_vec[i] <- intercept + beta * VaR_i
  }
  
  CoVaR_results[[ticker]] <- CoVaR_vec
}

CoVaR_df <- data.frame(Date = merged_data$Date)
for (ticker in tickers) {
  CoVaR_df[[paste0(ticker, "_CoVaR")]] <- CoVaR_results[[ticker]]
}

write.csv(CoVaR_df, "/Users/antoninakrain/Desktop/Italy new data/CoVaR.csv", row.names = FALSE)


print(tickers)
print(tickers)
print(colnames(merged_data))