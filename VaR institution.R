library(quantreg)

library(quantreg)

institutions_log_df <- read.csv("/Users/antoninakrain/Desktop/Italy new data/Log returns/Log_Ret_ALL.csv")

window_size <- 100  
quantile <- 0.05

VaR_institutions <- list()

for (ticker in colnames(institutions_log_df)[-1]) { 
  VaR_vec <- rep(NA, nrow(institutions_log_df))
  
  for (i in window_size:nrow(institutions_log_df)) {
    window_data <- institutions_log_df[(i - window_size + 1):i, c("Date", ticker)]
    colnames(window_data) <- c("Date", "Return")
    
    if (any(is.na(window_data$Return))) next
    
    fit <- rq(Return ~ 1, tau = quantile, data = window_data)
    
    VaR_vec[i] <- coef(fit)[1]
  }
  
  VaR_institutions[[ticker]] <- VaR_vec
}

VaR_institutions$Date <- institutions_log_df$Date

VaR_df <- as.data.frame(VaR_institutions)

 write.csv(VaR_df, "/Users/antoninakrain/Desktop/Italy new data/Institution_VaRs.csv", row.names = FALSE)