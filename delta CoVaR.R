library(quantreg)

institutions_log_df <- read.csv("/Users/antoninakrain/Desktop/Italy new data/Log returns/Log_Ret_ALL.csv")
system_log_df <- read.csv("/Users/antoninakrain/Desktop/Italy new data/system_returns.csv")

window_size <- 100  
quantile <- 0.05

delta_CoVaR_list <- list()

for (ticker in colnames(institutions_log_df)[-1]) {
  
  delta_covar_vec <- rep(NA, nrow(institutions_log_df))
  
  for (i in window_size:nrow(institutions_log_df)) {
    inst_returns <- institutions_log_df[(i - window_size + 1):i, c("Date", ticker)]
    system_returns <- system_log_df[(i - window_size + 1):i, c("Date", "SystemReturn")]
    
    window_data <- merge(inst_returns, system_returns, by = "Date")
    colnames(window_data) <- c("Date", "InstitutionReturn", "SystemReturn")
    
    if (any(is.na(window_data$InstitutionReturn)) || any(is.na(window_data$SystemReturn))) {
      next
    }
    
    fit_q05 <- rq(SystemReturn ~ InstitutionReturn, tau = quantile, data = window_data)
    
    fit_q50 <- rq(SystemReturn ~ InstitutionReturn, tau = 0.5, data = window_data)
    
    inst_var <- quantile(window_data$InstitutionReturn, probs = quantile)
    inst_median <- median(window_data$InstitutionReturn)
    
    CoVaR_distress <- predict(fit_q05, newdata = data.frame(InstitutionReturn = inst_var))
    CoVaR_normal <- predict(fit_q50, newdata = data.frame(InstitutionReturn = inst_median))
    
    delta_covar_vec[i] <- CoVaR_distress - CoVaR_normal
  }
  
  delta_CoVaR_list[[ticker]] <- delta_covar_vec
}

delta_covar_df <- as.data.frame(delta_CoVaR_list)
delta_covar_df$Date <- institutions_log_df$Date
delta_covar_df <- delta_covar_df[, c(ncol(delta_covar_df), 1:(ncol(delta_covar_df) - 1))]

write.csv(delta_covar_df, "/Users/antoninakrain/Desktop/Italy new data/Delta_CoVaR.csv", row.names = FALSE)

