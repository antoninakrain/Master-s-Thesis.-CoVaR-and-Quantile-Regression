install.packages("dplyr")
library(dplyr)

log_returns_df <- read.csv("/Users/antoninakrain/Desktop/Italy new data/log_returns.csv")
market_caps_df <- read.csv("/Users/antoninakrain/Desktop/Italy new data/Market cap ALL.csv")


tickers <- setdiff(names(log_returns_df), "Date")

merged_df <- log_returns_df %>%
  inner_join(market_caps_df, by = "Date")

head(merged_df)

system_returns <- merged_df %>%
  rowwise() %>%
  mutate(system_return = {
    market_weights <- numeric(0)
    weighted_returns <- numeric(0)
    
    for (ticker in tickers) {
      ret <- get(ticker)
      mcap_col <- paste0(ticker, "_MCAP")
      
      if (mcap_col %in% names(merged_df)) {
        mcap <- get(mcap_col)
        
        if (!is.na(ret) && !is.na(mcap)) {
          market_weights <- c(market_weights, mcap)
          weighted_returns <- c(weighted_returns, ret * mcap)
        }
      }
    }
    
    total_mcap <- sum(market_weights, na.rm = TRUE)
    
    if (length(market_weights) > 0 && total_mcap > 0) {
      sum(weighted_returns) / total_mcap
    } else {
      NA_real_
    }
  }) %>%
  ungroup() %>%
  select(Date, system_return)

print(head(system_returns))

write.csv(system_returns, "/Users/antoninakrain/Desktop/Italy new data/system_returns.csv", row.names = FALSE)