library(dplyr)
library(readr)
library(purrr)
library(stringr)
library(lubridate)

marketcap_folder <- "/Users/antoninakrain/Desktop/Italy new data/Market cap"  

marketcap_files <- list.files(path = marketcap_folder, pattern = "\\.csv$", full.names = TRUE)

read_marketcap_file <- function(file_path) {
  institution <- tools::file_path_sans_ext(basename(file_path))
  df <- read_csv(file_path, col_types = cols(), show_col_types = FALSE)
  
  date_col <- names(df)[str_detect(names(df), regex("^date$", ignore_case = TRUE))]
  if (length(date_col) == 0) stop(paste("No date column found in", file_path))
  
  marketcap_col <- setdiff(names(df), date_col)
  if (length(marketcap_col) != 1) stop(paste("weird market cap column in", file_path))
  
  df <- df %>%
    mutate(Date = dmy(.data[[date_col]])) %>%
    select(Date, market_cap = all_of(marketcap_col)) %>%
    rename(!!institution := market_cap)
  
  return(df)
}

merged_marketcap <- reduce(map(marketcap_files, read_marketcap_file), full_join, by = "Date") %>%
  arrange(Date)

print(head(merged_marketcap))

write_csv(merged_marketcap, "/Users/antoninakrain/Desktop/Italy new data/Market cap ALL.csv")