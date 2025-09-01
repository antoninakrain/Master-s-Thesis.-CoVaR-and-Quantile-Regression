library(dplyr)
library(readr)
library(purrr)

folder_path <- "/Users/antoninakrain/Desktop/Italy new data/Returns" 

file_list <- list.files(path = folder_path, pattern = "\\.csv$", full.names = TRUE)

read_and_select <- function(file_path) {
  institution <- tools::file_path_sans_ext(basename(file_path))
  df <- read_csv(file_path, col_types = cols())
  
  df <- df %>%
    mutate(Date = as.Date(Date, format = "%d.%m.%Y")) %>%
    select(Date, PX_LAST) %>%
    rename(!!institution := PX_LAST)
}

merged_data <- reduce(map(file_list, read_and_select), full_join, by = "Date")

merged_data <- merged_data %>% arrange(Date)

print(head(merged_data))

write_csv(merged_data, "/Users/antoninakrain/Desktop/Italy new data/merged_output.csv")