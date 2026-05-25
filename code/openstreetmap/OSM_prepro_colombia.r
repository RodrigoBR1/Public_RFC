# Libraries
library(pacman)
p_load(tidyverse, readxl, stringi, sf, ggplot2)


# Load and join process for batches of OSM data
## Definitions
setwd("/home/jovyan/supermarkets_2025/")
batch_dir <- "data/supermarkets/automated_counting_colombia/osm_data"
all_files <- list.files(batch_dir, pattern = "*.csv", full.names = TRUE)
all_data <- data.frame() # Empty dataframe to store all data
spmk_names_flex <- read_excel("RB_supermercados_ene28.xlsx", sheet = "data") %>%
  mutate(
    supermarketbrands = stri_trans_general(supermarketbrands, "Latin-ASCII") %>%
      tolower()
  ) %>%
  pull(supermarketbrands) %>% 
  unique()
spmk_names_strict <- read_excel("RB_supermercados_ene28.xlsx", sheet = "data") %>% # For testing if data is getting filtered for text prepro
  pull(supermarketbrands) %>% 
  unique()

## Loop for preprocessing each batch
for (file in all_files) {
  batch_data <- read.csv(file) %>%
    filter(!is.na(name)) %>% # Keep only rows with supermarket or operator name
    select(year, city, latitude, longitude, 
           type_amenity = shop, supermarket_name = name) %>%
    mutate(
      country = str_extract(city, "^[^,]+"),
      city = str_trim(str_extract(city, "(?<=,).*"))
    )
  
  all_data <- bind_rows(all_data, batch_data)
}

# Extract a test dataset for testing data loss for language pre-processing, and further process language for flexible selection of cases
test_data <- all_data # Dataset containing country and city name with ´ and ñ
all_data <- all_data %>%
  mutate(
    country = stri_trans_general(country, "Latin-ASCII") %>% tolower(),
    city = stri_trans_general(city, "Latin-ASCII") %>% tolower()
  )

# Make sure there are no duplicates (lat-long-year keys) nor NAs in name
clean_data <- all_data %>%
  distinct(latitude, longitude, year, .keep_all = TRUE) %>% # Remove data pointing to same location and year (duplicate)
  filter(!is.na(supermarket_name)) %>%
  mutate(
    supermarket_name = 
      stri_trans_general(supermarket_name, "Latin-ASCII") %>% 
      tolower()
  ) %>%
  filter(supermarket_name %in% spmk_names_flex) %>% # Flex is used, for easily creating labels (without plotting problems because of ´ or ñ)
  select(year, country, lat = latitude, lon = longitude, supermarket_name)

# Test data for data loss because of more language pre-processing
test <- test_data %>%
  distinct(latitude, longitude, year, .keep_all = TRUE) %>% # Remove data pointing to same location and year (duplicate)
  filter(!is.na(supermarket_name)) %>%
  filter(supermarket_name %in% spmk_names_strict) %>% # Strict is used, for trying capture the data 'as natural as possible'
  select(year, country, lat = latitude, lon = longitude, supermarket_name)

# Print raw difference of cases between datasets
# Calculate differences
diff <- nrow(test) - nrow(clean_data)
perc <- round(abs(diff) / nrow(clean_data) * 100, 2)

# Print dynamic message
print(paste0("Comparing clean data to test data, the latter has ", 
             abs(diff), " (", perc, "%) ",
             if(diff >= 0) "more" else "less", 
             " cases, given more strict parameters for processing names in spanish"))

# Create csv data2 and test 2because the data was downloaded in a different process than data1
write.csv(clean_data, "data/supermarkets/RB_conteosupermercados_automated_data2.csv", row.names = FALSE)
write.csv(test, "data/supermarkets/RB_conteosupermercados_test2.csv", row.names = FALSE)

# Load data1 and test1, merge datasets, test for data loss for language pre-processing and final dataset
clean_data1 <- read.csv("data/supermarkets/RB_conteosupermercados_automated_data1.csv", sep = ",")
test1 <- read.csv("data/supermarkets/RB_conteosupermercados_test1.csv", sep = ",")

final_data <- bind_rows(clean_data, clean_data1) %>% # Bind rows, because is just adding different data with the same columns
  unique() # Just in case there are repeated cases
final_test <- bind_rows(test, test1) %>% # Bind rows, because is just adding different data with the same columns
  unique() # Just in case there are repeated cases

# Print raw difference of cases between FINAL datasets
# Calculate differences
diff1 <- nrow(final_test) - nrow(final_data)
perc1 <- round(abs(diff) / nrow(final_data) * 100, 2)

# Print dynamic message
print(paste0("Comparing FINAL clean data to test data, the latter has ", 
             abs(diff1), " (", perc1, "%) ",
             if(diff >= 0) "more" else "less", 
             " cases, given more strict parameters for processing names in spanish"))

# Create final datasets
write.csv(final_data, "data/supermarkets/RB_conteosupermercados_automated_fulldata.csv", row.names = FALSE)
write.csv(final_test, "data/supermarkets/RB_conteosupermercados_fulltest.csv", row.names = FALSE)