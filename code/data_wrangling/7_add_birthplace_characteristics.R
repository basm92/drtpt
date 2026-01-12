# 7_add_birthplace_characteristics
## hdng: birthplace religious decomposition and distance to the hague
library(tidyverse); library(sf)
source('./code/data_wrangling/x_helpers_step6.R')

# Import dataset + auxiliary dataset needed to construct the variables
data <- read_delim('./data/interim_data/elections_with_district_data.csv')
hdng <- read_delim('./data/hdng/HDNG_v4.txt')
sf <- sf::read_sf('./data/shapefiles/nl_1900.geojson')
# Helper to clean up birthplace strings
clean_city_name <- function(city_name) {
  # Use regular expression to remove text within parentheses
  cleaned_name <- sub("\\s*\\([^\\)]+\\)", "", city_name)
  
  return(cleaned_name)
}

find_birthplace_vars <- function(row){
  bp <- row$gebplaats |> clean_city_name() 
  bp_caps <- bp |> toupper()
  by <- row$gebdatum |> year()
  # make the birthplace hdng
  limited_hdng <- hdng |>
    filter(name == bp_caps)

  if(nrow(limited_hdng) > 0){
  # get the religious decomposition
  years <- c(1869, 1879, 1899, 1909, 1920, 1930)
  target_year_hdng <- years[which.min(abs(by-years))]
  df1 <- get_religious_decomposition(limited_hdng, target_year_hdng)
  } else {
  df1 <- data.frame(catholics=NA, geref=NA, hervormd=NA, catholic_pct=NA, geref_pct=NA, hervormd_pct=NA)
  }
  
  # get distance to the hague
  df2 <- get_distance_to_hague(bp, sf) # Just compute the distance from the main municipality
  if(nrow(df2) == 0){
    df2 <- data.frame(dist_to_hague=NA)
  }
  
  # get the professional decomposition
  # get the required metrics
  years <- c(1889, 1899, 1930)
  hdng_target_year <- years[which.min(abs(by-years))]
  # get the confined hdng database
  industry <- extract_lf_data(limited_hdng, hdng_target_year, 'industry')
  services <- extract_lf_data(limited_hdng, hdng_target_year, 'services')
  agriculture <- extract_lf_data(limited_hdng, hdng_target_year, 'agriculture')
  # get the labor force data
  df3 <- bind_cols(industry, services, agriculture) |> 
    rowwise() |> 
    mutate(industry = sum_industry/sum(across(everything())),
           services = sum_services/sum(across(everything())),
           agriculture = sum_agriculture/sum(across(everything())))
  
  bind_cols(df1, df2, df3)
}

# Implement function
#information <- mclapply(1:nrow(data), function(i) find_birthplace_vars(data[i,]), mc.cores = detectCores())
information <- lapply(1:nrow(data), function(i) find_birthplace_vars(data[i,]))
information <- information |> bind_rows()
information <- information |>
  mutate(dist_to_hague = as.numeric(dist_to_hague),
         across(industry:agriculture, ~ if_else(is.nan(.x), NA, .x)),
         across(sum_industry:sum_agriculture, ~ if_else(.x == 0, NA, .x))) |>
  rename_with(~ paste0("bp_", .x))

data <- data |>
  bind_cols(information)

# Write to .csv
data |> write_csv2('./data/interim_data/elections_with_birthplace_characteristics.csv')

