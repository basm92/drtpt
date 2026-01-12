#6_add_district_characteristics
library(tidyverse); library(sf); library(pacman); pacman::p_load('geometry'); library(parallel)
source('./code/data_wrangling/x_helpers_step6.R')
# Import dataset + auxiliary dataset needed to construct the variables
data <- read_csv2('./data/interim_data/elections_with_careers.csv')
hdng <- read_delim('./data/hdng/HDNG_v4.txt')
## literacy data
a <- read_csv2('./data/district_data/literacy_rate_1850_1880.csv') |> mutate(year = 1870)
b <- read_csv2('./data/district_data/literacy_rate_1880_1920.csv') |> mutate(year = 1900)
literacy <- bind_rows(a,b); rm(a,b)
# shapefile
sf <- sf::read_sf('./data/shapefiles/nl_1900.geojson')
# first, prepare the map between district and hdng:
## merge these to get the district -> gemeentenaam -> amco (hdng identifier) match
dm <- read_csv('./data/district_data/district_municipality_time_table.csv')
key <- read_delim('./data/district_data/key_elections_hdng_amco.csv')
mapping <- dm |> left_join(key, by = c('gemeentenaam' = 'name_elections'))

## hdng: taxes, religion, population, labor, distance to hague of centroid
### labor force decomposition
### district tax revenue
### share of tax-liability indvs. in distr. (total taxes in each district)
### promillage aangeslagenen inkomstenbelastingen, beroepsbevolking 30+ 
### percentage aangeslagenen vermogensbelastingen, inkomstenbelasting 30+
### literacy
### religious decomposition, hervormd, gereformeerd, catholic
### distance to the Hague

find_district_vars <- function(row){
  
  if (is.na(row$district)) {
    # Return default values or skip processing
    return(data.frame(dis = NA))
  }
  
  year <- row$verkiezingdatum |> year()
  distr <- row$district |> strip_roman()
  municipalities <- find_municipalities(distr, year)
  
  # get the required metrics
  years <- c(1889, 1899, 1930)
  hdng_target_year <- years[which.min(abs(year-years))]
  # get the confined hdng database
  limited_hdng <- hdng |> filter(is.element(amco, municipalities))
  industry <- extract_lf_data(limited_hdng, hdng_target_year, 'industry')
  services <- extract_lf_data(limited_hdng, hdng_target_year, 'services')
  agriculture <- extract_lf_data(limited_hdng, hdng_target_year, 'agriculture')
  # get the labor force data
  df <- bind_cols(industry, services, agriculture) |> 
    rowwise() |> 
    mutate(industry = sum_industry/sum(across(everything())),
           services = sum_services/sum(across(everything())),
           agriculture = sum_agriculture/sum(across(everything())))
  # get the total pers. taxes data
  years <- c(1859, 1869, 1870, 1879, 1889)
  hdng_target_year <- years[which.min(abs(year-years))]
  df2 <- extract_tax_data(limited_hdng, hdng_target_year)
  
  # get the inkomens and vermogens tax data
  df3 <- limited_hdng |> 
    filter(str_detect(information, 'vermogensbelastingen')) |> 
    slice_min(year) |>
    summarize(vermogen_tax = sum(value, na.rm=TRUE))
  df4 <- limited_hdng |> 
    filter(str_detect(information, 'inkomstenbelastingen')) |> 
    slice_min(year) |>
    summarize(income_tax = sum(value, na.rm=TRUE))
  
  # get the religious decomposition
  years <- c(1869, 1879, 1899, 1909, 1920, 1930)
  target_year_hdng <- years[which.min(abs(year-years))]
  df5 <- get_religious_decomposition(limited_hdng, target_year_hdng)
  
  # get the population
  df6 <- get_population(limited_hdng, year)
  # get the pop.weighted district-level literacy
  df7 <- get_literacy(literacy, municipalities, year)
  
  # get distance to the hague
  df8 <- get_distance_to_hague(distr, sf) # Just compute the distance from the main municipality
  if(nrow(df8) == 0){
    df8 <- data.frame(dist_to_hague=NA)
  }
  # finally add everything together and return
  bind_cols(df, df2, df3, df4, df5, df6, df7, df8)
}

# now, do it for all observations (tomorrow)
#information <- mclapply(1:nrow(data), function(i) find_district_vars(data[i,]), mc.cores = detectCores())
information <- lapply(1:nrow(data), function(i) find_district_vars(data[i,]))
information <- information |> bind_rows()
information <- information |>
  mutate(dist_to_hague = as.numeric(dist_to_hague))

data <- data |>
  bind_cols(information)

# write to csv
data |> write_csv('./data/interim_data/elections_with_district_data.csv')
