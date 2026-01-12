#10_add_parental_wealth
## Finally, import Inheritance data
## Need some data wrangling to fix the dates
library(tidyverse); library(parallel)
# Import the initial data
data <- read_csv2('./data/interim_data/elections_with_electoral_characteristics.csv')
#x_add_parental_wealth
inheritance <- readxl::read_xlsx("./data/candidate_data/instrumental_variable_est.xlsx") |> 
  select(polid, wealth_father, wealth_mother, dod_father, dod_mother, wealth_misc, hoeveel_broers_zussen) |> 
  mutate(wealth_father = as.numeric(wealth_father),
         hoeveel_broers_zussen = if_else(!is.na(hoeveel_broers_zussen), as.numeric(hoeveel_broers_zussen), 0),
         dod_father = if_else(str_detect(dod_father, '^(?!.*-\\d{1,2}-\\d{1,2}$)\\d{4}(\\.\\d+)?$'), 
                              paste0(dod_father, "-01-01"), dod_father),
         dod_father = str_replace(dod_father, "\\.0", ""),
         dod_mother = if_else(str_detect(dod_mother, '^(?!.*-\\d{1,2}-\\d{1,2}$)\\d{4}(\\.\\d+)?$'),
                              paste0(dod_mother, "-01-01"), dod_mother),
         dod_mother = str_replace(dod_mother, "\\.0", "")) |>
  mutate(dod_mother = if_else(ymd(dod_mother) > ymd('1940-01-01'), NA, dod_mother),
         dod_father = if_else(ymd(dod_father) > ymd('1940-01-01'), NA, dod_father)) |>
  mutate(inheritance = case_when(
    !is.na(wealth_mother) ~ wealth_mother * 2,
    !is.na(wealth_father) ~ wealth_father * 2,
    !is.na(wealth_father) & !is.na(wealth_mother) ~ wealth_mother + wealth_father,
    is.na(wealth_father) & is.na(wealth_mother) ~ wealth_misc,
  )) |> 
  mutate(inheritance = inheritance / (hoeveel_broers_zussen + 1)) |> 
  mutate(avg_yod = case_when(
    !is.na(wealth_mother) ~ ymd(dod_mother),
    !is.na(wealth_father) ~ ymd(dod_father),
    !is.na(wealth_father) & !is.na(wealth_mother) ~ mean(c(ymd(dod_father), ymd(dod_mother)))
  )) |> 
  select(polid, inheritance, avg_yod) |>
  filter(!is.na(inheritance))

# Add Inherited Wealth to the dataset
data <- data |> 
  left_join(inheritance, by = c('b1_nummer' = 'polid'))

data |> write_csv2('./data/interim_data/elections_with_parental_wealth.csv')
