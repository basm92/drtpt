# 2 add_wealth
# Input: elections, wealth data and maps from elections to wealth data
# Output: elections dataset with wealth data 
library(tidyverse)
## First, import two "maps":
# from the PDC (Politician) dataset to the election dataset
# from the Non-Politician dataset to the election dataset
map_to_elec <- read_csv('./data/election_data/handmade_matches_elections_pdc.csv') |> 
  filter(real_match == 1) |>
  select(b1_nummer, name_in_elec) |>
  filter(!is.na(b1_nummer)) |> 
  distinct()

nonpols1 <- read_csv('./data/candidate_data/new_data_entry_file.csv') |> 
  select(-1) |> 
  janitor::clean_names() |>
  select(naam, gebdatum, sterfdatum, sterfplaats, vermogen, polpartij) |> 
  distinct()

nonpols2 <- read_csv('./data/candidate_data/new_data_entry_file_lessclose.csv') |> 
  janitor::clean_names() |>
  select(naam, gebdatum, sterfdatum, sterfplaats, vermogen, polpartij) |>
  distinct()

nonpols <- bind_rows(nonpols1, nonpols2) |> 
  distinct() |> 
  rename(nw0 = vermogen) |>
  select(naam, nw0) |> 
  filter(!is.na(nw0)) |>
  distinct(naam, .keep_all = T)

## Also import politicians wealth to use with map_to_elec
pols <- read_delim('./data/candidate_data/wealth_politicians.csv') |> 
  distinct()

## Now, import the elections dataset and match on the basis of b1_numbers (politicians) and strings (non-politicians)
elections <- read_csv2('./data/interim_data/elections_with_margins.csv')
elections <- elections |> 
  left_join(map_to_elec, by = c('naam' = 'name_in_elec'))

# Add Wealth to this dataset
## Politicians
elections <- elections |>
  left_join(pols, by = c('b1_nummer' = 'indexnummer'))

## Non-Politicians
elections <- elections |>
  left_join(nonpols, by = c('naam' = 'naam'))

## Put it together
elections <- elections |> 
  mutate(nw0 = if_else(!is.na(nw0.x), nw0.x, nw0.y)) |>
  select(-nw0.x, -nw0.y)

# Export the dataset
elections |> write_csv2('data/interim_data/elections_with_wealth.csv')

