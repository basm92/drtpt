# 4_add_elections_history
library(tidyverse)

data <- read_csv2('./data/interim_data/elections_wealth_defl_birthdeath.csv')
elected_individuals <- read_delim('./data/election_data/elected_individuals_matched_with_b1_nummer.csv')|> 
  janitor::clean_names() |>
  mutate(fullname = str_squish(paste0(voornaam, ' ', achternaam)),
         date = lubridate::dmy(paste0(dag,'-', maand, '-', jaar)),
         combination = paste0(districtsnaam, "|", type_verkiezing, "|", date))

data <- data |>
  mutate(
    combination = paste0(district, "|", type, "|", verkiezingdatum),
    decisive_election = if_else(
    is.element(combination, elected_individuals$combination),
    1, 0))

data <- data |>
  filter(decisive_election == 1)

data <- data |>
  rowwise() |>
  mutate(election_winner = list(pull(elected_individuals[which(elected_individuals$combination == combination), 'b1_nummer'])),
         win_this_election = if_else(is.element(b1_nummer, election_winner), 1, 0)) |>
  filter(all(!is.na(election_winner)))

ceh <- function(row, df) {
  nm <- row$naam
  dt <- row$verkiezingdatum
  print(nm)
  # Tries until now
  tun <- df |> 
    filter(naam == nm,
           verkiezingdatum < dt) |>
    nrow()
  
  # Wins until now
  wun <- df |> 
    ungroup() |>
    filter(naam == nm, 
           verkiezingdatum < dt) |>
    summarize(wun = sum(win_this_election)) |>
    pull()
  
  if(is_empty(wun)){
    wun <- 0
  }
  
  # Tries since last win
  last_win_date <- df |>
    ungroup() |>
    filter(naam == nm, 
           win_this_election == 1,
           verkiezingdatum < dt) |>
    slice_max(verkiezingdatum) |>
    pull(verkiezingdatum)
  
  if(length(last_win_date)>1){
    last_win_date <- last_win_date[1]
  }
  
  if(is_empty(last_win_date)){
    tslw <- tun
  } else {
  tslw <- df |>
    filter(naam == nm,
           verkiezingdatum > last_win_date,
           verkiezingdatum < dt) |>
    nrow()
  }
  return(tibble(ntun=tun, nwun=wun, ntslw=tslw))
}

df <- data
# non-parallel
#data2 <- data[1:10,] |>
#  rowwise() |>
#  mutate(b = list(ceh(cur_data(), df)))

#data <- data |> 
#  unnest_wider(b)

# Parallel
library(parallel)
#information <- mclapply(1:nrow(data), function(i) ceh(data[i,], df), mc.cores = 7)
information <- lapply(1:nrow(data), function(i) ceh(data[i,], df))
information <- information |> bind_rows()
data <- data |>
  bind_cols(information)

write_csv2(data, 'data/interim_data/elections_with_history.csv')
