# 1_calculate_elections.R
# Input: elections data set, decisive winners dataset
# Output: elections data set with margin and winners

library(tidyverse); library(stringdist)

## Import and Clean the elections dataset
elections <- read_delim('./data/interim_data/election_results_details_new.csv') |>
  janitor::clean_names() |>
  mutate(naam_enc = iconv(naam, from ="UTF-8", to="ISO-8859-1"),
         verkiezingdatum = parse_date(verkiezingdatum, format = "%d/%m/%Y"),
         aantal_stemmen = parse_number(aantal_stemmen),
         aantal_zetels = parse_number(aantal_zetels),
         aantal_stembriefjes = parse_number(aantal_stembriefjes),
         opkomst = parse_number(opkomst),
         kiesdrempel = parse_number(kiesdrempel),
         year = as.numeric(str_extract(verkiezingdatum, "\\d{4}")),
         across(where(is.character), str_squish))

## Import the Decisive Winners dataset
elected_individuals <- read_csv('./data/election_data/elected_individuals.csv') |> 
  janitor::clean_names() |>
  mutate(fullname = str_squish(paste0(voornaam, ' ', achternaam)),
         date = lubridate::dmy(paste0(dag,'-', maand, '-', jaar)))

## Find who is/ who are the decisive winner(s) in each election, if any
find_who_wins <- function(row){
  distr <- row$district
  datum <- row$verkiezingdatum
  typ <- row$type
  threshold <- row$kiesdrempel
  
  winner <- elected_individuals |> 
    filter(districtsnaam == distr, 
           date == datum,
           type_verkiezing == typ,
           drempel == threshold) |> 
    select(fullname) |> 
    pull()
  
  if(length(winner) == 0){
    return(NA)
  } else{
    return(winner)
  }
  
}

## Implement this
elections <- elections |> 
  rowwise() |>
  mutate(winner = list(find_who_wins(cur_data())))

## Find out which of the candidates are the winner by a simple string matching algorithm
are_you_winner <- function(row, threshold=1e-5){
  naam_obs <- row$naam_enc |> str_remove_all('jhr\\.|mr\\.|jhr\\.mr\\.|dr\\.|dr\\.mr\\.|mr\\. ') |> str_squish()
  candidates <- row$winner |> pluck(1)
  if(length(candidates) > 0){
  afstand <- min(stringdist::stringdist(naam_obs, candidates, method='jw'))
  if_else(afstand < threshold, 1, 0) 
  }
  
  else {
    return(NA)
  }
}

# Implement this
elections <- elections |> 
  rowwise() |>
  mutate(are_you_winner = are_you_winner(cur_data()))

# Now, elections should have 8506 observations

# Implement a couple of tests to see if everything is correctly matched
test <- elections |>
  ungroup() |> 
  filter(!is.na(are_you_winner)) |>
  group_by(district, verkiezingdatum, type, kiesdrempel) |>
  summarize(check = sum(are_you_winner),
            how_many_winners=length(winner |> pluck(1) |> unique())) |>
  mutate(equal = how_many_winners==check)

# In a couple of cases, a candidate is double counted -> Drop the double counts from the dataset
drop_double_counts <- function(group){
  group |> 
    distinct(naam, .keep_all=TRUE)
}

# After implementation, elections should have 8500 observations
elections <- elections |>
  group_by(district, verkiezingdatum, type, kiesdrempel) |> 
  group_modify(~ drop_double_counts(.x))

# Verify
test <- elections |>
  ungroup() |> 
  filter(!is.na(are_you_winner)) |>
  group_by(district, verkiezingdatum, type, kiesdrempel) |>
  summarize(check = sum(are_you_winner),
            how_many_winners=length(winner |> pluck(1) |> unique())) |>
  mutate(equal = how_many_winners==check)

# Ungroup elections
elections <- elections |> 
  ungroup() 

## Compute the running variable for each candidate in each election
compute_margin <- function(row, df){

  distr <- row$district
  date <- row$verkiezingdatum
  verktyp <- row$type
  threshold <- row$kiesdrempel
  
  data <- df |> 
    filter(district == distr,
           verkiezingdatum == date,
           type == verktyp, 
           kiesdrempel == threshold)
  
  # Number of candidates
  no_candidates <- nrow(data)
  # Total number of votes
  tv <- data |> 
    summarize(tv = sum(aantal_stemmen, na.rm=TRUE)) |> 
    pull()
  # Who is the marginal winner- what are the number of votes
  mw_as <- data |> 
    filter(are_you_winner == 1) |>
    slice_min(aantal_stemmen, n=1, with_ties=F) |> 
    select(aantal_stemmen) |> 
    pull()
  # Who is the marginal loser
  ml_as <- data |> 
    filter(are_you_winner == 0) |>
    slice_max(aantal_stemmen, n=1, with_ties=F) |> 
    select(aantal_stemmen) |> 
    pull()

  # If you're a winner, compute margin vis-a-vis marginal loser
  # If you're a loser, compute margin vis-a-vis marginal winner
  if(!is.na(row$are_you_winner) & no_candidates > 1 & length(ml_as) > 0 & length(mw_as) > 0){
  return(margin = if_else(row$are_you_winner == 1,
                            (row$aantal_stemmen - ml_as)/tv,
                            (row$aantal_stemmen - mw_as)/tv))
  } else{
    return(NA)
  }
}

# Implement this
elections <- elections |>
  ungroup() |> 
  rowwise() |> 
  mutate(margin = compute_margin(cur_data(), elections))

elections <- elections |> 
  ungroup() 

## Also implement a broader margin - defined for first-stage elections
compute_broad_margin <- function(row, df){
  ## Margin the same for all the margins which dont have NA
  if(!is.na(row$margin)){
    broad_margin <- row$margin
  } else {
    ## Other margins, for the candidates which aren't in the second round, 
    ## calculate the margin with respect to min(margin(candidates_in_second_round))
    ## Leave NA for the candidates in the second round
    distr <- row$district
    date <- row$verkiezingdatum
    verktyp <- row$type
    threshold <- row$kiesdrempel
    
    # Find the next election and the names of the candidates who participate in the second round
    next_election <- df |> 
      filter(district == distr,
             verkiezingdatum > date) |>
      slice_min(verkiezingdatum)
    
    # Find who is in the second round and Filter both them out of the first round
    # Compute the margin with respect to minimum of the two in the _first_ round
    names_of_second_rounders <- next_election |> 
      select(naam) |>
      pull() |> 
      unique()
    
    current_election <- df |>
      filter(district == distr,
             verkiezingdatum == date,
             type == verktyp, 
             kiesdrempel == threshold)
    
    min_no_votes_of_2nd_round_contender <- current_election |> 
      filter(is.element(naam, names_of_second_rounders)) |> 
      select(aantal_stemmen) |> 
      pull() |> 
      min()
    
    ## Return margin on the basis of the election for the present candidate (if I am still left in first round)
    ## in the second round if the winner were the least vote guy
    ## otherwise NA
    tv <- current_election |> 
      filter(aantal_stemmen <= min_no_votes_of_2nd_round_contender) |> 
      summarize(tv = sum(aantal_stemmen)) |> 
      pull(tv)
    
    if(is.element(row$naam, names_of_second_rounders)){
      broad_margin <- NA
    } else{
      broad_margin <- (row$aantal_stemmen-min_no_votes_of_2nd_round_contender)/tv
    }
    
    # Post-processing
    broad_margin <- if_else(broad_margin == -Inf | broad_margin > 0, NA, broad_margin)
    
  }

  return(broad_margin)
}

elections <- elections |> 
  rowwise() |> 
  mutate(broad_margin = compute_broad_margin(cur_data(), elections))

# Write the resulting data.frame to .csv
write_csv2(elections, 'data/interim_data/elections_with_margins.csv')
