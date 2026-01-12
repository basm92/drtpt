#9_add_electoral_characteristics_candidate
library(tidyverse); library(parallel)
data <- read_csv2('./data/interim_data/elections_with_party_affiliation.csv')
# read in an additional elections data from from which we keep extracting stuff
elections <- read_csv2('./data/interim_data/elections_with_party_affiliation.csv')

# extract the election data in two steps, current and last election
## variables of interest:
### From last election: 
#### turnout (already there) in election of candidate i
#### vote_share (already there)
#### dummy socialist
#### perc. socialist vote
#### Herfindahl votes
#### No. of candidates

### From current election:
#### turnout (already there)
#### vote_share (already there)
#### dummy socialist
#### perc. socialist vote
#### Herfindahl votes
#### No. of candidates

find_last_election_data_for_candidate <- function(row){
  date <- row$verkiezingdatum
  type <- row$type
  name_e <- row$naam_enc

  # find the last (unique) general election in which the candidate partook
  last_election <- elections |>
    filter(type == "algemeen" | type == "periodiek" | type == "tussentijds", 
           naam_enc == name_e,
           verkiezingdatum < date) |>
    slice_max(verkiezingdatum, n=1) |>
    select(district, verkiezingdatum, type, aantal_stemmen_geldig) |> 
    slice_max(aantal_stemmen_geldig)
  
  if(nrow(last_election) == 0){
    last_election <- elections |>
      filter(naam == name_e,
             verkiezingdatum < date) |>
      slice_max(verkiezingdatum) |>
      select(district, verkiezingdatum, type, aantal_stemmen_geldig) 
  }
  
  if (nrow(last_election) == 0) {
    # Return default values or skip processing
    return(data.frame(turnout = NA, vote_share = NA, socialist = NA,
                      dsle = NA, broad_margin = NA, amount_cand = NA, hhi = NA))
  }
  
  last_election_distr <- pull(last_election, 1)
  last_election_date <- pull(last_election, 2)[1]
  last_election_type <- pull(last_election, 3)[1]
  last_election_asg <- pull(last_election, 4)[1]
  # in case of more districts, find the district where the politician got the highest votes
  if(length(last_election_distr) > 1){
    intm <- elections |> filter(
      is.element(district, last_election_distr),
      verkiezingdatum == last_election_date,
      is.element(naam_enc, name_e)) |>
      mutate(vs = aantal_stemmen/aantal_stembriefjes) |> 
      slice_max(vs, n=1) 
    
    kind <- intm |> 
      select(type) |>
      pull()
    
    last_election_distr <- intm |>
      select(district) |> 
      pull() |>
      unique()
    
    le <- elections |> filter(
      district == last_election_distr,
      verkiezingdatum == last_election_date,
      type == kind)
    
  } else {
    # all obs in that last election
    le <- elections |> filter(
      district == last_election_distr,
      verkiezingdatum == last_election_date,
      type == last_election_type,
      aantal_stemmen_geldig == last_election_asg)
  }
  # turnout
  turnout <- le |> 
    reframe(turnout = aantal_stembriefjes/omvang_electoraat) |> 
    distinct()
  # filter the data.frame to find information about this election
  total_votes <- le |>
    summarize(tot_votes = sum(aantal_stemmen, na.rm=T)) |>
    pull()
  # vote share
  vote_share <- le |> 
    filter(is.element(naam_enc, name_e)) |>
    reframe(vote_share = aantal_stemmen/total_votes) |> 
    distinct()
  # socialist
  socialist <- le |>
    summarize(soc_share = sum(aantal_stemmen[rec_soc == 1], na.rm=T)/total_votes,
              soc_dum = if_else(soc_share > 0, 1, 0)) 
  ### days since last election
  dsle <- data.frame(dsle = date - last_election_date) |>
    distinct()
  ### margin
  broad_margin <- le |> 
    filter(is.element(naam_enc, name_e)) |> 
    select(broad_margin) |> 
    distinct()
  # amount of candidates
  amount_cand <- data.frame(amount_cand = nrow(le))
  # Herfindahl Hirschmann index of vote concentration
  hhi <- le |> 
    reframe(shares = aantal_stemmen / total_votes) |> 
    summarize(hhi = sum(shares^2))
  
  out <- bind_cols(turnout, vote_share, socialist, dsle, broad_margin, amount_cand, hhi)
  out <- out[1,]
  return(out)
  
}

find_current_district_electoral_data <- function(row){
  distr <- row$district
  date <- row$verkiezingdatum
  typ <- row$type
  asg <- row$aantal_stemmen_geldig
  as <- row$aantal_stembriefjes
  name_e <- row$naam_enc
    
  ce <- elections |> filter(
      district == distr,
      verkiezingdatum == date,
      type == typ,
      aantal_stemmen_geldig == asg,
      aantal_stembriefjes == as)
    
  # turnout
  turnout <- ce |> 
    reframe(turnout = aantal_stembriefjes/omvang_electoraat) |> 
    distinct()
  # filter the data.frame to find information about this election
  total_votes <- ce |>
    reframe(tot_votes = sum(aantal_stemmen, na.rm=T)) |>
    distinct() |>
    pull()
  # vote share
  vote_share <- ce |> 
    filter(is.element(naam_enc, name_e)) |>
    reframe(vote_share = aantal_stemmen/total_votes) |> 
    distinct()
  # socialist
  socialist <- ce |>
    summarize(soc_share = sum(aantal_stemmen[rec_soc == 1], na.rm=T)/total_votes,
              soc_dum = if_else(soc_share > 0, 1, 0)) 
  # amount of candidates
  amount_cand <- data.frame(amount_cand = nrow(ce))
  # Herfindahl Hirschmann index of vote concentration
  hhi <- ce |> 
    reframe(shares = aantal_stemmen / total_votes) |> 
    summarize(hhi = sum(shares^2))
  
  return(bind_cols(turnout, vote_share, socialist, amount_cand, hhi))
  
}

find_past_district_electoral_data <- function(row){
  distr <- row$district
  date <- row$verkiezingdatum
  typ <- row$type
  asg <- row$aantal_stemmen_geldig
  
  le <- elections |> filter(
    district == distr,
    verkiezingdatum < date,
    type == "algemeen" | type == "periodiek" | type == "tussentijds") |> 
    slice_max(verkiezingdatum)
  
  if(length(unique(le$aantal_stemmen_geldig)) > 1){
    le <- le |> 
      slice_max(aantal_stemmen_geldig)
  }
  # turnout
  turnout <- le |> 
    reframe(turnout = aantal_stembriefjes/omvang_electoraat) |> 
    distinct()
  # filter the data.frame to find information about this election
  total_votes <- le |>
    summarize(tot_votes = sum(aantal_stemmen, na.rm=T)) |>
    pull()
  # socialist
  socialist <- le |>
    summarize(soc_share = sum(aantal_stemmen[rec_soc == 1], na.rm=T)/total_votes,
              soc_dum = if_else(soc_share > 0, 1, 0)) 
  # amount of candidates
  amount_cand <- data.frame(amount_cand = nrow(le))
  # Herfindahl Hirschmann index of vote concentration
  hhi <- le |> 
    reframe(shares = aantal_stemmen / total_votes) |> 
    summarize(hhi = sum(shares^2))
  
  out <- bind_cols(turnout, socialist, amount_cand, hhi)
  if(nrow(out) ==0){
    out <- tibble(turnout=NA, soc_share=NA, soc_dum=NA, amount_cand=NA, hhi=NA)
  }
  return(out)
  
}

# implement the row-based functions
#information1 <- mclapply(1:nrow(data), function(i) find_last_election_data_for_candidate(data[i,]), mc.cores = detectCores()) |> bind_rows()
#information2 <- mclapply(1:nrow(data), function(i) find_current_district_electoral_data(data[i,]), mc.cores = detectCores()) |> bind_rows()
#information3 <- mclapply(1:nrow(data), function(i) find_past_district_electoral_data(data[i,]), mc.cores = detectCores()) |> bind_rows()

information1 <- lapply(1:nrow(data), function(i) find_last_election_data_for_candidate(data[i,])) |> bind_rows()
information2 <- lapply(1:nrow(data), function(i) find_current_district_electoral_data(data[i,])) |> bind_rows()
information3 <- lapply(1:nrow(data), function(i) find_past_district_electoral_data(data[i,])) |> bind_rows()

information1 <- information1 |> rename_with(~paste0("cand_prev_", .x))
information2 <- information2 |> rename_with(~paste0("district_cand_current_", .x))
information3 <- information3 |> rename_with(~paste0("distr_prev_", .x))
together <- bind_cols(information1, information2, information3)

data <- data |> bind_cols(together)
# write to csv
write_csv2(data, 'data/interim_data/elections_with_electoral_characteristics.csv')
