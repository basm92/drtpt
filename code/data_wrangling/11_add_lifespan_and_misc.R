# 11_add_lifespan_and_misc
library(tidyverse); library(parallel); reorder <- FALSE
data <- read_csv2('./data/interim_data/elections_with_parental_wealth.csv')

# Implement a couple of variables and correct negative net wealth to zero net wealth
data <- data |> 
  mutate(neg_nw0 = if_else(nw0 < 0, 0, nw0),
         neg_nw0_deflated = if_else(nw0_deflated < 0, 0, nw0_deflated),
         lifespan = as.numeric(as.period(sterfdatum - verkiezingdatum)/years(1)),
         wealth_per_lifespan_unit = nw0_deflated / lifespan,
         age_at_election = year(verkiezingdatum) - year(gebdatum)) |>
  mutate(lifespan = if_else(lifespan < 0, NA_real_, lifespan))

# Implement decadal dummies
data <- data |>
  mutate(decade = case_when(year < 1850 ~ "1850",
                            between(year, 1850, 1870) ~ "1850-1870",
                            between(year, 1870, 1890) ~ "1870-1890",
                            between(year, 1890, 1920) ~ "1890-1920"))

# Add a couple of extra variable definitions based on others
data <- data |>
  mutate(party_protestant = if_else(party_granular == "protestant", 1, 0),
         party_liberal = if_else(party_granular == "liberal", 1, 0),
         party_catholic = if_else(party_granular == "catholic", 1, 0),
         party_socialist = if_else(party_granular == "socialist", 1, 0)) 

data <- data |>
  mutate(non_pol_dum = if_else(eigenaar_dum == 1 | bedrijf_dum == 1 | judicial_dum == 1, 1, 0),
         before_non_pol_dum = if_else(before_eigenaar_dum == 1 | before_bedrijf_dum == 1 | before_judicial_dum == 1, 1, 0),
         non_pol_dur = sum(eigenaar_dur, bedrijf_dur, judicial_dur)
         )

# Clustering var
data <- data |>
  mutate(distryear = paste0(district, year))

# Add next newspaper and candidacy dummies for robustness analyses:
data <- data |> 
  mutate(rec = if_else(rec_ar == 1 | rec_soc == 1 | rec_lib == 1 | rec_kath == 1, 1, 0))


# Add variables for incumbent government party
government_color <- read_csv2('./data/election_data/government_color.csv')

find_incumbent_government <- function(row) {
  date <- row$verkiezingdatum
  typ <- row$type
  part <- row$party_simple
  
  if(is.element(typ, c("algemeen", "algemeen/enkelvoudig"))){
    gov_col <- government_color |>
      filter(Aantreden > date) |>
      slice_min(Aantreden, n = 1) |> 
      pull(category_government)
    
    
  } else{
    
    gov_col <- government_color |>
      filter(Aantreden < date) |>
      slice_max(Aantreden, n = 1) |>
      pull(category_government)
    
  }
  
  incumbent <- if_else(part == gov_col, 1, 0)
  return(incumbent)
}

# Recommended
are_you_candidate_in_next_election <- function(row, df){
  name_of_candidate <- row$naam_enc
  verk_dat <- row$verkiezingdatum
  distr <- row$district
  
  # Find the next election date
  next_verk_dat <- df |>
    filter(is.element(type, c("algemeen",
                              "periodiek", 
                              "algemeen/enkelvoudig")),
           district == distr,
           verkiezingdatum > verk_dat) |>
    slice_min(verkiezingdatum, n = 1) |>
    pull(verkiezingdatum) |> 
    unique()
  
  # Find out whether candidate participates in this election
  number_rows <- df |> 
    filter(is.element(verkiezingdatum, next_verk_dat),
           naam_enc == name_of_candidate
    ) |>
    nrow()
  
  out <- if_else(number_rows > 0, 1, 0)
  return(out)
  
}

# Recommended + candidate
are_you_recommended_and_candidate_in_next_election <- function(row, df){
  name_of_candidate <- row$naam_enc
  verk_dat <- row$verkiezingdatum
  distr <- row$district
  
  # Find the next election date
  next_verk_dat <- df |>
    filter(is.element(type, c("algemeen",
                              "periodiek", 
                              "algemeen/enkelvoudig")),
           district == distr,
           verkiezingdatum > verk_dat) |>
    slice_min(verkiezingdatum, n = 1) |>
    pull(verkiezingdatum) |> 
    unique()
  
  # Find out whether candidate participates in this election and is recommended
  number_rows <- df |> 
    filter(is.element(verkiezingdatum, next_verk_dat),
           naam_enc == name_of_candidate,
           rec == 1
    ) |>
    nrow()
  
  out <- if_else(number_rows > 0, 1, 0)
  return(out)
  
}

df <- data
# parallel
#information1 <- mclapply(1:nrow(data), function(i) find_incumbent_government(data[i,]), mc.cores = detectCores()) |> reduce(c)
#information2 <- mclapply(1:nrow(data), function(i) are_you_candidate_in_next_election(data[i,], df), mc.cores = detectCores()) |> reduce(c)
#information3 <- mclapply(1:nrow(data), function(i) are_you_recommended_and_candidate_in_next_election(data[i,], df), mc.cores = detectCores()) |> reduce(c)

#non-parallel
information1 <- lapply(1:nrow(data), function(i) find_incumbent_government(data[i,])) |> reduce(c)
information2 <- lapply(1:nrow(data), function(i) are_you_candidate_in_next_election(data[i,], df)) |> reduce(c)
information3 <- lapply(1:nrow(data), function(i) are_you_recommended_and_candidate_in_next_election(data[i,], df)) |> reduce(c)


together <- tibble(incumbent=information1, candidate_next_election=information2, recommended_next_election=information3)

data <- data |>
  bind_cols(together)

# Reorder the variables
if(reorder){
data <- data |>
  relocate(c(naam, naam_enc, aanbevolen_door, rec, contains('rec_'), district, verkiezingdatum, year,
             number, type, b1_nummer, contains('aantal'), procentueel, omvang_electoraat,
             opkomst, kiesdrempel,  avg_yod, are_you_winner, ntun, nwun, ntslw, 
             age_at_election, contains('geb'), contains('sterf'), starts_with('party'), margin, broad_margin,
             re,  dugobo, fogobo, duprbo, foprbo, dush, fosh, cash, misc, debt, ta11, tl11, nw11, ta0, tl0, nw0,
             nw0_deflated, starts_with('neg'), lifespan, wealth_per_lifespan_unit, inheritance,
             agriculture, sum_agriculture, services, sum_services, industry, sum_industry, 
             total_pers_taxes, vermogen_tax, income_tax, catholics, catholic_pct, hervormd, hervormd_pct, geref, geref_pct,
             total_population, weighted_lit_rate, after_party_formation,  starts_with('bp'), 
             starts_with('dist'), starts_with('cand'), starts_with('attempt'), recommended_next_election, candidate_next_election, ends_with('dum'), ends_with('dur'), 
             everything()))
}

# Finally, write to csv
data |> write_csv2('./data/interim_data/elections_with_lifespan_and_misc.csv')
