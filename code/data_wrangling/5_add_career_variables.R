#5_add_other_career_variables
# Career paths
library(tidyverse); library(parallel)
# Now for politicians
ek <- readxl::read_xlsx('./data/pdc_data/ek_1815tot1950_uu.xlsx', sheet=2) |> filter(rubriek==3500)
tk <- readxl::read_xlsx('./data/pdc_data/tk_1815tot1950uu.xlsx', sheet=2) |>  filter(rubriek == 3500)
rest <- readxl::read_xlsx('./data/pdc_data/bewindslieden_1815tot1950_uu.xlsx', sheet=2) |>  filter(rubriek == 3500)

dod_pols <- bind_rows(ek, tk, rest) |> janitor::clean_names() |> distinct() 
dod_pols <- dod_pols |> 
  mutate(datum = str_replace_all(datum, "00-", "01-"), 
         datum = str_replace_all(datum, "-00-", "-01-"))

dod_pols <- dod_pols |>
  separate(datum, into = c("from", "to"), sep="/") |>
  mutate(to = if_else(to == "", NA, to),
         from = if_else(from == "", NA, from)) |>
  mutate(from = dmy(from), to = dmy(to))

data <- read_csv2('data/interim_data/elections_with_history.csv')


# Eerste Kamer, Minister, Burgermeester, Wethouder, Gedeputeerde/Provinciale Staten, gemeenteraad, N.V. 
find_career_paths <- function(row){
  no <- row$b1_nummer
  verkdat <- row$verkiezingdatum
  
  out <- dod_pols |>
    filter(b1_nummer == no, from > verkdat) |>
    summarize(
      ek_dum = max(if_else(str_detect(waarde, "Eerste Kamer"), 1, 0)),
      min_dum = max(if_else(str_detect(waarde, "minister"), 1, 0)),
      burg_dum = max(if_else(str_detect(waarde, "burgem"), 1, 0)),
      weth_dum = max(if_else(str_detect(waarde, "wethouder"), 1, 0)),
      gedep_dum = max(if_else(str_detect(waarde, "gedeputeerde|Gedeputeerde"), 1, 0)),
      provinc_dum = max(if_else(str_detect(waarde, "Provinciale Staten"), 1, 0)),
      gemeente_dum = max(if_else(str_detect(waarde, "gemeenteraad"), 1, 0)),
      bedrijf_dum = max(if_else(str_detect(waarde, "N.V."), 1, 0)),
      advocaat_dum = max(if_else(str_detect(waarde, "advoca"), 1, 0)),
      landeigenaar_dum = max(if_else(str_detect(waarde, "landeigen"), 1, 0)),
      eigenaar_dum = max(if_else(str_detect(waarde, "eigenaar"), 1, 0)),
      rechter_dum = max(if_else(str_detect(waarde, "raadsheer|rechter"), 1, 0)),
      rvs_mvs_dum = max(if_else(str_detect(waarde, "Raad van State"), 1, 0))
    )
      
  return(out)
}

information <- mclapply(1:nrow(data), function(i) find_career_paths(data[i,]), mc.cores = detectCores())
information <- information |> bind_rows()
information <- information |> 
  mutate(across(everything(), ~ if_else(is.infinite(.x), 0, .x)))
data <- data |>
  bind_cols(information)


# Compute the (change in) careers before participating in the election
find_change_career_paths <- function(row){
  no <- row$b1_nummer
  verkdat <- row$verkiezingdatum
  
  out <- dod_pols |>
    filter(b1_nummer == no, from < verkdat) |>
    summarize(
      before_ek_dum = max(if_else(str_detect(waarde, "Eerste Kamer"), 1, 0)),
      before_min_dum = max(if_else(str_detect(waarde, "minister"), 1, 0)),
      before_burg_dum = max(if_else(str_detect(waarde, "burgem"), 1, 0)),
      before_weth_dum = max(if_else(str_detect(waarde, "wethouder"), 1, 0)),
      before_gedep_dum = max(if_else(str_detect(waarde, "gedeputeerde|Gedeputeerde"), 1, 0)),
      before_provinc_dum = max(if_else(str_detect(waarde, "Provinciale Staten"), 1, 0)),
      before_gemeente_dum = max(if_else(str_detect(waarde, "gemeenteraad"), 1, 0)),
      before_bedrijf_dum = max(if_else(str_detect(waarde, "N.V."), 1, 0)),
      before_advocaat_dum = max(if_else(str_detect(waarde, "advoca"), 1, 0)),
      before_landeigenaar_dum = max(if_else(str_detect(waarde, "landeigen"), 1, 0)),
      before_eigenaar_dum = max(if_else(str_detect(waarde, "eigenaar"), 1, 0)),
      before_rechter_dum = max(if_else(str_detect(waarde, "raadsheer|rechter"), 1, 0))
    )
  
  return(out)
}

information2 <- mclapply(1:nrow(data), function(i) find_change_career_paths(data[i,]), mc.cores = detectCores())
information2 <- information2 |> bind_rows()
information2 <- information2 |> 
  mutate(across(everything(), ~ if_else(is.infinite(.x), 0, .x)))

data <- data |>
  bind_cols(information2)

data <- data |>
  rowwise() |> 
  mutate(politics_dum = if_else(sum(ek_dum, min_dum, burg_dum, weth_dum, gedep_dum, provinc_dum) > 0, 1, 0),
         before_politics_dum = if_else(sum(before_ek_dum, before_min_dum, before_burg_dum, before_weth_dum, before_gedep_dum, before_provinc_dum) > 0, 1, 0),
         judicial_dum = if_else(sum(advocaat_dum, rechter_dum) > 0, 1, 0),
         before_judicial_dum = max(before_advocaat_dum, before_rechter_dum),
         nat_pol_dum = max(ek_dum, min_dum),
         before_nat_pol_dum = max(before_ek_dum, before_min_dum),
         city_pol_dum = max(weth_dum, burg_dum),
         before_city_pol_dum = max(before_weth_dum, before_burg_dum),
         prov_pol_dum = max(provinc_dum, gedep_dum),
         before_prov_pol_dum = max(before_provinc_dum, before_gedep_dum),
         entrepreneur_dum = max(bedrijf_dum, eigenaar_dum),
         before_entrepreneur_dum = max(before_bedrijf_dum, before_eigenaar_dum)) |>
  ungroup()


# Next, find career durations:
find_duration <- function(df, string){
  df |>
    filter(str_detect(waarde, string)) |>
    mutate(tenure = to - from) |>
    summarize(duration = sum(tenure, na.rm=TRUE)) |>
    pull(duration)
}

find_career_durations <- function(row){
  no <- row$b1_nummer
  verkdat <- row$verkiezingdatum
  
  relevant_data <- dod_pols |>
    filter(b1_nummer == no, from > verkdat) 
  
  out <- data.frame(
      #tk_dur  = find_duration(relevant_data, "Tweede Kamer"),
      #ek_dur = find_duration(relevant_data, "Eerste Kamer"),
      min_dur = find_duration(relevant_data, "minister"),
      burg_dur = find_duration(relevant_data, "burgem"),
      weth_dur = find_duration(relevant_data, "wethouder"),
      gedep_dur = find_duration(relevant_data, "gedeputeerde|Gedeputeerde"),
      provinc_dur = find_duration(relevant_data, "Provinciale Staten"), 
      gemeente_dur = find_duration(relevant_data, "gemeenteraad"), 
      bedrijf_dur = find_duration(relevant_data, "N.V."),
      advocaat_dur = find_duration(relevant_data, "advoca"), 
      landeigenaar_dur = find_duration(relevant_data, "landeigen"), 
      eigenaar_dur = find_duration(relevant_data, "eigenaar"),
      rechter_dur = find_duration(relevant_data, "raadsheer|rechter")
    )
  
  return(out)
}

#information3 <- mclapply(1:nrow(data), function(i) find_career_durations(data[i,]), mc.cores = detectCores())
information3 <- lapply(1:nrow(data), function(i) find_career_durations(data[i,]))
information3 <- information3 |> bind_rows()
information3 <- information3 |> 
  mutate(across(everything(), as.numeric))
data <- data |>
  bind_cols(information3)


# Do duration a bit better now
## First, Lower House
tk <- readxl::read_xlsx('./data/pdc_data/tk_1815tot1950uu.xlsx', sheet=2) |>  filter(rubriek == 3500)
tk <- tk |>  mutate(datum = str_replace_all(datum, "00-", "01-"), 
          datum = str_replace_all(datum, "-00-", "-01-"))
tk <- tk |>
   separate(datum, into = c("from", "to"), sep="/") |>
   mutate(to = if_else(to == "", NA, to),
          from = if_else(from == "", NA, from)) |>
   mutate(from = dmy(from), to = dmy(to))


tk_total_dur <- tk |>
  filter(str_detect(waarde, "lid Tweede Kamer der")) |>
  mutate(tenure = to - from)

tk_total_dur <- tk_total_dur |>
  janitor::clean_names() |>
  group_by(b1_nummer) |>
  summarize(tk_total_duration = sum(tenure,na.rm=T))

data <- data |> 
  left_join(tk_total_dur, by='b1_nummer') 
data <- data |>
  mutate(tk_total_duration = if_else(is.na(tk_total_duration), 0, as.numeric(tk_total_duration)))

## Then, Upper House
ek <- readxl::read_xlsx('./data/pdc_data/ek_1815tot1950_uu.xlsx', sheet=2) |>  filter(rubriek == 3500)
ek <- ek |>  mutate(datum = str_replace_all(datum, "00-", "01-"), 
          datum = str_replace_all(datum, "-00-", "-01-"))
ek <- ek |>
   separate(datum, into = c("from", "to"), sep="/") |>
   mutate(to = if_else(to == "", NA, to),
          from = if_else(from == "", NA, from)) |>
   mutate(from = dmy(from), to = dmy(to))


ek_total_dur <- ek |>
  filter(str_detect(waarde, "lid Eerste Kamer der")) |>
  mutate(tenure = to - from)

ek_total_dur <- ek_total_dur |>
  janitor::clean_names() |>
  group_by(b1_nummer) |>
  summarize(ek_total_duration = sum(tenure,na.rm=T))

data <- data |> 
  left_join(ek_total_dur, by='b1_nummer') 
data <- data |>
  mutate(ek_total_duration = if_else(is.na(ek_total_duration), 0, as.numeric(ek_total_duration)))


# Some post-processing
data <- data |>
  mutate(nat_pol_dur = tk_total_duration + ek_total_duration,
         prov_pol_dur = gedep_dur + provinc_dur,
         city_pol_dur = weth_dur + burg_dur,
         judicial_dur = rechter_dur + advocaat_dur)

# export again
write_csv2(data, './data/interim_data/elections_with_careers.csv')

