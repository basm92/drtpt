#3_deflate_wealth_add_birthdeathinfo

## Import elections
elections <- read_csv2('./data/interim_data/elections_with_wealth.csv')

# Now get the date of death for non politicians
nonpols1 <- read_csv('./data/candidate_data/new_data_entry_file.csv') |> 
  select(-1) |> 
  janitor::clean_names() |>
  select(naam, gebdatum, sterfdatum, sterfplaats, vermogen, polpartij) |> 
  distinct()

nonpols2 <- read_csv('./data/candidate_data/new_data_entry_file_lessclose.csv') |> 
  janitor::clean_names() |>
  select(naam, gebdatum, sterfdatum, sterfplaats, vermogen, polpartij) |>
  distinct()

dod_nonpols <- nonpols1 |> bind_rows(nonpols2) |> 
  select(naam, sterfdatum, sterfplaats, gebdatum) |> 
  mutate(sterfdatum = dmy(sterfdatum),
         gebdatum = dmy(gebdatum),
         sterfplaats = str_remove(sterfplaats, '\\(([^)]+)\\)')) |> 
  distinct()

dod_nonpols <- dod_nonpols |>
  group_by(naam) |>
  summarize(
    gebdatum = na.omit(gebdatum)[1],
    sterfdatum = na.omit(sterfdatum)[1],
    sterfplaats = na.omit(sterfplaats)[1]
  ) |>
  ungroup()

rm(nonpols1); rm(nonpols2)

# Now for politicians
ek <- readxl::read_xlsx('./data/pdc_data/ek_1815tot1950_uu.xlsx', sheet=2) |> filter(rubriek == 3020 | rubriek == 3010)
tk <- readxl::read_xlsx('./data/pdc_data/tk_1815tot1950uu.xlsx', sheet=2) |> filter(rubriek == 3020| rubriek == 3010)
rest <- readxl::read_xlsx('./data/pdc_data/bewindslieden_1815tot1950_uu.xlsx', sheet=2) |> filter(rubriek == 3020| rubriek == 3010)

dod_pols <- bind_rows(ek, tk, rest) |> janitor::clean_names() |> distinct() 
dod_pols <- dod_pols |>
  pivot_wider(names_from = rubriek, 
              values_from = c(datum, waarde)) |> 
  rename(gebdatum = datum_3010,
         sterfdatum = datum_3020,
         gebplaats = waarde_3010,
         sterfplaats = waarde_3020) |> 
  mutate(gebdatum = dmy(gebdatum), sterfdatum = dmy(sterfdatum)) 

dod_pols <- dod_pols |>
  group_by(b1_nummer) |>
  summarize(
    gebdatum = na.omit(gebdatum)[1],
    sterfdatum = na.omit(sterfdatum)[1],
    gebplaats = na.omit(gebplaats)[1],
    sterfplaats = na.omit(sterfplaats)[1]
  ) |>
  ungroup()

# Merge these two data.frames with elections
data <- elections |>
  left_join(dod_pols,
            by = 'b1_nummer') |>
  left_join(dod_nonpols, 
            by = 'naam') |>
  mutate(sterfdatum = coalesce(sterfdatum.x, sterfdatum.y),
         gebdatum = coalesce(gebdatum.x, gebdatum.y),
         sterfplaats = coalesce(sterfplaats.x, sterfplaats.y)) |> 
  select(-contains('.x'), -contains('.y'))


## Now deflate wealth with the help of the Dutch CPI (RoROE dataset)
deflator <- readxl::read_xlsx("./data/roroe/rateofreturnoneveryting_data.xlsx", sheet = "Data") |>
  filter(iso == "NLD") |> 
  select(year, cpi) |>
  mutate(cpi_1900 = (cpi / 5.817804))


deflate_wealth <- function(row){
  jaar <- year(row$sterfdatum)
  # deflate
  cpi <- deflator |> 
    filter(year == jaar) |>
    select(cpi_1900) |>
    pull()
  
  if(length(cpi) == 0){
    cpi <- 1
  }
  
  if(is.na(row$nw0)){
    out <- NA
  } else{ 
    out <- (row$nw0)/cpi 
  }
  return(out)
}

data <- data |> 
  rowwise() |> 
  mutate(nw0_deflated = list(deflate_wealth(cur_data()))) 
data <- data |> 
  mutate(nw0_deflated = as.numeric(nw0_deflated))

write_csv2(data, './data/interim_data/elections_wealth_defl_birthdeath.csv')


