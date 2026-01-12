#helper_match_elected_individuals_to_b1_nummer

# 1. Import the data.frame
elected_individuals <- read_delim('./data/election_data/elected_individuals.csv')|> 
  janitor::clean_names() |>
  mutate(fullname = str_squish(paste0(voornaam, ' ', achternaam)),
         date = lubridate::dmy(paste0(dag,'-', maand, '-', jaar))) |>
  mutate(name_for_matching =  str_remove_all(fullname, 'jhr\\.|mr\\.|jhr\\.mr\\.|dr\\.|dr\\.mr\\.|mr\\. ') |> str_squish(),
         index = row_number())

tk <- readxl::read_xlsx('./data/pdc_data/tk_1815tot1950uu.xlsx', sheet=1) |>
  janitor::clean_names() |>
  mutate(name_for_matching = str_squish(paste(voorletters, achternaam))) |>
  select(b1_nummer, name_for_matching)

# 2. Find the mr. etc. and find exact matches
test <- left_join(elected_individuals, tk, by = 'name_for_matching') 

counts <- test |>
  group_by(index) |>
  summarize(double_match = length(unique(b1_nummer)),
            no_match = max(if_else(is.na(b1_nummer), 1, 0)))

test <- test |>
  left_join(counts, by='index')

## If double match == 2, set b1_nummer to NA
test <- test |> 
  mutate(b1_nummer = if_else(double_match == 2, NA, b1_nummer),
         no_match = if_else(double_match == 2, 1, no_match)) |>
  select(-index) |> 
  distinct()

## Now everything that is exactly matched is matched, the remaining should be done by hand
#write_csv2(test, "./data/election_data/elected_individuals_matched_with_b1_nummer.csv")
# 3. Remaining matches can be done manually
## Remember that all of them should have a match as these are all politicians

