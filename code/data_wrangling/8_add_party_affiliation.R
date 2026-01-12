#8_add_party_affiliation
library(tidyverse); library(parallel)
data <- read_csv2('./data/interim_data/elections_with_birthplace_characteristics.csv')
## two classifications: one 4-way (cath, prot, lib, soc), one 3-way (conf, lib, soc)
tk <- readxl::read_xlsx("./data/pdc_data/tk_1815tot1950uu.xlsx") |>
  janitor::clean_names() |> 
  select(b1_nummer, contains('partij'))

ek <- readxl::read_xlsx("./data/pdc_data/ek_1815tot1950_uu.xlsx") |> 
  janitor::clean_names() |> 
  select(b1_nummer, contains('partij'))

rest <- readxl::read_xlsx("./data/pdc_data/bewindslieden_1815tot1950_uu.xlsx") |> 
  janitor::clean_names() |> 
  select(b1_nummer, contains('partij'))

all_together <- bind_rows(tk, ek, rest) |> 
  group_by(b1_nummer) |> 
  summarize(party = paste(unique(partij_en_fractie_s), collapse = ";"))
rm(rest); rm(ek); rm(tk)

all_together <- all_together |> 
  rename(partij_en_fractie_s = party)

# implement the two party divisions
all_together <- all_together |>
  mutate(
    party_granular =  case_when(
      stringr::str_detect(partij_en_fractie_s, 'liberaal|Liberaal|Lib|lib|Thorb|Takk') ~ "liberal",
      stringr::str_detect(partij_en_fractie_s, "RK|Rooms|Katholiek|katholiek|kath|conservatief (katholiek)|RKSP|Schaep|Bahl") ~ "catholic",
      stringr::str_detect(partij_en_fractie_s, "Prot|ARP|CHU|Anti-Rev|anti|cons|AR|Christ|christ|a.r.|onafhankelijk c.h.") ~ "protestant",
      stringr::str_detect(partij_en_fractie_s, "VDB|Vrije Demo|Socia|Soc|Comm|SDAP|Arbeid|Radi|vrijz|Vrijz|CPN|CPH") ~ "socialist",
      stringr::str_detect(partij_en_fractie_s, "neutral|Neutral") ~ "neutral",
      TRUE ~ "unknown"
    )
  )

all_together <- all_together |>
  mutate(
    party_simple = case_when(
      stringr::str_detect(partij_en_fractie_s, 'liberaal|Liberaal|Lib|lib|Thorb|Takk') ~ "liberal",
      stringr::str_detect(partij_en_fractie_s, "RK|Rooms|Katholiek|katholiek|kath|conservatief (katholiek)|RKSP|Schaep|Bahl|Prot|ARP|CHU|Anti-Rev|anti|cons|AR|Christ|christ|a.r.|onafhankelijk c.h.") ~ "confessional",
      stringr::str_detect(partij_en_fractie_s, "VDB|Vrije Demo|Socia|Soc|Comm|SDAP|Arbeid|Radi|vrijz|Vrijz|CPN|CPH") ~ "socialist",
      stringr::str_detect(partij_en_fractie_s, "neutral|Neutral") ~ "neutral",
      TRUE ~ "unknown"
    )
  )

# Add this to the dataset
data <- data |> left_join(all_together, by = 'b1_nummer') |> 
  select(-partij_en_fractie_s)
data <- data |>
  mutate(across(party_simple:party_granular, ~ if_else(is.na(.x), "unknown", .x)))

# Provide categories for newspaper recommendations
data <- data |> 
  mutate(rec_ar = case_when(stringr::str_detect(aanbevolen_door, "^AR|^VA|^NC|^NH|^FCH|^OCH|^CH") ~ 1, 
                   is.na(aanbevolen_door) ~ 0,
                   TRUE~  0),
         rec_kath = case_when(stringr::str_detect(aanbevolen_door, "^Ka|^KD|^DT") ~ 1,
                     is.na(aanbevolen_door) ~ 0,
                     TRUE~ 0),
         rec_lib = case_when(stringr::str_detect(aanbevolen_door, "Lib|VL|AH") ~ 1,
                    is.na(aanbevolen_door) ~ 0,
                    TRUE~ 0),
         rec_soc = case_when(stringr::str_detect(aanbevolen_door, "Rad|Soc|SDAP|SDP|CSt") ~ 1,
                    is.na(aanbevolen_door) ~ 0,
                    TRUE~ 0))


# Variables which indicate whether the election happens before or after your party's formation
# Founding date ARP: 03-04-1879 (dd-mm-yyyy)
# Founding date Liberale Unie: 04-03-1885 
# Founding date ABRK: 15-10-1904
# Founding date SDAP: 26-08-1894
data <- data |> 
  mutate(after_party_formation = case_when(
    (rec_ar == 1 | party_granular == "protestant") & verkiezingdatum > dmy("03-04-1879") ~ 1,
    (rec_kath == 1 | party_granular == "catholic") & verkiezingdatum > dmy("15-10-1904") ~ 1,
    (rec_lib == 1 | party_granular == "liberal") & verkiezingdatum > dmy("04-03-1885") ~ 1,
    (rec_soc == 1 | party_granular == "socialist") & verkiezingdatum > dmy("26-08-1894") ~ 1,
    (rec_ar == 1 | party_granular == "protestant") & verkiezingdatum < dmy("03-04-1879") ~ 0,
    (rec_kath == 1 | party_granular == "catholic") & verkiezingdatum < dmy("15-10-1904") ~ 0,
    (rec_lib == 1 | party_granular == "liberal") & verkiezingdatum < dmy("04-03-1885") ~ 0,
    (rec_soc == 1 | party_granular == "socialist") & verkiezingdatum < dmy("26-08-1894") ~ 0,
  ))

# Function to calculate after_party_formation
calculate_after_party_formation <- function(data, ar_date, kath_date, lib_date, soc_date) {
  data |>
    mutate(after_party_formation = case_when(
      (rec_ar == 1 | party_granular == "protestant") & verkiezingdatum > ar_date ~ 1,
      (rec_kath == 1 | party_granular == "catholic") & verkiezingdatum > kath_date ~ 1,
      (rec_lib == 1 | party_granular == "liberal") & verkiezingdatum > lib_date ~ 1,
      (rec_soc == 1 | party_granular == "socialist") & verkiezingdatum > soc_date ~ 1,
      (rec_ar == 1 | party_granular == "protestant") & verkiezingdatum < ar_date ~ 0,
      (rec_kath == 1 | party_granular == "catholic") & verkiezingdatum < kath_date ~ 0,
      (rec_lib == 1 | party_granular == "liberal") & verkiezingdatum < lib_date ~ 0,
      (rec_soc == 1 | party_granular == "socialist") & verkiezingdatum < soc_date ~ 0,
      TRUE ~ NA_integer_
    ))
}

# Example usage
data <- data |>
  calculate_after_party_formation(
    dmy("03-04-1879"),
    dmy("15-10-1904"),
    dmy("04-03-1885"),
    dmy("26-08-1894")
  )


# Export to .csv
data |> write_csv2('data/interim_data/elections_with_party_affiliation.csv')



