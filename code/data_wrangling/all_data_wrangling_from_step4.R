library(purrr)

files_dw <- c(
  './code/data_wrangling/4_add_election_history.R',
  './code/data_wrangling/5_add_career_variables.R',
  './code/data_wrangling/6_add_district_characteristics.R',
  './code/data_wrangling/7_add_birthplace_characteristics.R',
  './code/data_wrangling/8_add_party_affiliation.R',
  './code/data_wrangling/9_add_electoral_characteristics_person.R',
  './code/data_wrangling/10_add_parental_wealth.R',
  './code/data_wrangling/11_add_lifespan_and_misc.R',
  './code/data_wrangling/12_add_past_margins.R'
)

walk(files_dw, ~ source(.x, local = new.env()))

# and run all table scripts
files <- list.files('./code/analysis/', full.names = TRUE,
                    pattern = "covariate|descript|dynamic|graph|heterogeneity|placebo|results_numb|robustness")

map(files, ~ source(.x))

