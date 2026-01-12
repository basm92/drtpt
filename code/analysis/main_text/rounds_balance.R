# candidate characteristics in various rounds
library(tidyverse); library(tinytable)
source('code/analysis/regression_tools.R')

# Make a list of all variables to consider
vars <- c(
  # Personal 
  "party_liberal",
  "party_protestant",
  "party_catholic", 
  "party_socialist",
  "year(gebdatum)",
  "before_ek_dum",
  "before_prov_pol_dum",
  "before_city_pol_dum",
  "before_judicial_dum",
  "before_bedrijf_dum",
  # Election
  "year",
  "log(opkomst)",
  "log(kiesdrempel)",
  "log(omvang_electoraat)",
  # District
  "log(1+total_population)",
  "industry",
  "agriculture",
  "services",
  "log(1+vermogen_tax)", 
  "log(1+income_tax)",
  "catholic_pct",
  "hervormd_pct",
  # Birthplace characteristics
  "bp_industry",
  "bp_agriculture",
  "bp_services",
  "bp_catholic_pct",
  "bp_hervormd_pct",
  "bp_dist_to_hague"
  )

# Create all combinations
combinations <- tidyr::expand_grid(
  variable = vars,
  round = 1:5
)

# Map over the combinations
long_df <- pmap(combinations, 
  ~ create_balance_statistic(
    data, 
    variable = !!rlang::parse_expr(..1),  # Changed from sym() to parse_expr()
    round = ..2,
    try = 0
  ) |>
    rename(mean = starts_with("mean_"), 
           sd = starts_with("sd_")) |>
    mutate(variable = ..1, round = ..2)
) |>
  bind_rows() |>
  relocate(variable, round)

p_values <- long_df |>
  group_split(variable) |>
  map_df(~ tibble(p_values = f_test_from_summary(means=.x$mean, sds=.x$sd, ns=.x$nobs)$p_value,
                  variable = unique(.x$variable))) 

sround <- function(number, decimals) {
  sprintf(paste0("%.", decimals, "f"), number)
}

long_df |>
  mutate(stat = paste0(sround(mean, 3), " (", sround(sd, 3), ")")) |>
  select(variable, round, stat) |>
  pivot_wider(names_from=round, values_from=stat) |>
  left_join(p_values, by="variable") |>
  mutate(`$p$-val.`=stars(sround(p_values, 3))) |>
  select(-p_values) |>
  mutate(variable = implement_variable_names(variable)) |>
  rename(`Variable/Round`=variable) |>
  datasummary_df(
    title = "Candidate Characteristics by Election Round\\label{tab:rounds_balance}",
    notes="The Table contains means and standard deviations (between brackets) for various candidate characteristics, separated by election round. The last column shows the p-value of an F-test for a statistical difference in means. Significance levels: *: p $<$ 0.1, **: p $<$ 0.05, ***: p $<$ 0.01.",
    width = c(0.38, 0.12, 0.12, 0.12, 0.12, 0.12, 0.12)
  ) |>
  group_tt(
    i=list(
      "Panel A: Personal Characteristics"=1, 
      "Panel B: Electoral Characteristics"=11, 
      "Panel C: District Characteristics"=15,
      "Panel D: Birthplace Characteristics"=23)
    ) |>
  style_tt(
      i = 1:32,
      j = 2:7,
      align = "r"
    ) |>
  style_tt("~groupi", j=1, indent=1.5) |>
  style_tt(fontsize = 0.8) |> 
  theme_latex(resize_width=0.6, resize_direction='both') |>
  save_tt("./tables/rounds_balance.tex", overwrite=TRUE)
  
 