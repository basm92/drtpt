# covariate_balance_1 (if elected, second period of tenure)
library(tidyverse); library(tinytable)
source('code/analysis/regression_tools.R')

notes <- c("The table contains means for various sets of variables conditioned on the absolute margin being lower than 0.2 (left panel) and lower than 0.05 (right panel). The sample is candidates who have been elected once so far. The first two columns represent the means for subsequent politicians and non-politicians respectively, and the third column shows the p-value of a Welch two-sample t-test. The last column shows the local non-parametric RD estimate, estimated by the procedure in \\cite{cattaneo2019practical}. Standard errors clustered at the district-level are shown between brackets. Significance is indicated by *: p $\\leq$ 0.1, **: p $\\leq$ 0.05, ***: p $\\leq$ 0.01.")

vars <- c(
  # Personal characteristics
  "rec_lib",
  "rec_soc",
  "rec_ar",
  "rec_kath",
  "year(gebdatum)",
  #"before_ek_dum",
  "before_prov_pol_dum",
  "before_city_pol_dum",
  "before_judicial_dum",
  "before_bedrijf_dum",
  # Election characteristics
  "year",
  "district_cand_current_turnout",
  "log(kiesdrempel)",
  "log(omvang_electoraat)",
  # District characteristics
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

# First period covariate balance
table <- create_balance_table(dataset = data, 
  variables = vars, 
  fe=c('party_simple','district', 'decade'),
  far=0.2, 
  close=0.05, 
  round = 1,
  bandwidth=0.2)

table |>
  mutate(variable = implement_variable_names(variable)) |>
  datasummary_df(
    title = "Covariate Balance - Second Round\\label{tab:covariate_balance_1}",
    notes=notes
    ) |>
  setNames(c("Variable", "Mean (Treated)", "Mean (Control)", "p-val.", "Mean (Treated)", "Mean (Control)", "p-val.", "RD Estimate")) |>
  group_tt(i=list("Personal Characteristics"=1, "Electoral Characteristics"=10, "District Characteristics"=14, "Birthplace Characteristics"=22)) |>
  group_tt(j=list(" " = 1, "Margin Within 0.2" = 2:4, "Margin Within 0.05" = 5:7, " " = 8))  |>
  theme_latex(resize_width = 0.95, resize_direction = 'both', placement='h') |>
  style_tt("~groupi", j=1, indent=1.5) |>
  save_tt("./tables/covariate_balance_1.tex", overwrite=T)


