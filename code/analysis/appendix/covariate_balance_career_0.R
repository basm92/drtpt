#placebo_tests_1 - if elected, would be second time
library(tidyverse); library(tinytable)
source('code/analysis/regression_tools.R')

notes <- c("The table contains means for various sets of variables conditioned on the absolute margin being lower than 0.2 (left panel) and lower than 0.05 (right panel). The sample is candidates who have never been elected so far. The first two columns represent the means for subsequent politicians and non-politicians respectively, and the third column shows the p-value of a Welch two-sample t-test. The last column shows the local non-parametric RD estimate, estimated by the procedure in \\cite{cattaneo2019practical}. Standard errors clustered at the district-level are shown between brackets. Significance is indicated by *: p $\\leq$ 0.1, **: p $\\leq$ 0.05, ***: p $\\leq$ 0.01.")

# pre-treatment characteristics
vars <- c(
  #"before_ek_dum",
  "before_min_dum",
  "before_burg_dum",
  "before_weth_dum",
  "before_gedep_dum",
  #"before_landeigenaar_dum",
  "before_judicial_dum",
  "before_bedrijf_dum",
  "before_gemeente_dum"
  #"cand_prev_turnout",
  #"cand_prev_vote_share"
)

table <- create_balance_table(dataset = data, 
                              variables = vars, 
                              fe=c('party_simple','district', 'decade'),
                              far=0.2, 
                              close=0.05, 
                              round = 0,
                              bandwidth=0.15)

table |>
  mutate(variable = implement_variable_names(variable)) |>
  datasummary_df(
    title = "Covariate Balance - First Round\\label{tab:covariate_balance_career_0}",
    notes=notes
  ) |>
  setNames(c("Variable", "Mean (Treated)", "Mean (Control)", "p-val.", "Mean (Treated)", "Mean (Control)", "p-val.", "RD Estimate")) |>
  group_tt(j=list(" " = 1, "Margin Within 0.2" = 2:4, "Margin Within 0.05" = 5:7, " " = 8))  |>
  theme_latex(resize_width = 0.95, resize_direction = 'both', placement='h') |>
  save_tt("./tables/covariate_balance_career_0.tex", overwrite=T)
