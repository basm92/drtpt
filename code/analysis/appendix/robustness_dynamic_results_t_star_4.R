#dynamic_results.R
library(tinytable)
source('./code/analysis/regression_tools.R')

# Import the electoral margin data (unnecessary in the main data set) and control variable settings
fe=c('district', 'party_simple', 'decade')

# Table settings
notes <- "Table showing coefficient estimates of the \\{1, \\dots, $t^*$\\}'th period of political activity 
on Personal Wealth under $t^{*}=4$. All the ATT coefficients are derived and 
recursively computed from ITT coefficients, which are in turn estimated using the 
methodology in \\citep{cattaneo2019practical}. 
Standard errors for the ATT estimates are derived using the delta method.
The estimates are conditional on party, decade and district fixed effects. *: p $<$ 0.10, **: p $<$ 0.05, ***: p $<$ 0.01."
notes <- notes |> str_remove_all("\n")


dynamic_results <- compute_itt_and_att(data, 
  dv='log(1+nw0_deflated)', 
  t_star=4,
  h=0.10,
  ie='nwun',
  fe=fe, 
  control_variables=NULL,
  cluster='naam')

make_itt_att_panel(dynamic_results) |>
  datasummary_df(title = "Estimates of the Returns to Politics\\label{tab:robustness_dynamic_results_t_star_4}", 
                 notes=notes, 
                 add_rows = as_tibble_row(c("FE", rep("Yes", 4)), .name_repair = 'unique')) |>
  style_tt(i=4, line="b", line_width = 0.05, line_color='black') |>
  theme_tt('resize', direction='both', width=0.9) |>
  save_tt("./tables/robustness_dynamic_results_t_star_4.tex", overwrite=T)

