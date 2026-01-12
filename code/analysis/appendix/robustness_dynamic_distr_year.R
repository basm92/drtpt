#dynamic_results.R
library(tinytable)
source('./code/analysis/regression_tools.R')

data <- data |>
  mutate(distryear = paste0(district, year))
# Import the electoral margin data (unnecessary in the main data set) and control variable settings
fe=c('district', 'decade')

# Table settings
notes <- "Dynamic Regression Discontinuity (RD) estimates of 
the financial returns to serving additional terms in the Lower House. 
The dependent variable is log(1 + net wealth). 'ITT' (Intent-to-Treat) is the raw RD estimate 
at the $\\tau$-th election. 'ATT' (Average Treatment Effect on the Treated) is the 
ceteris paribus effect of the τ-th term, correcting for future 
incumbency advantages (following \\citep{cellini2010value}, assuming t*=5). 
Estimates are from a local linear RD with the a fixed bandwidth of 0.10,  
conditional on district x year fixed effects. 
Standard errors for the ATT are calculated via the delta method. 
Significance levels: * p $<$ 0.10, ** p $<$ 0.05, *** p $<$ 0.01."
notes <- notes |> str_remove_all("\n")


dynamic_results <- compute_itt_and_att(data , 
                                       dv='log(1+nw0_deflated)', 
                                       t_star=5,
                                       h=0.1,
                                       fe=fe, 
                                       control_variables=NULL,
                                       cluster='naam')

make_itt_att_panel(dynamic_results) |>
  datasummary_df(title = "Estimates of the Returns to Politics\\label{tab:robustness_dynamic_results_distr_year}", 
                 notes=notes, 
                 add_rows = as_tibble_row(c("FE", rep("Yes", 5)), .name_repair = 'unique')) |>
  style_tt(i=4, line="b", line_width = 0.05, line_color='black') |>
  theme_latex(resize_direction='both', resize_width=0.75) |>
  save_tt("./tables/robustness_dynamic_results_distr_year.tex", overwrite=T)

