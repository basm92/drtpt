#bandwidth_exploration
#robustness_dynamic_results_free_bw.R
library(tinytable)
source('./code/analysis/regression_tools.R')

# Import the electoral margin data (unnecessary in the main data set) and control variable settings
fe=c('district', 'party_simple', 'decade')

# Table settings
notes <- "Dynamic Regression Discontinuity (RD) estimates of 
the financial returns to serving additional terms in the Lower House. 
The dependent variable is log(1 + net wealth). 'ITT' (Intent-to-Treat) is the raw RD estimate 
at the $\\tau$-th election. 'ATT' (Average Treatment Effect on the Treated) is the 
ceteris paribus effect of the τ-th term, correcting for future 
incumbency advantages (following \\citep{cellini2010value}, assuming t*=5). 
Estimates are from a local linear RD with the optimal bandwidth selection,  
conditional on party, decade, and district fixed effects. 
Standard errors for the ATT are calculated via the delta method. 
Significance levels: * p < 0.10, ** p < 0.05, *** p < 0.01."
notes <- notes |> str_remove_all("\n")

panels <- map(c(0.07, 0.15, 0.20, 0.3, 0.35), ~ {
  estimate <- compute_itt_and_att(data, 
    dv='log(1+nw0_deflated)', 
    t_star=5,
    h=.x, # vary this
    ie='trad',
    fe=fe,
    cluster='naam')
  
  table <- make_itt_att_panel(estimate)
  return(table)
  }
)


bind_rows(panels) |>
  datasummary_df(title = "Estimates of the Returns to Politics\\label{tab:robustness_dynamic_results_bandwidth}", 
                 notes=notes) |>
  group_tt(i=list("Panel A: Bandwidth 0.07"=1,
                  "Panel B: Bandwidth 0.15"=10, 
                  "Panel C: Bandwidth 0.20"=19,
                  "Panel D: Bandwidth 0.30"=28,
                  "Panel E: Bandwidth 0.35"=37)) |>
  theme_latex(resize_width=0.55, resize_direction = "both") |>
  style_tt("~groupi", indent=1) |>
  style_tt(j=1:6, fontsize=0.8) |>
  save_tt("./tables/robustness_dynamic_results_bandwidth.tex", overwrite=T)
