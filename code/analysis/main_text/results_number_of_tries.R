#results_number_of_tries.R
source('code/analysis/regression_tools.R'); library(tinytable)

# Estimate the models from t=1, .., 5
models <- map(1:5, ~ {
  rdd(data,
    dv='log(1+nw0_deflated)',
    round=.x,
    try=0,
    h=0.10,
    winsorize=T,
    fixed_effects=c("district","party_simple", "decade"), 
    preferred_margin="broad",
    cluster = 'naam',
    kernel='uniform',
    cutoff=0)
}
)

notes <- "Dynamic Regression Discontinuity (RD) estimates of 
the financial returns to serving additional terms in the Lower House. 
The dependent variable is log(1 + net wealth). The estimates represent the raw RD estimates 
at the $\\tau$-th election. Estimates are from a local linear RD with a fixed bandwidth of 0.10, 
conditional on party, decade, and district fixed effects. 
Significance levels: * p $<$ 0.10, ** p $<$ 0.05, *** p $<$ 0.01."
notes <- notes |> str_remove_all("\n")

make_table(models,
           notes=notes,
           title = "Estimates of the Total Financial Returns to Politics\\label{tab:results_number_of_tries}", 
           add_rows=as_tibble_row(c("FE", rep("Yes", 5)), .name_repair = 'unique')) |>
  setNames(c("Round $\\tau$:", "1", "2", "3", "4", "5")) |>
  style_tt(i=2, line="b", line_width = 0.05, line_color='black') |>
  theme_latex(resize_width=0.7, resize_direction='both') |>
  save_tt("./tables/results_number_of_tries.tex", overwrite=T)
  
