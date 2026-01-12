library(tinytable)
source('code/analysis/regression_tools.R')

model0 <- qmle(data, round=1, dv='log(1+nw0_deflated)', fixed_effects=c('district', 'party_simple'))
model1 <- qmle(data, round=2, dv='log(1+nw0_deflated)', fixed_effects=c('district', 'party_simple'))
model2 <- qmle(data, round=3, dv='log(1+nw0_deflated)', fixed_effects=c('district', 'party_simple'))
model3 <- qmle(data, round=4, dv='log(1+nw0_deflated)', fixed_effects=c('district', 'party_simple'))
model4 <- qmle(data, round=5, dv='log(1+nw0_deflated)', fixed_effects=c('district', 'party_simple'))
models <- map(list(model0, model1, model2, model3, model4), ~ pluck(.x, 2))

# Table settings
notes <- "Poisson Quasi-Maximum Likelihood estimates of 
the financial returns to serving additional terms in the Lower House. 
The dependent variable is log(1 + net wealth). 
The estimates are derived using the equation 
$\\text{Personal Wealth}_i = \\alpha_0 + \\alpha_1 \\text{Margin}_i + \\alpha_2 \\text{Margin}_i \\times \\text{Winner}_i + \\delta \\text{Winner}_i + \\epsilon_{i}$ 
using weights inversely proportional to the distance from zero. 
Standard errors are clustered at the politician-level. Models show the estimate of returns to each subsequent 
period of tenure (referred to as Round) for a subsample of candidates at their first try. 
The estimates are conditional on party and district fixed effects. 
Significance levels: * p $<$ 0.10, ** p $<$ 0.05, *** p $<$ 0.01."
notes <- notes |> str_remove_all("\n")



modelsummary(models, 
  gof_map=c('nobs', 'adj.r.squared'),
  stars=c("*"=0.1, "**"=0.05, "***"=0.01),
  coef_map = c("win_this_election"="Coefficient (ITT)"), 
  notes=notes,
  title="Estimates of the Total Returns to Politics (QMLE) \\label{tab:robustness_scale_poisson_qmle}",
  add_rows = bind_rows(
    as_tibble_row(c("District FE", rep("Yes", 5)), .name_repair = 'unique'),
    as_tibble_row(c("Party FE", rep("Yes", 5)), .name_repair = 'unique')
  )
) |>
  setNames(c("Round $\\tau$:", "1", "2", "3", "4", "5")) |>
  theme_latex(resize_direction='both', resize_width=0.75) |>
  save_tt("./tables/robustness_scale_poisson_qmle.tex", overwrite=T)
