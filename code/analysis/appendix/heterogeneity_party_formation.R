#heterogeneity_party_formation
library(tinytable)
source('./code/analysis/regression_tools.R')

t_star <- 4

# Table settings
notes <- "Dynamic Regression Discontinuity (RD) estimates of 
the financial returns to serving additional terms in the Lower House. The analysis is split up between 
observations before and after party formation. 
The dependent variable is Personal Wealth. 'ITT' (Intent-to-Treat) is the raw RD estimate 
at the $\\tau$-th election. 'ATT' (Average Treatment Effect on the Treated) is the 
ceteris paribus effect of the $\\tau$-th term, correcting for future 
incumbency advantages (following \\citep{cellini2010value}, assuming t*=4). 
Estimates are from a local linear RD with a fixed bandwidth of 0.10,  
conditional on party, decade, and district fixed effects. 
Standard errors for the ATT are calculated via the delta method. 
Significance levels: * p $<$ 0.10, ** p $<$ 0.05, *** p $<$ 0.01."
notes <- notes |> str_remove_all("\n")

# Before Party Formation
before <- data |>
  filter(after_party_formation == 0)

# AFter Party Formation
after <- data |>
  filter(after_party_formation == 1)

t_star <- 4

# Wealth
beforepf <- compute_itt_and_att(before,
  t_star=t_star,
  dv='log(1+nw0_deflated)',
  h=0.10,
  control_variables=c("age_at_election", "opkomst"),
  cluster='naam')

afterpf <- compute_itt_and_att(after,
  t_star=t_star,
  dv='log(1+nw0_deflated)',
  h=0.10,
  control_variables=c("age_at_election", "opkomst"),
  cluster='naam')


datasummary_df(bind_rows(make_itt_att_panel(beforepf),
                         make_itt_att_panel(afterpf)), 
               title = "Heterogeneity by Party\\lab{tab:heterogeneity_party_formation}",
               notes=notes
) |>
  group_tt(i=list("Panel A: Before Party Formation" = 1,
                  "Panel B: After Party Formation" = 10)) |>
  style_tt("~groupi", j=1, indent=1.5) |>
  save_tt("./tables/heterogeneity_party_formation.tex", overwrite=T)
