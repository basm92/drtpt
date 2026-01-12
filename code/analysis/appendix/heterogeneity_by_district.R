#heterogeneity_by_district
library(tinytable)
source('./code/analysis/regression_tools.R')

t_star <- 4

# Table settings
notes <- "Dynamic Regression Discontinuity (RD) estimates of 
the financial returns to serving additional terms in the Lower House. The analysis is split up between 
major and commercial hubs, based on the regional dispersion of judicial salaries. 
The dependent variable is Personal Wealth. 'ITT' (Intent-to-Treat) is the raw RD estimate 
at the $\\tau$-th election. 'ATT' (Average Treatment Effect on the Treated) is the 
ceteris paribus effect of the $\\tau$-th term, correcting for future 
incumbency advantages (following \\citep{cellini2010value}, assuming t*=4). 
Estimates are from a local linear RD with a fixed bandwidth of 0.10,  
conditional on party, decade, and district fixed effects. 
Standard errors for the ATT are calculated via the delta method. 
Significance levels: * p $<$ 0.10, ** p $<$ 0.05, *** p $<$ 0.01."
notes <- notes |> str_remove_all("\n")

# Early
rich <- data |>
  filter(str_detect(district, "Amsterdam|Rotterdam|Den Haag"))

# Late
poor <- data |>
    filter(!str_detect(district, "Amsterdam|Rotterdam|Den Haag"))

t_star <- 4

# Wealth
est_rich <- compute_itt_and_att(rich,
  t_star=t_star,
  dv='log(1+nw0_deflated)',
  h=0.15,
  ie='trad',
  fe='party_simple',
  cluster='naam')

est_poor <- compute_itt_and_att(poor,
  t_star=t_star,
  dv='log(1+nw0_deflated)',
  h=0.15,
  ie='trad',
  fe='party_simple',
  cluster='naam')


datasummary_df(bind_rows(make_itt_att_panel(est_rich),
                         make_itt_att_panel(est_poor)), 
               title = "Heterogeneity by District\\label{tab:heterogeneity_by_district}",
               notes=notes
) |>
  group_tt(i=list("Panel A: Major Commercial Hub Districts" = 1,
                  "Panel B: All Other Districts" = 10)) |>
  style_tt("~groupi", j=1, indent=1.5) |>
  save_tt("./tables/heterogeneity_by_district.tex", overwrite=T)
