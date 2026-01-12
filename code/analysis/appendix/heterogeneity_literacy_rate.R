#heterogeneity_literacy_rate
source('code/analysis/regression_tools.R')
library(tinytable)
fe=c('party_granular', 'decade', 'district')

# t_star parameter
t_star <- 6

# Table settings
notes <- "Dynamic Regression Discontinuity (RD) estimates of 
the financial returns to serving additional terms in the Lower House. The analysis is split up between 
districts with a low and high literacy rates, based on the median. 
The dependent variable is Personal Wealth. 'ITT' (Intent-to-Treat) is the raw RD estimate 
at the $\\tau$-th election. 'ATT' (Average Treatment Effect on the Treated) is the 
ceteris paribus effect of the $\\tau$-th term, correcting for future 
incumbency advantages (following \\citep{cellini2010value}, assuming t*=4). 
Estimates are from a local linear RD with a fixed bandwidth of 0.10,  
conditional on party, decade, and district fixed effects. 
Standard errors for the ATT are calculated via the delta method. 
Significance levels: * p $<$ 0.10, ** p $<$ 0.05, *** p $<$ 0.01."
notes <- notes |> str_remove_all("\n")

# Low Lit Rates
before <- data|>
  filter(weighted_lit_rate < quantile(weighted_lit_rate, 0.4, na.rm=T))

# High Lit Rates
after <- data |>
  filter(weighted_lit_rate > quantile(weighted_lit_rate, 0.6, na.rm=T))

t_star <- 6

# Wealth
wealth_before <- compute_itt_and_att(before, 
  dv='log(1+nw0_deflated)', 
  t_star=4,
  h=0.1,
  fe=c('party_simple', 'decade'),
  control_variables=NULL,
  cluster='district',
  winsorize=T)

wealth_after <- compute_itt_and_att(after , 
  dv='log(1+nw0_deflated)',
  t_star=4,
  h=0.1,
  fe=c('party_simple', 'decade'),
  control_variables=NULL,
  cluster='district',
  winsorize=T)

datasummary_df(bind_rows(make_itt_att_panel(wealth_before),
                         make_itt_att_panel(wealth_after)), 
               title = "Heterogeneity by Literacy Rate \\label{tab:heterogeneity_literacy_rate}",
               notes=notes
) |>
  group_tt(i=list("Panel A: Low Turnout" = 1,
                  "Panel B: High Turnout" = 10)) |>
  style_tt("~groupi", j=1, indent=1.5) |>
  save_tt("./tables/heterogeneity_literacy_rate.tex", overwrite=T)



