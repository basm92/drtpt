#heterogeneity_turnout
source('code/analysis/regression_tools.R')
library(tinytable)
fe=c('party_granular', 'decade', 'district')

# t_star parameter
t_star <- 4

# Table settings
notes <- "Dynamic Regression Discontinuity (RD) estimates of 
the financial returns to serving additional terms in the Lower House. The analysis is split up between 
observations with a low and high turnout, based on the median. 
The dependent variable is Personal Wealth. 'ITT' (Intent-to-Treat) is the raw RD estimate 
at the $\\tau$-th election. 'ATT' (Average Treatment Effect on the Treated) is the 
ceteris paribus effect of the $\\tau$-th term, correcting for future 
incumbency advantages (following \\citep{cellini2010value}, assuming t*=4). 
Estimates are from a local linear RD with a fixed bandwidth of 0.10,  
conditional on party, decade, and district fixed effects. 
Standard errors for the ATT are calculated via the delta method. 
Significance levels: * p $<$ 0.10, ** p $<$ 0.05, *** p $<$ 0.01."
notes <- notes |> str_remove_all("\n")

# Low Turnout
before <- data |>
  filter(opkomst/aantal_zetels < quantile(opkomst/aantal_zetels, 0.5, na.rm=T))

# High Turnout
after <- data |>
  filter(opkomst/aantal_zetels > quantile(opkomst/aantal_zetels, 0.5, na.rm=T))

# Wealth
short <- compute_itt_and_att(before,
                             t_star=t_star,
                             dv='log(1+nw0_deflated)',
                             h=0.10,
                             control_variables=c("age_at_election", "opkomst"),
                             cluster='naam')

long <- compute_itt_and_att(after,
                            t_star=t_star,
                            dv='log(1+nw0_deflated)',
                            h=0.10,
                            control_variables=c("age_at_election", "opkomst"),
                            cluster='naam')


datasummary_df(bind_rows(make_itt_att_panel(short),
                         make_itt_att_panel(long)), 
               title = "Heterogeneity by Turnout \\label{tab:heterogeneity_turnout}",
               notes=notes
) |>
  group_tt(i=list("Panel A: Low Turnout" = 1,
                  "Panel B: High Turnout" = 10)) |>
  style_tt("~groupi", j=1, indent=1.5) |>
  save_tt("./tables/heterogeneity_turnout.tex", overwrite=T)


