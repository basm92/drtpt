# heterogeneity_by_party
library(tinytable)
source('./code/analysis/regression_tools.R')

# Import the electoral margin data (unnecessary in the main data set) and control variable settings
fe=c('district', 'decade')

# Table settings
notes <- "Dynamic Regression Discontinuity (RD) estimates of 
the financial returns to serving additional terms in the Lower House. The analysis is split up between 
two parties (with sufficient observations).  
The dependent variable is Personal Wealth. 'ITT' (Intent-to-Treat) is the raw RD estimate 
at the $\\tau$-th election. 'ATT' (Average Treatment Effect on the Treated) is the 
ceteris paribus effect of the $\\tau$-th term, correcting for future 
incumbency advantages (following \\citep{cellini2010value}, assuming t*=4). 
Estimates are from a local linear RD with a fixed bandwidth of 0.10,  
conditional on party, decade, and district fixed effects. 
Standard errors for the ATT are calculated via the delta method. 
Significance levels: * p $<$ 0.10, ** p $<$ 0.05, *** p $<$ 0.01."
notes <- notes |> str_remove_all("\n")

# Liberal
liber <- data |>
  filter(party_simple == 'liberal' | party_simple == "unknown")

# Protestant
conf <- data |>
  filter(party_simple == 'confessional' | party_simple == "unknown")

t_star <- 4

# Wealth
confes <- compute_itt_and_att(conf,
                              t_star=t_star,
                              dv='log(1+nw0_deflated)',
                              h=0.10,
                              control_variables=c("age_at_election", "opkomst"),
                              cluster='naam')

lib <- compute_itt_and_att(liber,
                              t_star=t_star,
                              dv='log(1+nw0_deflated)',
                              h=0.10,
                              control_variables=c("age_at_election", "opkomst"),
                              cluster='naam')


datasummary_df(bind_rows(make_itt_att_panel(confes),
                         make_itt_att_panel(lib)), 
               title = "Heterogeneity by Party\\label{tab:heterogeneity_by_party}",
               notes=notes
              ) |>
  group_tt(i=list("Panel A: Confessional Politicians" = 1,
                  "Panel B: Liberal Politicians" = 10)) |>
  style_tt("~groupi", j=1, indent=1.5) |>
  save_tt("./tables/heterogeneity_by_party.tex", overwrite=T)
 
