# heterogeneity_incumbent_party
source('code/analysis/regression_tools.R')
library(tinytable)
fe=c('party_granular', 'decade', 'district')

data <- data |> 
  filter(log(1+nw0_deflated)>-1)
# t_star parameter
t_star <- 4

# Table settings
notes <- "Dynamic Regression Discontinuity (RD) estimates of winning an 
election for the $\\tau$-th term on several career path outcomes. 
Dependent Variables: Personal Wealth (Panel A), Entry in All Other Politics except the Lower House (Panel B), 
Entry in National Politics (Panel C), Entry in Provincial Politics (Panel D), 
Entry in Municipal Politics (Panel E), and Entry in Business, Entrepreneurship \\& Law (Panel F). 
'ITT' is the raw RD estimate; 'ATT' is the ceteris paribus effect of the $\\tau$-th term, 
correcting for future incumbency effects. Estimates are from a local linear RD (bandwidth = 0.10) 
with party and district fixed effects. 'Effective N' is the sample size within the bandwidth. 
Standard errors for ATT are calculated via the delta method. Significance levels: * p $<$ 0.10, ** p $<$ 0.05, *** p $<$ 0.01."
notes <- notes |> str_remove_all("\n")

# Incumbent Party - no
before <- data |>
  filter(incumbent == 0)

# Incumbent Party - yes
after <- data |>
  filter(incumbent == 1)

t_star <- 4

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
# Other Pol
pol_before <- compute_itt_and_att(before, 
                                  dv='politics_dum - before_politics_dum',, 
                                  t_star=4,
                                  h=0.1, 
                                  fe=c('party_simple','decade'),
                                  control_variables=NULL,
                                  cluster='naam',
                                  winsorize=T)

pol_after <- compute_itt_and_att(after , 
                                 dv='politics_dum - before_politics_dum',
                                 t_star=4,
                                 h=0.1,
                                 fe=c('party_simple','decade'),
                                 control_variables=NULL,
                                 cluster='naam',
                                 winsorize=T)


# Nat pol
natpol_before <- compute_itt_and_att(before, 
                                     dv='nat_pol_dum - before_nat_pol_dum',, 
                                     t_star=4,
                                     h=0.1, 
                                     fe=c('party_simple','decade'),
                                     control_variables=NULL,
                                     cluster='naam',
                                     winsorize=T)

natpol_after <- compute_itt_and_att(after , 
                                    dv='nat_pol_dum - before_nat_pol_dum',
                                    t_star=4,
                                    h=0.1,
                                    fe=c('party_simple','decade'),
                                    control_variables=NULL,
                                    cluster='naam',
                                    winsorize=T)
# Prov pol
provpol_before <- compute_itt_and_att(before, 
                                      dv='prov_pol_dum - before_prov_pol_dum',, 
                                      t_star=4,
                                      h=0.1, 
                                      fe=c('party_simple','decade'),
                                      control_variables=NULL,
                                      cluster='naam',
                                      winsorize=T)

provpol_after <- compute_itt_and_att(after , 
                                     dv='prov_pol_dum - before_prov_pol_dum',
                                     t_star=4,
                                     h=0.1,
                                     fe=c('party_simple','decade'),
                                     control_variables=NULL,
                                     cluster='naam',
                                     winsorize=T)
# City pol
citypol_before <- compute_itt_and_att(before, 
                                      dv='city_pol_dum - before_city_pol_dum',, 
                                      t_star=4,
                                      h=0.1, 
                                      fe=c('party_simple','decade'),
                                      control_variables=NULL,
                                      cluster='naam',
                                      winsorize=T)

citypol_after <- compute_itt_and_att(after , 
                                     dv='city_pol_dum - before_city_pol_dum',
                                     t_star=4,
                                     h=0.1,
                                     fe=c('party_simple','decade'),
                                     control_variables=NULL,
                                     cluster='naam',
                                     winsorize=T)
# Non pol
nonpol_before <- compute_itt_and_att(before, 
                                     dv='non_pol_dum - before_non_pol_dum',, 
                                     t_star=4,
                                     h=0.1, 
                                     fe=c('party_simple','decade'),
                                     control_variables=NULL,
                                     cluster='naam',
                                     winsorize=T)

nonpol_after <- compute_itt_and_att(after , 
                                    dv='non_pol_dum - before_non_pol_dum',
                                    t_star=4,
                                    h=0.1,
                                    fe=c('party_simple','decade'),
                                    control_variables=NULL,
                                    cluster='naam',
                                    winsorize=T)

list_of_panels <- list(wealth_before, wealth_after, 
                       pol_before, pol_after, 
                       natpol_before, natpol_after,
                       provpol_before, provpol_after,
                       citypol_before, citypol_after,
                       nonpol_before, nonpol_after)



make_heterogeneity_table(list_of_panels, 
                         rows_to_retain = c(1,2,7,8)) |>
  setNames(c("Round $\\tau$:", rep(1:4, 2))) |>
  datasummary_df(title= "Dynamic Results: Heterogeneity according to Party Incumbency\\label{tab:heterogeneity_incumbent_party}",
                 notes = notes) |>
  group_tt(j=list("Elected when Party Opposition"=2:5, "Elected when Party Incumbent"=6:9)) |>
  group_tt(i=list("Panel A: Personal Wealth"=1, 
                  "Panel B: All Other Politics"= 5,
                  "Panel C: National Politics"=9, 
                  "Panel D: Provincial Politics"=13, 
                  "Panel E: Municipal Politics"=17, 
                  "Panel F: Business, Law, Entrepreneurship"=21)) |>
  style_tt("~groupi", j=1, indent=1.5) |>
  theme_latex(resize_width=0.8, resize_direction='down') |>
  save_tt("./tables/heterogeneity_incumbent_party.tex", overwrite=T)
