#dynamic_results_career_paths.R
source('./code/analysis/regression_tools.R')
fe=c('party_granular', 'district', 'decade')

# t_star parameter
t_star <- 6

# Table settings
notes <- "Dynamic Regression Discontinuity (RD) estimates of winning an 
election for the $\\tau$-th term on four career path outcomes. 
Dependent Variables: entry into Provincial Politics (Panel A), years in Other Politics (Panel B), 
entry into Law (Panel C), and total lifetime years in the Lower House (Panel D, duration). 
'ITT' is the raw RD estimate; 'ATT' is the ceteris paribus effect of the $\\tau$-th term, 
correcting for future incumbency effects. Estimates are from a local linear RD (bandwidth = 0.10) 
with party and district fixed effects. 'Effective N' is the sample size within the bandwidth. 
Standard errors for ATT are calculated via the delta method. Significance levels: * p $<$ 0.10, ** p $<$ 0.05, *** p $<$ 0.01."
notes <- notes |> str_remove_all("\n")


ek_dum <- compute_itt_and_att(data , 
  dv='ek_dum - before_ek_dum',
  t_star=5,
  h=0.10,
  winsorize=TRUE,
  fe=c('district', 'decade'),
  control_variables=NULL,
  cluster='naam')

ek_duration <- compute_itt_and_att(data , 
  dv='log(1+ek_total_duration)',
  t_star=5,
  h=0.10,
  winsorize=TRUE,
  fe=c('district', 'decade'),
  control_variables=NULL,
  cluster='naam')

min_dum <- compute_itt_and_att(data , 
  dv='log(1+ek_total_duration)',
  t_star=5,
  h=0.10,
  winsorize=TRUE,
  fe=c('district', 'decade'),
  control_variables=NULL,
  cluster='naam')

prov <- compute_itt_and_att(data , 
  dv='prov_pol_dum - before_prov_pol_dum',
  t_star=5,
  h=0.1,
  fe=fe, 
  control_variables=NULL,
  cluster='naam')

city <- compute_itt_and_att(data , 
  dv='city_pol_dum - before_city_pol_dum',
  t_star=5,
  h=0.1,
  fe=fe, 
  control_variables=NULL,
  cluster='naam')


nonpol <- compute_itt_and_att(data , 
  dv='non_pol_dum - before_non_pol_dum',
  t_star=5,
  h=0.1,
  fe=fe, 
  control_variables=NULL,
  cluster='naam')

# Create panels
tekdur <- make_itt_att_panel(ek_duration)
tekdum <- make_itt_att_panel(ek_dum)
tmindum <- make_itt_att_panel(min_dum)
tprov <- make_itt_att_panel(prov)
tcitypol <- make_itt_att_panel(city)
tnonpol <- make_itt_att_panel(nonpol)

bind_rows(tekdur, tekdum, tmindum, tprov, tcitypol, tnonpol) |>
  datasummary_df(title = "Estimates of the Returns to Politics\\label{tab:robustness_dynamic_results_other_career_paths}", 
                 notes=notes) |>
  group_tt(i=list("Panel A: Upper House (Duration)"=1,
                  "Panel B: Upper House (Dummy) "=10, 
                  "Panel C: Minister"=19,
                  "Panel D: Provincial Politics"=28,
                  "Panel E: City Politics"=37,
                  "Panel F: Non-Political Careers"=46)) |>
  theme_latex(resize_width=0.50, resize_direction='both') |>
  style_tt("~groupi", j=1, indent=1.5) |>
  save_tt("./tables/robustness_dynamic_results_other_career_paths.tex", overwrite=T)
