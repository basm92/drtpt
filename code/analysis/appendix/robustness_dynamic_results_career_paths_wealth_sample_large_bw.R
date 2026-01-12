#robustness_dynamic_results_career_paths_wealth_sample_large_bw.R
library(tinytable)
source('./code/analysis/regression_tools.R')
fe=c('party_granular', 'district', 'decade')

#data <- data |> 
#  filter(log(1+nw0_deflated)>-1)
# Parameters
t_star <- 5
bw <- 0.20

# Table settings
notes <- "Dynamic Regression Discontinuity (RD) estimates of winning an 
election for the $\\tau$-th term on four career path outcomes. 
Dependent Variables: entry into Provincial Politics (Panel A), 
entry into Law (Panel B), total lifetime years in the Lower House (Panel C), and total lifetime years in Other Politics (Panel D). 
'ITT' is the raw RD estimate; 'ATT' is the ceteris paribus effect of the $\\tau$-th term, 
correcting for future incumbency effects. Estimates are from a local linear RD (bandwidth = 0.10) 
with party and district fixed effects. 'Effective N' is the sample size within the bandwidth. 
Standard errors for ATT are calculated via the delta method. Significance levels: * p $<$ 0.10, ** p $<$ 0.05, *** p $<$ 0.01."
notes <- notes |> str_remove_all("\n")

provpol <- compute_itt_and_att(data , 
  dv='prov_pol_dum - before_prov_pol_dum',
  t_star=t_star,
  h=bw,
  ie='trad',
  fe=fe, 
  control_variables=NULL,
  cluster='naam')

lawyer <- compute_itt_and_att(data , 
  dv='advocaat_dum - before_advocaat_dum',
  t_star=t_star,
  h=bw,
  ie='trad',
  winsorize=T,
  fe=c("district", "party_simple"),
  control_variables=NULL,
  cluster='naam')

lh <- compute_itt_and_att(data , 
  dv='log(1+tk_total_duration)',
  t_star=t_star,
  h=bw,
  ie='trad',
  winsorize=TRUE,
  fe=c('district', 'decade'),
  control_variables=NULL,
  cluster='naam')


otherpol <- compute_itt_and_att(data , 
  dv='log(1+ek_total_duration + min_dur + burg_dur + weth_dur + gedep_dur + provinc_dur)',
  t_star=t_star,
  h=bw,
  ie='trad',
  fe=fe, 
  control_variables=NULL,
  cluster='naam')


tprovpol <- make_itt_att_panel(provpol)
tlaw <- make_itt_att_panel(lawyer)
tlh <- make_itt_att_panel(lh)
totherpol <- make_itt_att_panel(otherpol)

bind_rows(tprovpol, tlaw, tlh, totherpol) |>
  datasummary_df(title = "Estimates of the Returns to Politics\\label{tab:robustness_dynamic_results_career_paths_wealth_sample_large_bw}", 
                 notes=notes) |>
  group_tt(i=list("Panel A: Entry Provincial Politics"=1,
                  "Panel B: Entry Law "=10, 
                  "Panel C: Duration Lower House"=19,
                  "Panel D: Duration Any Other Politics"=28)) |>
  theme_latex(resize_width=0.7, resize_direction = "both") |>
  style_tt("~groupi", j=1, indent=1.5) |>
  save_tt("./tables/robustness_dynamic_results_career_paths_wealth_sample_large_bw.tex", overwrite=T)
