#heterogeneity_by_lawyer_past.R
# robustness_dynamic_consumption_patterns
library(tinytable)
source('./code/analysis/regression_tools.R')

t_star <- 4
fe <- c('district', 'party_simple', 'decade')
# Table settings
notes <- "Dynamic Regression Discontinuity (RD) estimates of 
the effect on a provincial politics career path of serving additional terms in the Lower House. 
The dependent variable is entry into Provincial Politics. 'ITT' (Intent-to-Treat) is the raw RD estimate 
at the $\\tau$-th election. 'ATT' (Average Treatment Effect on the Treated) is the 
ceteris paribus effect of the $\\tau$-th term, correcting for future 
incumbency advantages (following \\citep{cellini2010value}, assuming t*=4). 
Estimates are from a local linear RD with a fixed bandwidth of 0.10,  
conditional on party, decade, and district fixed effects. 
Standard errors for the ATT are calculated via the delta method. 
Significance levels: * p $<$ 0.10, ** p $<$ 0.05, *** p $<$ 0.01."
notes <- notes |> str_remove_all("\n")

# Subsample no lawyer before
names <- data |>
  group_by(naam) |>
  summarize(before_advocaat_dum = max(before_advocaat_dum, na.rm=T)) |>
  filter(before_advocaat_dum==0) |>
  pull(naam)

nolawyer <- data |>
  filter(is.element(naam, names))

# Subsample yes lawyer before
names <- data |>
  group_by(naam) |>
  summarize(before_advocaat_dum = max(before_advocaat_dum, na.rm=T)) |>
  filter(before_advocaat_dum==1) |>
  pull(naam)

yeslawyer <- data |>
  filter(is.element(naam, names))

t_star <- 4

non <- compute_itt_and_att(nolawyer,
  t_star=t_star,
  dv='prov_pol_dum - before_prov_pol_dum',
  fe=fe,
  h=0.10,
  ie='trad',
  control_variables=NULL,
  cluster='naam')

oui <- compute_itt_and_att(yeslawyer,
  t_star=t_star,
  dv='prov_pol_dum - before_prov_pol_dum',
  fe=fe,
  h=0.10,
  ie='trad',
  control_variables=NULL,
  cluster='naam')


datasummary_df(bind_rows(make_itt_att_panel(non),
                         make_itt_att_panel(oui)), 
               title = "Heterogeneity in Provincial Career Path by Lawyer Status\\label{tab:heterogeneity_by_lawyer_past}",
               notes=notes
) |>
  group_tt(i=list("Panel A: No Lawyer Past" = 1,
                  "Panel B: Lawyer Past" = 10)) |>
  style_tt("~groupi", j=1, indent=1.5) |>
  save_tt("./tables/heterogeneity_by_lawyer_past.tex", overwrite=T)

