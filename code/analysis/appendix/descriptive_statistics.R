# table descriptive statistics
source('./code/analysis/regression_tools.R')
library(tinytable)
# raw descriptive statistics table
notes <- "This table shows descriptive statistics for all observations. 
Panel A are party dummies. In panel B, I show newspaper recommendations for each major political faction. 
Panel C shows candidate-election characteristics, candidate age, year of election, number of tries of candidate until this election,
a Herfindahl-Hirschmann index of competitiveness, electoral threshold, size of the electoral, turnout and past turnout. 
Panels D and E contain district and birthplace characteristics. Panel F shows various dependent variables used in this study."
notes <- notes |> str_remove_all("\n")
data <- data |> 
  filter(between(age_at_election, 20, 90), lifespan<60) |>
  mutate(log_nw0 = log(1+neg_nw0_deflated),
         log_inheritance = log(1+inheritance))

datasummary(data = data,
            formula = 
              # Party and newspaper
              (`Party: Catholic` = party_catholic)+
              (`Party: Protestant` = party_protestant) +
              (`Party: Liberal` = party_liberal) + 
              (`Party: Socialist` = party_socialist) +
              (`Rec.: Protestant`=rec_ar) + 
              (`Rec.: Liberal`=rec_lib) + 
              (`Rec.: Socialist`=rec_soc) + 
              (`Rec.: Catholic` = rec_kath) + 
              # Candidate
              (`Age at Election`=age_at_election) +
              (`Year of Election`=year) + 
              (`Number of Tries Until Election`=ntun) +
              (`Election HHI`=district_cand_current_hhi) +
              (`Electoral Threshold`=log(kiesdrempel)) +
              (`Electorate Size` = log(omvang_electoraat)) +
              (`Turnout (\\% of Electorate)`=district_cand_current_turnout) +
              (`Turnout Previous Election`= cand_prev_turnout) +
              # District
              (`Log Population District`=log(1+total_population))    +    
              (`Share Protestant District`=hervormd_pct) +
              (`Share Catholic District`=catholic_pct) +
              (`Labor Force Share Agriculture District`=agriculture) +
              (`Labor Force Share Industry District`=industry) +
              (`Labor Force Share Services District`=services) +
              (`Wealth Tax Revenue`=vermogen_tax) +
              (`District Paying Income Tax`=income_tax) +
              (`Distance to The Hague - District`=dist_to_hague) +
              # Birthplace
              (`Labor Force Share Agriculture Birthplace`=bp_agriculture) +
              (`Labor Force Share Industry Birthplace`=bp_industry) +
              (`Labor Force Share Services Birthplace`=bp_services) +
              (`Share Protestant Birthplace`=bp_hervormd_pct)+
              (`Share Catholic Birthplace`=bp_catholic_pct) +
              (`Distance to The Hague - Birthplace`=bp_dist_to_hague)  +
              # Dependent variables (Wealth)
              (`Lifespan` = lifespan) +
              (`Net Wealth (Deflated, Log)` = log_nw0 ) +
             # (`Inheritance (Deflated, Log)` = log_inheritance) +
              (`Career: Politics`= politics_dum)  + 
              (`Career: Nat. Politics`= nat_pol_dum)  + 
              (`Career: Prov. Politics` = prov_pol_dum) + 
              (`Career: Municipal Politics` = city_pol_dum) +
              (`Career: Non-Politics` = non_pol_dum) +
              (`Career: Law` = judicial_dum)
            ~ Mean*Arguments(na.rm=TRUE) + SD*Arguments(na.rm=TRUE) + Min*Arguments(na.rm=TRUE) + Max*Arguments(na.rm=TRUE) + N,
            title = "Descriptive Statistics\\label{tab:descriptive_statistics}",
            notes = notes
            ) |>
  group_tt(i=list("Panel A: Party Affiliation"=1,
                  "Panel B: Newspaper Recommendations"=5,
                  "Panel C: Candidate-Election Characteristics"=9,
                  "Panel D: District Characteristics"=17,
                  "Panel E: Birthplace Characteristics"=26,
                  "Panel F: Dependent Variables"=32)) |>
  style_tt("~groupi", j=1, indent=1.5) |>
  theme_latex(resize_width=0.7, resize_direction='down') |>
  save_tt("./tables/descriptive_statistics.tex", overwrite = T)