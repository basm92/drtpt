# Dynamic Returns to Political Tenure

Replication package for the paper "Dynamic Returns to Political Tenure" by Bas Machielsen.

This replication package features all files necessary to replicate the analyses in the paper on the basis of the assembled dataset. It also replicates the data collection and data wrangling process. The manual in the paper in Appendix D is about this. It is structured in several steps, representing the way to proceed from the primary sources to the data set. The corresponding scripts that proceed from the primary data files are found in the folder `code/data_wrangling` and numbered according to each step.

## Replication instructions

1. (Github) Clone this repository locally / (Dataverse) Unzip the .tar.gz file in a folder
1. Open the folder in an IDE such as Positron or VSCode. 
2. Run the `download\_additional\_files.R` script to download the necessary data to your hard drive (automatically in the correct folder) which isn't already on this repository.
3. Browse through `code/analysis/tables_main_text` and `code/analysis/tables_robustness` for a table from the text or appendix to be replicated. Once found:
   - Open the corresponding .R file.
   - This file imports the data used for the analysis, and estimates the regressions and calculates the reported statistics.
   - Finally, it exports the table to a .tex file, which is identical to the corresponding table in the paper.

## Codebook

The entire dataset is available through `./data/analysis/final_dataset.csv`. Codebook for the variables in `./data/analysis/final_dataset.csv`:

Name in dataset  | Definition 
------------- | -------------
district | District of election
verkiezingdatum | Date of election
type | Type of electoral (periodical, regular, premature, second round)
kiesdrempel | Electoral threshold (no. of voters)
number | Rank obtained in election
naam | Name of candidate $i$
aanbevolen_door | Recommended by (newspaper) 
naam_enc | Name of candidate $i$ (UTF-8 Encoded) 
\{aantal_stemmen, aantal_stembriefjes, aantal_stemmen_geldig, aantal_stemmen_blanco, procentueel, omvang_electoraat, aantal_zetels, opkomst, kiesdrempel \} | Candidate vote count (`aantal_stemmen`) and election characteristics (valid votes, blank votes, percentual vote count, no. of seats, turnout, electoral threshold) 
naam_enc | Alternative encoding of candidate name
year | Year of election
are_you_winner | 1 if you win this election, zero if not
margin | margin as defined in paper
broad_margin | margin considering also the first round outcome
b1_nummer | Identifier in PDC database (NA if never politician)
\{ re, dugobo, fogobo, duprbo, foprbo, dush, fosh, cash,  misc, debt, ta11, tl11, nw11, ta0, tl0, nw0\} | Wealth data*
\{ nw0_deflated \} | deflated net wealth
\{ gebplaats, gebdatum, sterfplaats, sterfplaats\} | places and dates of birth and death
ntun | number of tries until now
nwun | number of wins until now
ntslw | number of tries since last win
(before)_\{ek, min, burg, weth, gedep, provinc, gemeente, bedrijf, advocaat, landeigenaar, rechter, politics\}_dum | Indicators of future career paths**
\{*_dur\} | Durations (in no. of days) of the previous indicators.
\{industry, services, agriculture\} + sum_ | counts (sum_) and shares (without) of industry, services, agricultural of total labor force in district
total_pers_taxes | Total Personal Taxes in district (Closest past year)
vermogen_tax | % of population in district paying wealth tax
income_tax | % of population in district paying income tax
catholic, geref, hervormd (_pct) | counts and shares of each religious denomination in district (Closest past year)
total_population | Total population of district
weighted_lit_rate | Estimated population-weighted literacy rate of district $j$
dist_to_hague | Distance of district centroid to the Hague
bp_\{ variable \} | Analogous variable as before, but for birthplace of candidate $i$
party_granular, party_simple, party_\{protestant, liberal, catholic, socialist\} | Political party classifications of candidate
rec_\{ar, kath, lib, soc\} | Recommendation by newspaper of political orientation $j$
cand_prev \{ turnout, vote_share, dsle, broad_margin, amount_cand, hhi, soc_share, soc_dum\} | Turnout, vote share, days since last election, margin, amount of candidate, Herfindahl-Hirschmann index, socialist share and dummy for previous election candidate $i$ and district $j$***
district_cand_current_ \{ ... \} | Analogous variables but for the current candidate and district
district_prev_ \{ ... \} | Analogous variables but for the last election, current district****
wealth_per_lifespan_unit | Wealth divided by years lived after this election
incumbent | 1 if party of candidate $i$ is incumbent after election at $t$
distryear | concatenation of district and year.
candidate_next_election | 1 if candidate stands for election next time
recommended_next_election | 1 if candidate is recommended by any newspaper next election

\*: Real Estate, Dutch Government Bonds, Foreign Government Bonds, Dutch Private Bonds, Foreign Private Bonds, Dutch Shares, Foreign Shares, Cash, Miscallaneous, Debt, Total Assets (End of MVS), Total Liabilities (End of MVS), Net Wealth (End of MVS), Total Assets (Begin of MVS), Total Liabilities (Begin of MVS), Net Wealth (Begin of MVS) respectively. 

\*\*: Upper House, Minister, Mayor, Alderman, Deputy (_Gedeputeerde_), Provincial Estate, Municipal City Councellor, Business, Lawyer, Landowner, "Owner", Judge, "Politics" indicators respectively. These indicate whether $i$ took on this career path after this election. Indicators starting with "before" indicate whether $i$ took on this career path before this election.

\*\*\*: For the district in which the candidate took part in the last election before the current election.

\*\*\*\*: For the same district as the current district, irrespective of the candidate.



## R Version details

R Version, systems and package details used in this paper: available in `system_details/system_details.pdf`.

## License

Except where otherwise noted, the original material in this replication package is licensed under the [Creative Commons Attribution 4.0 International License](LICENSE). Third-party material remains subject to its original terms.
