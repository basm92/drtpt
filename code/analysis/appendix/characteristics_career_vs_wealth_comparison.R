#Create a new table in your appendix titled something like: 
# #"Comparison of Candidate Characteristics: Full Sample vs. Wealth Subsample."

# Rows: List all your key pre-treatment covariates (age, birth year, party, newspaper recommendations, pre-existing career as a lawyer, etc.).
# Columns:
#         Column 1: Mean (or proportion) for the full sample used in your career path analysis (Table 4).
#         Column 2: Mean (or proportion) for the subsample for which you have wealth data.
#         Column 3: The p-value from a t-test of the difference in means between the two samples.

library(tidyverse); library(tinytable)
source('code/analysis/regression_tools.R')
data <- data |>
  mutate(wealth = log(1+nw0_deflated))

# Make a list of all variables to consider
vars <- c(
  # Personal 
  "party_liberal",
  "party_protestant",
  "party_catholic", 
  "party_socialist",
  "year(gebdatum)",
  "before_ek_dum",
  "before_prov_pol_dum",
  "before_city_pol_dum",
  "before_judicial_dum",
  "before_bedrijf_dum",
  # Election
  "year",
  "log(opkomst)",
  "log(kiesdrempel)",
  "log(omvang_electoraat)",
  # District
  "log(1+total_population)",
  "industry",
  "agriculture",
  "services",
  "log(1+vermogen_tax)", 
  "log(1+income_tax)",
  "catholic_pct",
  "hervormd_pct",
  # Birthplace characteristics
  "bp_industry",
  "bp_agriculture",
  "bp_services",
  "bp_catholic_pct",
  "bp_hervormd_pct",
  "bp_dist_to_hague"
  )

#' Create Comparison Table: Full Sample vs. Wealth Subsample
#' 
#' @param data A data.frame containing all variables
#' @param vars Character vector of variable names to compare
#' @param wealth_var Character string naming the wealth variable (to identify subsample)
#' @param var_labels Optional named vector of prettier labels for variables
#' @return A tinytable object with comparison statistics
create_sample_comparison <- function(
    data, 
    vars, 
    wealth_var, 
    var_labels =  NULL) {
  
  # Create subsample indicator
  data <- data |>
    mutate(has_wealth = !is.na(.data[[wealth_var]]))
  
  # Initialize results list
  results <- list()
  
  for (var in vars) {
    # Handle formula expressions (e.g., year(gebdatum), log(turnout))
    if (grepl("\\(", var)) {
        # Create the variable by evaluating the formula
        data <- data %>%
        mutate(temp_var = eval(parse(text = var)))
        var_to_use <- "temp_var"
    } else {
        var_to_use <- var
    }

    # Implement fixed effects regression
    wealth_only_data <- tibble(
        var = data[[var_to_use]][data$has_wealth],
        margin=data[['margin']][data$has_wealth],
        has_wealth = 1)
    all_data <- tibble(
        var = data[[var_to_use]],
        margin=data[['margin']],
        has_wealth = 0)

    # Stack them to do t-test in regression framework
    data_stacked <- bind_rows(
      wealth_only_data,
      all_data
    )
    
    # Conduct t-test
    est <- feols(var ~ has_wealth, 
             data = data_stacked |> filter(abs(margin)<0.1), vcov='hc1')
    
    # Calculate p-value and determine stars
    pval <- est$coeftable[2, 4]
    stars <- dplyr::case_when(
      pval < 0.001 ~ "***",
      pval < 0.05  ~ "**",
      pval < 0.1   ~ "*",
      TRUE         ~ ""
    )
    
    # Store results
    results[[var]] <- data.frame(
      Variable = var,
      `Full Sample` = round(est$coefficients[1], 3),
      `Wealth Subsample` = round(est$coefficients[1] + est$coefficients[2], 3),
      `p-value` = paste0(sprintf("%.3f", pval), stars)
    )
  }
  
  # Combine all results
  comparison_table <- bind_rows(results)
  
  # Apply custom labels if provided
  if (!is.null(var_labels)) {
    comparison_table$Variable <- implement_variable_names(comparison_table$Variable)
  }
  
  # Return comparison table
  return(comparison_table)
}

comparison_table <- create_sample_comparison(
  data = data,
  vars = vars,
  wealth_var = "wealth",
  var_labels = implement_variable_names(vars)
)

# Create formatted table
notes <- "The Table reports the results of a linear regression model estimating the conditional mean difference between the Full Sample and the Wealth Available subsample for a host of characteristics. The reported numbers are the mean for each variable in each respective sample. Significance levels: * p$<$0.1, ** p$<$0.05, *** p$<$0.01."
table <- comparison_table |>
  rename(
    `Full Sample`=`Full.Sample`,
    `Wealth Subsample`=`Wealth.Subsample`,
    `p-value`=`p.value`
) |>
datasummary_df(
    title = "Comparison of Candidate Characteristics: Full Sample vs. Wealth Subsample\\label{tab:characteristics_career_vs_wealth_comparison}",
    width=c(0.4, 0.15, 0.15, 0.15),
    notes=notes,
  ) |>
  group_tt(i = list(
    "Personal Characteristics" = 1,
    "Election Characteristics" = 11,
    "District Characteristics" = 15,
    "Birthplace Characteristics" = 22)
  ) |>
  style_tt(
      i = 1:32,
      j = 4,
      align = "r"
    ) |>
  style_tt("~groupi", j=1, indent=1.5) |>
  style_tt(j=1:4, fontsize=0.8) |>
  theme_latex(resize_width = 0.7, resize_direction = 'both')

  
table |>
  save_tt("tables/characteristics_career_vs_wealth_comparison.tex", overwrite=TRUE)
