library(tidyverse); library(tinytable); library(fixest)
source('code/analysis/regression_tools.R')

# Ensure wealth variable is created if needed for specific vars, 
# though the grouping is now based on incumbency.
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

#' Create Comparison Table: Incumbent Party vs. Non-Incumbent Party
#' 
#' @param data A data.frame containing all variables
#' @param vars Character vector of variable names to compare
#' @param var_labels Optional named vector of prettier labels for variables
#' @return A tinytable object with comparison statistics
create_incumbency_comparison <- function(
    data, 
    vars, 
    var_labels = NULL) {
  
  # Initialize results list
  results <- list()
  
  for (var in vars) {
    # Handle formula expressions (e.g., year(gebdatum), log(turnout))
    if (grepl("\\(", var)) {
      # Create the variable by evaluating the formula
      data <- data |>
        mutate(temp_var = eval(parse(text = var)))
      var_to_use <- "temp_var"
    } else {
      var_to_use <- var
    }
    
    # Run regression: Variable ~ Incumbent Dummy
    # Filter for margin < 0.1 as per previous methodology
    est <- feols(as.formula(paste(var_to_use, "~ incumbent")), 
                 data = data |> filter(abs(margin) < 0.1), 
                 vcov = 'hc1')

    # Calculate p-value and determine stars
    pval <- est$coeftable[2, 4]
    stars <- dplyr::case_when(
      pval < 0.001 ~ "***",
      pval < 0.05  ~ "**",
      pval < 0.1   ~ "*",
      TRUE         ~ ""
    )
    
    # Store results with formatted p-value
    results[[var]] <- data.frame(
      Variable = var,
      `Non-Incumbent` = round(est$coefficients[1], 3),
      `Incumbent` = round(est$coefficients[1] + est$coefficients[2], 3),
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

comparison_table <- create_incumbency_comparison(
  data = data,
  vars = vars,
  var_labels = implement_variable_names(vars)
)

# Create formatted table
notes <- "The Table reports the results of a linear regression model estimating the conditional mean difference between Non-Incumbent Parties and Incumbent Parties. The sample is restricted to elections with a margin of less than 0.1. Significance levels: * p$<$0.1, ** p$<$0.05, *** p$<$0.01."

table <- comparison_table |>
  rename(
    `Non-Incumbent` = `Non.Incumbent`,
    `Incumbent` = `Incumbent`,
    `p-value` = `p.value`
  ) |>
  datasummary_df(
    title = "Comparison of Candidate Characteristics: Incumbent vs. Non-Incumbent Party\\label{tab:characteristics_incumbency_comparison}",
    width = c(0.4, 0.15, 0.15, 0.15),
    notes = notes,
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
  style_tt("~groupi", j = 1, indent = 2) |>
  theme_latex(resize_width = 0.7, resize_direction = 'both')


table |>
  save_tt("tables/characteristics_incumbency_comparison.tex", overwrite = TRUE)
