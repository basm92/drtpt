library(fixest)
library(rdrobust)
library(tidyverse)
library(modelsummary)
library(modelr)

# Load dataset
data <- read_csv2('./data/analysis/final_dataset.csv')

# Couple of functions I need
ihs <- function(x) {
  return(log(x + sqrt(1 + x^2)))
}

rdd <- function(data, 
                round=1,
                try=0,
                dv='ihs(nw0_deflated)',
                control_variables=NULL,
                fixed_effects=NULL,
                preferred_margin='regular',
                cluster='party_granular',
                winsorize=TRUE,
                cutoff=0,
                ...){
  
  # Filter the basic dataset and implement dv
  if(round == 1){
  data <- data |> 
    mutate(dv = eval(parse(text = dv))) |>
    filter(nwun == 0, ntun==try,!is.na(dv)) 
  } else {
  data <- data |> 
    mutate(dv = eval(parse(text = dv))) |>
    filter(nwun == round-1, ntslw==try,!is.na(dv))
  }
  
  data <- data |>
    group_by(naam) |>
    slice_min(abs(margin)) |>
    ungroup()
  
  # Implement, Margin
  if(preferred_margin == 'regular'){
    data <- data |> 
      mutate(effective_margin = margin)
  } else {
    data <- data |> 
      mutate(effective_margin = broad_margin)
  }
 
  # Control variables filter
  if (!is.null(control_variables)) {
    data <- data |>
      filter(if_all(all_of(control_variables), ~ !is.na(.x)))
  }
  
  # Fixed Effects filter
  if(!is.null(fixed_effects)){
    data <- data |>
      filter(if_all(all_of(fixed_effects), ~ !is.na(.x)))
  }
  
  # Cluster filter
  if(!is.null(cluster)){
    data <- data |>
      mutate(cluster = eval(parse(text=cluster))) |>
      filter(!is.na(cluster))
  }
  
  condition <- is.null(control_variables) & is.null(fixed_effects)
  if(!condition){
    all_terms <- c(control_variables, fixed_effects)
    formula <- reformulate(termlabels = all_terms, response = NULL)
  }
  
  # Winsorize
  if(winsorize){
    if(condition){
      bwselector <- rdbwselect(y=data$dv, 
                               x=data$effective_margin, 
                               cluster=data$cluster)
    } else{
    bwselector <- rdbwselect(y=data$dv, 
                      x=data$effective_margin, 
                      cluster=data$cluster, 
                      covs = model.matrix(formula, data=data))
    }
    
    bw <- bwselector$bws[1]

    rel_dv <- data |>
      filter(abs(effective_margin) < bw) |>
      select(dv) |> 
      pull()
    
    data <- data |>
      mutate(dv = case_when(dv > quantile(rel_dv, 0.95) ~ quantile(rel_dv, 0.95),
                            dv < quantile(rel_dv, 0.05) ~ quantile(rel_dv, 0.05),
                            TRUE ~ dv))
  }
  
  # Return the model estimates object and the used dataset
  if(condition){
    model_out <- rdrobust(y=data$dv, 
                          x=data$effective_margin, 
                          cluster=data$cluster, 
                          c=cutoff,
                          ...)
    data_out <- data |> select(naam, dv, effective_margin, verkiezingdatum, district, nwun, ntslw, cluster)
    
  } else{
  model_out <- rdrobust(y=data$dv, 
                        x=data$effective_margin, 
                        cluster=data$cluster, 
                        covs = model.matrix(formula, data=data), 
                        c=cutoff,
                        ...)
  data_out <- data |> select(naam, dv, effective_margin, verkiezingdatum, district, nwun, ntslw, all_of(control_variables), all_of(fixed_effects), cluster)
  }
  
  return(list(data_out, model_out))
  
}

sround <- function(number, decimals) { format(base::round(number, decimals), nsmall = decimals) }
# Next: create a thing that puts that output to table column
make_table_column <- function(rdd_object, margin_dv = 0.05, extra_rows = NULL) {
  
  estimates <- rdd_object[[2]]
  dataset <- rdd_object[[1]]
  # Extract Treatment Effect Estimate
  est <- estimates$Estimate[1] |> sround(3)
  # Extract SE
  se <- estimates$Estimate[3] |> sround(3)
  # P-value and stars
  robust_p_value <- estimates$pv[3] |> sround(3)
  stars = case_when(robust_p_value < 0.01 ~ "***", 
                    robust_p_value <= 0.051 ~ "**",
                    robust_p_value < 0.10 ~ "*",
                    TRUE ~ "")
  # Mean DV Treated and Control
  mean_dv_treated <- dataset |>
    filter(between(effective_margin, 0, margin_dv)) |>
    summarise(mean_dv = mean(dv, na.rm=TRUE)) |>
    pull() |>
    sround(3)
  
  mean_dv_control <- dataset |>
    filter(between(effective_margin, -margin_dv, 0)) |>
    summarise(mean_dv = mean(dv, na.rm=TRUE)) |>
    pull() |>
    sround(3)
  
  # No. of observations -- Edit this and change to effective observations --
  n_control <- estimates$N_h[1]; n_treat <- estimates$N_h[2]
  
  # Bandwidth
  bw <- estimates$bws[1,1] |> sround(3)
  
  data.frame(out = c(
    paste0(est, stars),
    paste0("(",se,")"),
    mean_dv_treated,
    mean_dv_control,
    n_treat,
    n_control,
    bw, 
    extra_rows
  ))
}

make_table <- function(list_of_columns, 
                       row_names = NULL,
                       row_names_add = NULL,
                       ...){
  # Get the first row with information
  if(is.null(row_names)){
    row_names <- c("Coefficient (ITT)",
                   "SE (BC)",
                   "Mean DV Treated",
                   "Mean DV Control",
                   "Effective N (Treated)",
                   "Effective N (Control)",
                   "Bandwidth")
    if(!is.null(row_names_add)){
      row_names <- c(row_names, row_names_add)
    }
  }
  
  # Construct Model Names
  names <- map_chr(1:length(list_of_columns), ~ paste0("(", .x, ")", collapse=''))
  df <- list_of_columns |> 
    map(make_table_column) |>
    reduce(bind_cols) 
  names(df) <- names
  
  # Together with the row names
  out <- bind_cols(" "=row_names, df)
  datasummary_df(out, ...)
}


compute_incumbency_advantages <- function(
  df, 
  t_star, 
  fe=NULL, 
  control_variables=NULL, 
  cluster){
  
  out <- map(1:t_star, ~ {

    # 1. Define Win (Dynamic Selection)
    # Construct the variable name as a string based on the current iteration (.x)
    target_col_name <- paste0("wins_next_", .x, "_election")
    
    # Check if the column exists to provide a helpful error if it wasn't calculated yet
    if(!target_col_name %in% names(df)) {
      stop(paste0("Column '", target_col_name, "' not found. Run calculate_kth_win(..., k=", .x, ") first."))
    }

    current_df <- df |>
      # usage of .data[[string]] allows dynamic column selection
      mutate(win = .data[[target_col_name]])
    
    
    # All those who win for the first time
    #current_df <- df |>
    #  mutate(win = if_else(total_no_wins >= nwun + .x, 1, 0))
    
    all_terms <- c(control_variables, fe)
    if(!is.null(all_terms)){
      formula <- reformulate(termlabels = all_terms, response = NULL)
      
      current_df <- current_df |> 
        filter(across(all_of(c('win', 'margin', fe, control_variables)), ~ !is.na(.x)))
      
      reg <- rdrobust(y=current_df$win, 
                      x=current_df$margin,
                      cluster=current_df$naam,
                      kernel='uniform',
                      covs=model.matrix(formula, data=current_df))} 
    else{
      current_df <- current_df |> 
        filter(across(all_of(c('win', 'margin')), ~ !is.na(.x)))
      
      reg <- rdrobust(y=current_df$win, 
                      x=current_df$margin,
                      cluster=current_df$naam,
                      kernel='uniform')
    }
    
    reg$Estimate[1]
  })
  
  return(out)
}


compute_incumbency_advantages_nwun <- function(
  df, 
  t_star, 
  fe=NULL, 
  control_variables=NULL, 
  cluster){
  
  out <- map(1:t_star, ~ {

    current_df <- df |>
      mutate(win = if_else(total_no_wins >= nwun + .x, 1, 0))
    
    all_terms <- c(control_variables, fe)
    if(!is.null(all_terms)){
      formula <- reformulate(termlabels = all_terms, response = NULL)
      
      current_df <- current_df |> 
        filter(across(all_of(c('win', 'margin', fe, control_variables)), ~ !is.na(.x)))
      
      reg <- rdrobust(y=current_df$win, 
                      x=current_df$margin,
                      cluster=current_df$naam,
                      kernel='uniform',
                      covs=model.matrix(formula, data=current_df))} 
    else{
      current_df <- current_df |> 
        filter(across(all_of(c('win', 'margin')), ~ !is.na(.x)))
      
      reg <- rdrobust(y=current_df$win, 
                      x=current_df$margin,
                      cluster=current_df$naam,
                      kernel='uniform')
    }
    
    reg$Estimate[1]
  })
  
  return(out)
}

compute_incumbency_advantages_trad <- function(
  df, 
  t_star, 
  h, 
  fe=NULL,
  control_variables=NULL,
  cluster){
  
  # Pre-processing: Filter margin and create interaction terms
  df <- df |> 
    filter(abs(margin) < h) |>
    mutate(margin_gr_zero = if_else(margin >= 0, 1, 0),
           marginint = margin * margin_gr_zero)

  out <- map(1:t_star, ~ {
    
    # 1. Define Win (Dynamic Selection)
    # Construct the variable name as a string based on the current iteration (.x)
    target_col_name <- paste0("wins_next_", .x, "_election")
    
    # Check if the column exists to provide a helpful error if it wasn't calculated yet
    if(!target_col_name %in% names(df)) {
      stop(paste0("Column '", target_col_name, "' not found. Run calculate_kth_win(..., k=", .x, ") first."))
    }

    current_df <- df |>
      # usage of .data[[string]] allows dynamic column selection
      mutate(win = .data[[target_col_name]])
    
    # 2. Define Linear Variables (RHS)
    rhs_vars <- unique(c("margin_gr_zero", 'margin', 'marginint', control_variables))
    
    # 3. Clean Data
    # Filter NAs for all variables involved (Win + RHS + Fixed Effects)
    vars_to_check <- c("win", rhs_vars, fe)
    current_df <- current_df |> 
      filter(across(all_of(vars_to_check), ~ !is.na(.x)))
    
    # 4. Construct Formula and Run Regression
    if(!is.null(fe)){
      # Case: With Fixed Effects
      fml <- xpd(win ~ ..vars | ..fes, ..vars = rhs_vars, ..fes = fe)
      reg <- feols(fml, data = current_df, cluster = cluster) 
      # Note: I added 'cluster = cluster' here assuming you want to apply the cluster arg
      
    } else {
      # Case: No Fixed Effects
      fml <- xpd(win ~ ..vars, ..vars = rhs_vars)
      reg <- feols(fml, data = current_df, cluster = cluster)
    }
    
    # Return the coefficient of interest
    reg$coefficients['margin_gr_zero']
  })
  
  return(out)
}


compute_itt_and_att <- function(df_with_margin_hist,
                                t_star, 
                                dv='log(1+nw0_deflated)', 
                                control_variables = NULL,
                                fe = NULL, 
                                h=NULL,
                                ie=NULL,
                                margin='broad',
                                cluster='naam',
                                kernel='uniform',
                                winsorize=T,
                                cutoff=0,
                                ...){
  # Compute incumbency advantages (Just need point estimates)
  if(is.null(ie)){
  incumbency_advantages <- compute_incumbency_advantages(df_with_margin_hist, t_star, fe, control_variables, cluster)
  incumbency_advantages <- incumbency_advantages |> reduce(c)
  } else if(ie == 'trad'){ 
    incumbency_advantages <- compute_incumbency_advantages_trad(df_with_margin_hist, t_star, h, fe, control_variables, cluster)
    incumbency_advantages <- incumbency_advantages |> reduce(c)
  } else {
    incumbency_advantages <- compute_incumbency_advantages_nwun(df_with_margin_hist, t_star, fe, control_variables, cluster)
    incumbency_advantages <- incumbency_advantages |> reduce(c)
  }
  # Two cases, h='optimal' or h=0
  if(h=='optimal'){
    itt_models <- map(1:t_star, ~ {
      rdd(df_with_margin_hist, 
          dv=dv,
          round=.x,
          try=0,
          fixed_effects=fe, 
          preferred_margin="broad",
          cluster = cluster,
          kernel='uniform',
          winsorize=winsorize,
          cutoff=cutoff)
      
    }
    )
    
  } else if(!is.null(h)){
    h <- h
    itt_models <- map(1:t_star, ~ {
    rdd(df_with_margin_hist, 
               dv=dv,
               round=.x,
               try=0,
               h=h,
               fixed_effects=fe, 
               preferred_margin="broad",
               cluster = cluster,
               kernel=kernel,
               winsorize=winsorize,
               cutoff=cutoff)
    
  }
  )
  } else {
  # If h=NULL, then replace by 0.10
  if(is.null(h)){h <- 0.10}
  # Compute ITT effects + SE (Don't need incumbency advantages) + p
  itt_models <- map(1:t_star, ~ {
    rdd(df_with_margin_hist, 
               dv=dv,
               round=.x,
               try=0,
               h=h,
               fixed_effects=fe, 
               preferred_margin="broad",
               cluster = cluster,
               kernel=kernel,
               winsorize=winsorize,
               cutoff=cutoff)
    
  }
  )
  }
  
  itt_models_output <- map(itt_models, ~ .x |> pluck(2))
  
  # Get the estimates (numbers) and variances - For internal use
  itt_estimates <- map_dbl(itt_models_output, ~ .x$Estimate[1])
  itt_variances <- map_dbl(itt_models_output, ~ .x$se[1])^2
  # Get the SE's and Variance
  # Compute ATT effects + SE (Do need incumbency advantages) - ATT estimates are indexed from t* to 1
  #att_estimates <- c(NULL)
  #att_var_estimates <- c(NULL)
  for(i in t_star:1){
    if(i == t_star){
      # Initialize
      relevant_inc_advtgs <- 0
      relevant_inc_variances <- relevant_inc_advtgs^2
      att_estimates <- itt_estimates[i] 
      att_var_estimates <- itt_variances[i] 
    } else {
      relevant_inc_advtgs <- incumbency_advantages[1:(t_star - i)]
      relevant_inc_variances <- relevant_inc_advtgs^2
      att_this_iteration <- itt_estimates[i] - sum(relevant_inc_advtgs*att_estimates)
      att_var_this_iteration <- itt_variances[i] + sum(relevant_inc_variances*att_var_estimates)
      # Append the att's and the var's
      att_estimates <- c(att_this_iteration, att_estimates)
      att_var_estimates <- c(att_var_this_iteration, att_var_estimates)
    }
  }
  # Return list of inc. advantages, ITT effects + SE, ATT effects + SE
  return(list(incumbency_advantages, itt_models, list(itt_estimates, att_estimates, att_var_estimates)))
  }


compute_itt_and_att_inc <- function(df_with_margin_hist,
                                t_star, 
                                dv='log(1+nw0_deflated)', 
                                control_variables = NULL,
                                fe = NULL, 
                                h=NULL,
                                margin='broad',
                                cluster='naam',
                                kernel='uniform',
                                winsorize=T,
                                cutoff=0,
                                ...){
  # Compute incumbency advantages (Just need point estimates)
  incumbency_advantages <- compute_incumbency_advantages(df_with_margin_hist, t_star, fe=NULL, control_variables, cluster)
  incumbency_advantages <- incumbency_advantages |> reduce(c)
  # Two cases, h='optimal' or h=0
  if(h=='optimal'){
    itt_models <- map(1:t_star, ~ {
      rdd(df_with_margin_hist, 
          dv=dv,
          round=.x,
          try=0,
          fixed_effects=fe, 
          preferred_margin="broad",
          cluster = cluster,
          kernel='uniform',
          winsorize=winsorize,
          cutoff=cutoff)
      
    }
    )
    
  } else if(!is.null(h)){
    print("Im here")
      itt_models <- map(1:t_star, ~ {
      rdd(df_with_margin_hist, 
          dv=dv,
          round=.x,
          try=0,
          h=h,
          fixed_effects=fe, 
          preferred_margin="broad",
          cluster = cluster,
          kernel=kernel,
          winsorize=winsorize,
          cutoff=cutoff)
    
      }
    )
  } else {
    h <- 0.10
    # Compute ITT effects + SE (Don't need incumbency advantages) + p
    itt_models <- map(1:t_star, ~ {
      rdd(df_with_margin_hist, 
          dv=dv,
          round=.x,
          try=0,
          h=h,
          fixed_effects=fe, 
          preferred_margin="broad",
          cluster = cluster,
          kernel=kernel,
          winsorize=winsorize,
          cutoff=cutoff)
      
    }
    )
  }
  
  itt_models_output <- map(itt_models, ~ .x |> pluck(2))
  
  # Get the estimates (numbers) and variances - For internal use
  itt_estimates <- map_dbl(itt_models_output, ~ .x$Estimate[1])
  itt_variances <- map_dbl(itt_models_output, ~ .x$se[1])^2
  # Get the SE's and Variance
  # Compute ATT effects + SE (Do need incumbency advantages) - ATT estimates are indexed from t* to 1
  #att_estimates <- c(NULL)
  #att_var_estimates <- c(NULL)
  for(i in t_star:1){
    if(i == t_star){
      # Initialize
      relevant_inc_advtgs <- 0
      relevant_inc_variances <- relevant_inc_advtgs^2
      att_estimates <- itt_estimates[i] 
      att_var_estimates <- itt_variances[i] 
    } else {
      relevant_inc_advtgs <- incumbency_advantages[1:(t_star - i)]
      relevant_inc_variances <- relevant_inc_advtgs^2
      att_this_iteration <- itt_estimates[i] - sum(relevant_inc_advtgs*att_estimates)
      att_var_this_iteration <- itt_variances[i] + sum(relevant_inc_variances*att_var_estimates)
      # Append the att's and the var's
      att_estimates <- c(att_this_iteration, att_estimates)
      att_var_estimates <- c(att_var_this_iteration, att_var_estimates)
    }
  }
  # Return list of inc. advantages, ITT effects + SE, ATT effects + SE
  return(list(incumbency_advantages, itt_models, list(itt_estimates, att_estimates, att_var_estimates)))
}



# Function to make a table for a compute_itt_and_att object:
# First, a helper to create a panel for a particular t star:
make_itt_att_panel <- function(list_of_itt_att_models, row_names=NULL, colnames=T){
  
  if(is.null(row_names)){
    row_names <- c("Coefficient (ATT)",
                   "SE (ATT)",
                   "Coefficient (ITT)",
                   "SE (ITT)", 
                   "Mean DV Treated",
                   "Mean DV Control",
                   "Effective N (Treated)",
                   "Effective N (Control)",
                   "Bandwidth")
  }
  # Start off with the original results
  original_itt_results <- map(list_of_itt_att_models[[2]], ~ make_table_column(.x))
  # Append the att results to the original results
  ## First, extract the estimate and variances and sample sizes
  att_estimates <- list_of_itt_att_models[[3]][[2]]
  att_variances <- list_of_itt_att_models[[3]][[3]]
  sample_sizes <- map_dbl(list_of_itt_att_models[[2]], ~ .x |> pluck(1) |> nrow())
  ## Calculate t-statistics and p-values
  t_statistics <- att_estimates / sqrt(att_variances)
  df <- sample_sizes - 1
  p_values <- 2 * pt(-abs(t_statistics), df)
  # last p-value should inherit p-value from rdrobust
  p_values[length(p_values)] <- list_of_itt_att_models[[2]][[length(p_values)]][[2]]$pv['Robust',]
  ## Calculate stars
  estimates_with_stars <- map_chr(1:length(att_estimates), ~ case_when(p_values[.x] < 0.01 ~ paste0(as.character(sround(att_estimates[.x], 3)), "***"),
                                                                   p_values[.x] < 0.05 ~ paste0(as.character(sround(att_estimates[.x], 3)), "**"),
                                                                   p_values[.x] < 0.1 ~ paste0(as.character(sround(att_estimates[.x], 3)), "*"),
                                                                   TRUE ~ as.character(sround(att_estimates[.x], 3))))
  # Add them to the corresponding column
  to_be_added <- map(1:length(att_estimates), ~ data.frame(out=c(
    estimates_with_stars[.x], 
    paste0("(",sround(sqrt(att_variances)[.x], 3), ")"))))
  
  # Use bind_rows to add the att coefficient and se, and change names
  columns <- map2(to_be_added, original_itt_results, ~ bind_rows(.x, .y))
  columns_test <- c(list(row_names), columns)
  out <- columns_test |> reduce(bind_cols)  
  if(colnames){
  names_out <- map_chr(1:length(att_estimates), ~ paste0(.x))
  names_out <- c("Round $\\tau$", names_out)
  names(out) <- names_out
  }
  return(out)
}

make_table_att_itt <- function(list_of_panels, panel_titles=NULL,rows_to_retain=NULL, ...){
  # Get the line indices where we want to make different panels
  line_indices <- c(0, seq(from=10, to=10*length(list_of_panels) - 1, by = 10)) 
  t_star_this_occasion <- map_dbl(list_of_panels, ~ .x[[2]] |> length())
  # Create one large data.frame out of this
  large_df <- list_of_panels |>
    map(make_itt_att_panel) |>
    reduce(bind_rows)
    
  if(is.null(panel_titles)){
    imap(line_indices, ~{
      large_df <<- large_df |>
        add_row("...1" = paste0("Panel ", LETTERS[.y], ": t* = ", t_star_this_occasion[.y]),
                .after=line_indices[.y])
    })
  } else{
    imap(line_indices, ~{
      large_df <<- large_df |>
        add_row("...1" = paste0("Panel ", LETTERS[.y], ": ", panel_titles[.y]),
                .after=line_indices[.y])
    } )
  }
    
    # Fill NA's with empty ""
    large_df <- large_df |>
      mutate(across(everything(), ~ ifelse(is.na(.), "", .)))
    
    # Change name again
    names(large_df)[1] <- ""
    out <- datasummary_df(large_df, ...)
    # Keep only the rows desired by the user - defined at the one-panel level
    if(!is.null(rows_to_retain)){
      rows_to_retain <- rows_to_retain + 1
      stop <- length(list_of_panels) -1
      for(i in 1:stop){
        rows_to_retain <- c(rows_to_retain, rows_to_retain + 10)
      }
      panel_headers <- seq(from = 0, to = (length(list_of_panels)-1)*10, by = 10) + 1
      rows_to_retain <- c(rows_to_retain, panel_headers)
      rows_to_retain <- rows_to_retain |> unique() |> sort()
      out <- datasummary_df(large_df[rows_to_retain,], ...)
      return(out)
    }
    return(out)
}

# Make a heterogeneity table
make_heterogeneity_table <- function(list_of_panels, rows_to_retain=NULL, ...){
  # Create one large data.frame out of this
  large_df <- list_of_panels |>
    map(make_itt_att_panel) |>
    reduce(bind_rows)
  # Now create two data.frames to put together
  ## Compute the indices
  indices <- seq(1, nrow(large_df), by = 9)
  left_start <- indices[seq(1, length(list_of_panels), by = 2)]
  left_indices <- left_start |> map(~ seq(from = .x, to = .x + 8, by = 1)) |> reduce(c)
  right_start <- indices[seq(2, length(list_of_panels), by = 2)]
  right_indices <- right_start |> map(~ seq(from = .x, to = .x + 8, by = 1)) |> reduce(c)
  
  left_df <- large_df[left_indices,]
  right_df <- large_df[right_indices, -1] # Drop the redundant column
  large_df <- bind_cols(left_df, right_df)
  
  # Change name again
  names(large_df)[1] <- ""
  out <- large_df
  # Keep only the rows desired by the user - defined at the one-panel level
  if(!is.null(rows_to_retain)){
    rows_to_retain <- map(rows_to_retain, ~ seq(from = .x, by = 9, length.out = length(list_of_panels)/2)) |>
      reduce(c) |> 
      sort()
    out <- large_df[rows_to_retain,]
    return(out)
  }
  return(out)
}


# Make covariate balance table:
create_balance_table <- function(dataset,
                                 variables,
                                 round=0, 
                                 try=0,
                                 far=0.2,
                                 close=0.05, 
                                 cluster='naam',
                                 controls=NULL,
                                 fe=NULL, 
                                 bandwidth=NULL){
  
  # Create the conditional dataset for each variable
  out <- map(variables, 
      ~ { 
        # Create a filtered dataset fine-tuned toward this variable
        filtered_data <- dataset |>
          mutate(custom = eval(parse(text = .x)),
                 far = if_else(between(margin, -far, far), 1, 0),
                 close = if_else(between(margin, -close, close), 1, 0)) |>
          filter(!is.na(custom), !is.na(are_you_winner), !is.na(far), !is.na(close), nwun==round, ntslw==try)
        
        # Implement the fixed effects:
        if(!is.null(fe)){
          filtered_data <- filtered_data |>
            filter(if_all(all_of(fe), ~ !is.na(.x))) |>
            mutate(across(all_of(fe), as.factor))
        }
          
          iv <- paste(fe, collapse = " + ")
          if(is.null(fe)){ iv <- "1"}
          if(is.null(controls)){controls_fml <- "1"} else{controls_fml <- paste0(controls, collapse=' + ')}
          spec <- paste("custom ~ are_you_winner", "+", controls_fml, "|", iv, collapse='')
          
          # Statistics Far
          far_data <- filtered_data |> filter(far==1)
          mod <- feols(as.formula(spec), vcov='hc1', data = far_data)
          far_mean_control <- mean(predict(mod, newdata = subset(far_data, are_you_winner == 0)),na.rm=T)
          far_mean_treat <- far_mean_control + mod$coefficients[1]
          far_p_val <- mod$coeftable[1,][4]
          pv_far <- case_when(far_p_val < 0.01 ~ paste0(sround(far_p_val, 3), "***"),
                                far_p_val < 0.05 ~ paste0(sround(far_p_val, 3), "**"),
                                far_p_val < 0.1 ~ paste0(sround(far_p_val, 3), "*"),
                                TRUE ~ paste0(sround(far_p_val,3))) 
          
          # Statistics Close
          close_data <- filtered_data |> filter(close==1)
          mod <- feols(as.formula(spec), vcov='hc1', data = close_data)
          close_mean_control <- mean(predict(mod, newdata = subset(close_data, are_you_winner == 0)),na.rm=T)
          close_mean_treat <- far_mean_control + mod$coefficients[1]
          close_p_val <- mod$coeftable[1,][4]
          pv_close <- case_when(close_p_val < 0.01 ~ paste0(sround(close_p_val, 3), "***"),
                              close_p_val < 0.05 ~ paste0(sround(close_p_val, 3), "**"),
                              close_p_val < 0.1 ~ paste0(sround(close_p_val, 3), "*"),
                              TRUE ~ paste0(sround(close_p_val,3))) 
          
        # Create regression discontinuity output
          all_terms <- c(controls, fe)
          formula <- reformulate(termlabels = all_terms, response = NULL)
          filtered_data <- filtered_data |> filter(if_all(c(custom, margin, controls, fe), ~ !is.na(.x)))
          if(!is.null(bandwidth)){estimates <- rdrobust(y=filtered_data$custom, 
                                              x=filtered_data$margin,
                                              kernel='uniform', 
                                              covs = model.matrix(formula, data=filtered_data),
                                              h=bandwidth)}
          else{estimates <- rdrobust(y=filtered_data$custom, 
                                     x=filtered_data$margin,
                                     kernel='uniform', 
                                     covs = model.matrix(formula, data=filtered_data))
          }
          # Extract Treatment Effect Estimate
          est <- estimates$Estimate[1] |> sround(3)
          # Extract SE
          se <- estimates$Estimate[3] |> sround(3)
          # P-value and stars
          robust_p_value <- estimates$pv[3] |> sround(3)
          if(is.nan(estimates$pv[3])){robust_p_value<- sround(1, 3)}
          stars = case_when(robust_p_value < 0.01 ~ "***", 
                            robust_p_value < 0.05 ~ "**",
                            robust_p_value < 0.10 ~ "*",
                            TRUE ~ "")
          coef_out = paste0(est, " (", se, ")", stars)
        # Put everything together in a data.frame
        df <- tibble(variable = .x,
                     far_mean_treat = far_mean_treat,
                     far_mean_control = far_mean_control,
                     far_pv = pv_far,
                     close_mean_treat = close_mean_treat,
                     close_mean_control = close_mean_control,
                     close_pv = pv_close,
                     rd_estimate = coef_out)
        
        return(df)
      }   )
  
  # Make a data.frame out of all these lists
  final <- out |> bind_rows()
  return(final)
}

# A dictionary with clean variable names:
implement_variable_names <- function(variable) {
  case_when(
    variable == "rec_lib" ~ "Rec.: Liberal",
    variable == "rec_ar" ~ "Rec.: Protestant",
    variable == "rec_kath" ~ "Rec. Catholic",
    variable == "rec_soc" ~ "Rec. Socialist",
    variable == "party_liberal" ~ "Party: Liberal",
    variable == "party_protestant" ~ "Party: Protestant",
    variable == "party_catholic" ~ "Party: Catholic",
    variable == "party_socialist" ~ "Party: Socialist",
    variable == "ntun" ~ "Number of Tries Until Election",
    variable == "nwun" ~ "Number of Wins Until Election",
    variable == "ntslw" ~ "Number of Tries Since Last Win",
    variable == "year(gebdatum)" ~ "Year of Birth Candidate",
    variable == "age_at_election" ~ "Age at Election Candidate",
    variable == "year" ~ "Election Year",
    variable == "log(kiesdrempel)" ~ "Log (Electoral Threshold)",
    variable == "log(omvang_electoraat)" ~ "Log(Electorate Size)",
    variable == "log(opkomst)" ~ "Log(Turnout)",
    variable == "district_cand_current_turnout" ~ "Turnout", 
    variable == "log(district_cand_current_turnout)" ~ "Log(Turnout)",
    variable == "district_cand_current_hhi" ~ "District Vote HHI",
    variable == "log(1+total_population)" ~ "District Population",
    variable == "industry" ~ "\\% Labor Force Industry District",
    variable == "agriculture" ~ "\\% Labor Force Agriculture District",
    variable == "services" ~ "\\% Labor Force Services District",
    variable == "geref_pct" ~ "\\% Dutch Reformed District",
    variable == "catholic_pct" ~ "\\% Catholic District",
    variable == "hervormd_pct" ~ "\\% Protestant District",
    variable == "log(1+vermogen_tax)" ~ "\\% Paying Wealth Tax District",
    variable == "log(1+income_tax)" ~ "Income Tax Share District",
    variable == "dist_to_hague" ~ "Distance to the Hague - District",
    variable == "bp_industry" ~ "\\% Labor Force Industry Birth Place",
    variable == "bp_agriculture" ~ "\\% Labor Force Agriculture Birth Place",
    variable == "bp_services" ~ "\\% Labor Force Services Birth Place",
    variable == "bp_geref_pct" ~ "\\% Dutch Reformed Birth Place",
    variable == "bp_catholic_pct" ~ "\\% Catholic Birth Place",
    variable == "bp_hervormd_pct" ~ "\\% Protestant Birth Place",
    variable == "bp_dist_to_hague" ~ "Distance to The Hague - BP",
    variable == "before_ek_dum" ~ "Dummy Upper House Before",
    variable == "before_min_dum" ~ "Dummy Minister Before",
    variable == "before_burg_dum" ~ "Dummy Mayor Before",
    variable == "before_weth_dum" ~ "Dummy Alderman Before",
    variable == "before_gedep_dum" ~ "Dummy Deputy Before",
    variable == "before_gemeente_dum" ~ "Dummy Municipal Rep. Before",
    variable == "before_landeigenaar_dum" ~ "Dummy Landowner Before",
    variable == "before_rechter_dum" ~ "Dummy Judge Before",
    variable == "before_judicial_dum" ~ "Dummy Law Before",
    variable == "before_advocaat_dum" ~ "Dummy Lawyer Before",
    variable == "before_bedrijf_dum" ~ "Dummy Business Before",
    variable == "before_politics_dum" ~ "Dummy Politics Before",
    variable == "before_nat_pol_dum" ~ "National Politics Before",
    variable == "before_prov_pol_dum" ~ "Provincial Politics Before",
    variable == "before_city_pol_dum" ~ "Local Politics Before",
    variable == "cand_prev_turnout" ~ "Election Turnout Last Election Candidate",
    variable == "cand_prev_vote_share"  ~ "Vote Share Last Election Candidate",
    variable == "past_margin_1" ~ "Margin $t-1$",
    variable == "past_margin_2" ~ "Margin $t-2$",
    variable == "past_margin_3" ~ "Margin $t-3$",
    variable == "past_margin_4" ~ "Margin $t-4$",
    TRUE ~ variable
  )

}


make_df_from_att_object <- function(att_object){
  t_star <- att_object$att_estimates |> length()
  start <- tibble(" " = c("ATT", "SE (ATT)", "ITT", "SE (ITT)", "N", "Eval. Margin"))
  data_cols <- map_chr(1:t_star, ~ paste0("t=", .x))
  round <- function(x){formatC(x, format="f", digits=3)}
  # Create the correct objects names
  names(att_object$att_estimates) <- data_cols
  names(att_object$att_var_estimates) <- data_cols
  names(att_object$itt_estimates) <- data_cols
  names(att_object$itt_variances) <- data_cols
  # Create stars and parentheses
  # ATT:
  coefficients_att <- map2(att_object$att_estimates, att_object$att_var_estimates, 
       ~ {
         case_when(
           .x/sqrt(.y) > 2.33 ~ paste0(round(.x), "***"),
           .x/sqrt(.y) > 1.95 ~ paste0(round(.x), "**"),
           .x/sqrt(.y) > 1.65 ~ paste0(round(.x), "*"),
           TRUE ~ paste0(round(sqrt(.y)))
         )
       }) |> as_vector()
  standard_errors_att <- map(att_object$att_var_estimates,
                         ~ paste0("(", round(sqrt(.x)), ")")) |> as_vector()
  # ITT:
  coefficients_itt <- map2(att_object$itt_estimates, att_object$itt_variances, 
                           ~ {
                             case_when(
                               .x/sqrt(.y) > 2.33 ~ paste0(round(.x), "***"),
                               .x/sqrt(.y) > 1.95 ~ paste0(round(.x), "**"),
                               .x/sqrt(.y) > 1.65 ~ paste0(round(.x), "*"),
                               TRUE ~ paste0(round(sqrt(.y)))
                             )
                           }) |> as_vector()
  standard_errors_itt <- map(att_object$itt_variances,
                             ~ paste0("(", round(sqrt(.x)), ")")) |> as_vector()
  # Evaluations
  eval_out <- (att_object$eval_up + abs(att_object$eval_down)) / 2 
  eval_out <- eval_out |>
    as.character()
  names(eval_out) <- data_cols
  # No. Obs
  ## To Do
  
  # Put everything in table
  df <- as_tibble(as.list(coefficients_att))
  out <- df |>
    add_row(as_tibble(as.list(standard_errors_att))) |>
    add_row(as_tibble(as.list(coefficients_itt))) |>
    add_row(as_tibble(as.list(standard_errors_itt))) |>
    add_row(as_tibble(as.list(eval_out)))
  
  return(out)
}

qmle <- function(data, 
                round=1,
                try=0,
                dv='ihs(nw0_deflated)',
                control_variables=NULL,
                fixed_effects=NULL,
                preferred_margin='regular',
                cluster='party_granular',
                winsorize=TRUE,
                cutoff=cutoff,
                ...){
  
  # Filter the basic dataset and implement dv
  if(round == 1){
    data <- data |> 
      mutate(dv = eval(parse(text = dv))) |>
      filter(nwun == 0, ntun==try,!is.na(dv)) 
  } else {
    data <- data |> 
      mutate(dv = eval(parse(text = dv))) |>
      filter(nwun == round-1, ntslw==try,!is.na(dv))
  }
  
  data <- data |>
    group_by(naam) |>
    slice_min(abs(margin)) |>
    ungroup()
  
  # Implement, Margin
  if(preferred_margin == 'regular'){
    data <- data |> 
      mutate(effective_margin = margin)
  } else {
    data <- data |> 
      mutate(effective_margin = broad_margin)
  }
  
  # Control variables filter
  if (!is.null(control_variables)) {
    data <- data |>
      filter(if_all(all_of(control_variables), ~ !is.na(.x)))
  }
  
  # Fixed Effects filter
  if(!is.null(fixed_effects)){
    data <- data |>
      filter(if_all(all_of(fixed_effects), ~ !is.na(.x)))
  }
  
  # Cluster filter
  if(!is.null(cluster)){
    data <- data |>
      mutate(cluster = eval(parse(text=cluster))) |>
      filter(!is.na(cluster))
  }
  
  condition <- is.null(control_variables) & is.null(fixed_effects)
  if(!condition){
    all_terms <- c(control_variables, fixed_effects)
    formula <- reformulate(termlabels = all_terms, response = NULL)
  }
  
  # Winsorize
  if(winsorize){
    if(condition){
      bwselector <- rdbwselect(y=data$dv, 
                               x=data$effective_margin, 
                               cluster=data$cluster)
    } else{
      bwselector <- rdbwselect(y=data$dv, 
                               x=data$effective_margin, 
                               cluster=data$cluster, 
                               covs = model.matrix(formula, data=data))
    }
    
    bw <- bwselector$bws[1]
    
    rel_dv <- data |>
      filter(abs(effective_margin) < bw) |>
      select(dv) |> 
      pull()
    
    data <- data |>
      mutate(dv = case_when(dv > quantile(rel_dv, 0.95) ~ quantile(rel_dv, 0.95),
                            dv < quantile(rel_dv, 0.05) ~ quantile(rel_dv, 0.05),
                            TRUE ~ dv))
  }
  
  # Return the model estimates object and the used dataset
  if(condition){
    model_out <- feglm(dv ~ effective_margin + win_this_election + effective_margin*win_this_election, 
                       data= data,
                       family=quasipoisson,
                       weights=~(1/abs(effective_margin)),
                       vcov=~naam)
      
    data_out <- data |> select(naam, dv, effective_margin, verkiezingdatum, district, nwun, ntslw, cluster)
    
  } else{
    model_out <- feglm(dv ~ effective_margin + win_this_election + effective_margin*win_this_election | party_granular + district, 
                       data= data,
                       family=quasipoisson,
                       weights=~(1/abs(effective_margin)),
                       vcov=~naam)
    
    data_out <- data |> select(naam, dv, effective_margin, verkiezingdatum, district, nwun, ntslw, cluster)
    
   
     }
  
  return(list(data_out, model_out))
  
}

rdd_linear_regression <- function(data,
                                  round=1,
                                  try=0,
                                  dv='ihs(nw0_deflated)',
                                  control_variables=NULL,
                                  fixed_effects=NULL,
                                  h=0.1,
                                  preferred_margin='regular',
                                  cluster='naam',
                                  winsorize=TRUE,
                                  cutoff=cutoff,
                                  ...){
  
    # Filter the basic dataset and implement dv
    if(round == 1){
      data <- data |> 
        mutate(dv = eval(parse(text = dv))) |>
        filter(nwun == 0, ntun==try,!is.na(dv)) 
    } else {
      data <- data |> 
        mutate(dv = eval(parse(text = dv))) |>
        filter(nwun == round-1, ntslw==try,!is.na(dv))
    }
    
    data <- data |>
      group_by(naam) |>
      slice_min(abs(margin)) |>
      ungroup()
    
    # Implement, Margin
    if(preferred_margin == 'regular'){
      data <- data |> 
        mutate(effective_margin = margin)
    } else {
      data <- data |> 
        mutate(effective_margin = broad_margin)
    }
    
    # Control variables filter
    if (!is.null(control_variables)) {
      data <- data |>
        filter(if_all(all_of(control_variables), ~ !is.na(.x)))
    }
    
    # Fixed Effects filter
    if(!is.null(fixed_effects)){
      data <- data |>
        filter(if_all(all_of(fixed_effects), ~ !is.na(.x)))
    }
    
    # Cluster filter
    if(!is.null(cluster)){
      data <- data |>
        mutate(cluster = eval(parse(text=cluster))) |>
        filter(!is.na(cluster))
    }
    
    condition <- !is.null(control_variables) & !is.null(fixed_effects)
    if(condition){
      all_terms <- c(control_variables, fixed_effects)
      formula <- reformulate(termlabels = paste0("effective_margin + win_this_election + effective_margin*win_this_election", "+",
                                                 paste0(control_variables, collapse="+"),
                                                   " | ",
                                                 paste0(fixed_effects, collapse="+")), 
                             response = 'dv')
    } else if(!is.null(fixed_effects)){
      formula <- reformulate(termlabels = paste0("effective_margin + win_this_election + effective_margin*win_this_election", "|", c(paste0(fixed_effects, collapse="+"))),
                             response = 'dv')
    } else{
      formula <- reformulate(termlabels = "effective_margin + win_this_election + effective_margin*win_this_election",
                             response = 'dv')
    }
    
    
    # Implement Bandwidth
    data <- data |>
      filter(abs(effective_margin) <= h)
    print(formula)
    # Implement model
    model_out <- feols(formula, 
          data = data,
          vcov=reformulate(termlabels=cluster),
          weights=~1/abs(effective_margin))
    
    return(model_out)
}


# Create balance statistics - for balance table for each round
create_balance_statistic <- function(data, 
  variable, 
  round = 1,
  try = 0,
  control_variables = NULL,
  fixed_effects = NULL,
  preferred_margin = "regular",
  cluster = "party_granular",
  winsorize = TRUE,
  cutoff = 0.1,
  ...) {

  var_quo <- rlang::enquo(variable)
  # CHANGED: Handle both symbols and expressions
  var_name <- tryCatch(
    rlang::as_name(var_quo),
    error = function(e) {
      # If as_name fails (because it's an expression), create a safe name
      deparse(rlang::quo_get_expr(var_quo)) |> 
        paste(collapse = "_") |>
        gsub("[^[:alnum:]_]", "_", x = _)  # Replace special chars with _
    }
  )
  

  # Filter the basic dataset and implement dv
  if (round == 1) {
    data <- data |>
      dplyr::mutate(.temp_var = !!var_quo) |>
      dplyr::filter(nwun == 0, ntun == try, !is.na(.temp_var))
  } else {
    data <- data |>
      dplyr::mutate(.temp_var = !!var_quo) |>
      dplyr::filter(nwun == round - 1, ntslw == try, !is.na(.temp_var))
  }

  data <- data |>
    dplyr::group_by(naam) |>
    dplyr::slice_min(abs(margin)) |>
    dplyr::ungroup()

  # Implement Margin
  if (preferred_margin == "regular") {
    data <- data |> dplyr::mutate(effective_margin = margin)
  } else {
    data <- data |> dplyr::mutate(effective_margin = broad_margin)
  }

  # Implement cut-off
  data <- data |>
    dplyr::filter(abs(effective_margin) < cutoff)

  # Compute mean and sd using the temp column; create informative names
  out <- data |>
    dplyr::summarize(
      !!rlang::sym(paste0("mean_", var_name)) := mean(.data$.temp_var, na.rm = TRUE),
      !!rlang::sym(paste0("sd_",   var_name)) := sd(.data$.temp_var,   na.rm = TRUE),
      nobs = sum(!is.na(.data$.temp_var), .na.rm=TRUE),
      .groups = "drop"
    )

  out
}

# Function to compute F-test from summary stats
f_test_from_summary <- function(means, sds, ns) {
  
  # 1. Basic Constants
  k <- length(means)      # Number of groups
  N <- sum(ns)            # Total sample size
  
  # 2. Calculate Grand Mean (weighted by sample size)
  grand_mean <- sum(means * ns) / N
  
  # 3. Calculate Sum of Squares Between (SSB)
  # Formula: sum( n * (mean_group - mean_grand)^2 )
  SSB <- sum(ns * (means - grand_mean)^2)
  df_between <- k - 1
  MSB <- SSB / df_between
  
  # 4. Calculate Sum of Squares Within (SSW)
  # Formula: sum( (n - 1) * variance )
  SSW <- sum((ns - 1) * sds^2)
  df_within <- N - k
  MSW <- SSW / df_within
  
  # 5. Calculate F-statistic
  F_stat <- MSB / MSW
  
  # 6. Calculate p-value
  p_value <- pf(F_stat, df_between, df_within, lower.tail = FALSE)
  
  # Output
  return(list(
    F_statistic = F_stat,
    df1 = df_between,
    df2 = df_within,
    p_value = p_value
  ))
}

# Stars function
stars <- function(number) {
  out <- case_when(number < 0.01 ~ paste0(number,"***"), 
                    number <= 0.05 ~ paste0(number, "**"),
                    number < 0.10 ~ paste0(number, "*"),
                    TRUE ~ paste0(number))
  return(out)
}
