#12_add_incumbency_advantages
library(parallel); library(tidyverse)
data <- read_csv2('./data/interim_data/elections_with_lifespan_and_misc.csv')

# Function to calculate whether a person wins the k'th election after the current one
calculate_kth_win <- function(data, k) {
  
  # Step 1: Summarize participation per date
  # Reduce multiple districts on one date to a single "participation event"
  participation_sequence <- data |>
    mutate(verkiezingdatum = as.Date(verkiezingdatum)) |>
    group_by(naam_enc, verkiezingdatum) |>
    summarise(
      # Did they win at least one district on this date?
      won_any_on_date = any(are_you_winner, na.rm = TRUE),
      .groups = "drop"
    ) |>
    
    # Step 2: Order chronologically and look ahead k steps
    arrange(naam_enc, verkiezingdatum) |>
    group_by(naam_enc) |>
    mutate(
      # lead(x, n = k) grabs the value k rows ahead.
      # default = FALSE ensures that if there is no k-th election (retirement), 
      # the result is FALSE.
      wins_kth_next = lead(won_any_on_date, n = k, default = FALSE)
    ) |>
    ungroup() |>
    select(naam_enc, verkiezingdatum, wins_kth_next)

  # Step 3: Join back to original data
  # We construct a dynamic column name so you know which 'k' was calculated
  col_name <- paste0("wins_next_", k, "_election")
  
  data |>
    mutate(verkiezingdatum = as.Date(verkiezingdatum)) |>
    left_join(participation_sequence, by = c("naam_enc", "verkiezingdatum")) |>
    # Rename the generic column to something specific based on k
    rename(!!col_name := wins_kth_next)
}

data <- map(1:7, ~ calculate_kth_win(data, k = .x)) |> reduce(left_join)

# Second way 
## The first order incumbency advantage is the likelihood that you ever 
## get elected for the t'th time given that you're elected for the t-1'th time
count_number_times_elected_in_total <- function(row, df){
  nm <- row$naam
  df |> 
    filter(naam == nm) |>
    summarize(total_wins = sum(win_this_election)) |>
    pull(total_wins)
}

df <- data
information <- mclapply(1:nrow(data), function(i) count_number_times_elected_in_total(data[i,], df), mc.cores = detectCores())
information <- information |> reduce(c)

data <- data |>
  mutate(total_no_wins = information)

data |> write_csv2("./data/analysis/final_dataset.csv")
