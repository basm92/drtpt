library(tidyverse)
# generate plausible ranges of data
c = seq(300, 150000, by = 2000) # cut-off point for observance
sigma = seq(1000, 200000, by = 4000) # standard deviation of wealth
theta = seq(1000, 150000, by = 4000) # effect size


# these are the conditions for a negatively biased parameter estimate
# in the case of truncated wealth (D.1)
df = expand_grid(c, sigma, theta)
df_c <- df |> mutate(condition1 = dnorm((c-theta)/sigma)/(1-pnorm((c-theta)/sigma)) < 
                       dnorm(c/theta)/(1-pnorm(c/theta)))

parameter_bounds <- df_c |>
  filter(condition1 == TRUE) |> 
  summarize(across(c(c, theta, sigma), list(min = ~ min(.x), max = ~ max(.x))))

parameter_bounds

# these are the conditions for a negatively biased parameter estimate 
# in the case of differential sampling (D.3)
df = expand_grid(c, sigma, theta)
df1 <- df |> mutate(condition1 = dnorm(c/theta)/(1-pnorm(c/theta)) > 
                      dnorm(((c-theta)/sigma))/(1-pnorm((c-theta)/sigma)))

df2 <- df1 |> mutate(condition2 = dnorm((c-theta)/sigma)/pnorm((c-theta)/sigma) > 
                       dnorm(c/theta)/pnorm(c/theta))

# compute simulation boundary values
parameter_bounds <- df2 |>
  filter(condition1 == TRUE, condition2 == TRUE) |> 
  summarize(across(c(c, theta, sigma), list(min = ~ min(.x), max = ~ max(.x))))

parameter_bounds
