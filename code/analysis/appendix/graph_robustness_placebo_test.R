#dynamic_results.R
library(tinytable); library(patchwork)
source('./code/analysis/regression_tools.R')
create_errorbar_plots <- function(point_estimates, standard_errors, plot_titles) {
  # Input validation
  if (!is.matrix(point_estimates) || !is.matrix(standard_errors)) {
    stop("point_estimates and standard_errors must be matrices")
  }
  if (any(dim(point_estimates) != dim(standard_errors))) {
    stop("point_estimates and standard_errors must have identical dimensions")
  }
  if (nrow(point_estimates) != length(plot_titles)) {
    stop("Number of plot titles must match number of plots (rows in matrices)")
  }
  
  # Load required package
  if (!require(ggplot2)) install.packages("ggplot2")
  library(ggplot2)
  
  # Initialize list to store plots
  plot_list <- list()
  
  # Create each plot
  for (i in 1:nrow(point_estimates)) {
    # Create data frame for current plot
    plot_data <- data.frame(
      x = 1:ncol(point_estimates),
      estimate = point_estimates[i, ],
      se = standard_errors[i, ],
      lower = point_estimates[i, ] - 1.96 * standard_errors[i, ],
      upper = point_estimates[i, ] + 1.96 * standard_errors[i, ]
    )
    
    # Create ggplot
    p <- ggplot(plot_data, aes(x = x, y = estimate)) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
      geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2) +
      geom_point(size = 2) +
      labs(title = plot_titles[i], x = "Index", y = "Estimate") +
      theme_minimal() +
      scale_x_continuous(breaks = 1:ncol(point_estimates))
    
    # Store plot in list
    plot_list[[i]] <- p
  }
  
  return(plot_list)
}

# Import the electoral margin data (unnecessary in the main data set) and control variable settings
fe=c('district', 'party_simple', 'decade')

atts_different_cutoffs <- map(seq(-0.15, 0.15, 0.05), ~
  compute_itt_and_att(data |> filter(naam != "B.H. Heldt", naam != "mr. K.L.J. Cornelis", naam != "mr. L.W.C. Keuchenius"), 
    dv='log(1+nw0_deflated)', 
    t_star=5,
    h=0.2,
    control_variables=NULL,
    cutoff=.x,
    cluster='naam')
)

# Extract the point estimates and the standard errors
# Matrices (9 rows of point estimates × t_star=5 columns)
point_estimates <- atts_different_cutoffs |> map(~ pluck(.x, 3)) |> map(~ pluck(.x, 2)) |> reduce(c) |> matrix(nrow=7,  ncol=5, byrow=T)
standard_errors <- atts_different_cutoffs |> map(~ pluck(.x, 3)) |> map(~ pluck(.x, 3)) |> reduce(c) |> matrix(nrow=7, ncol=5, byrow=T)
titles <- paste("Analysis with Cut-off", seq(-0.15, 0.15, 0.05)[1:7])


# Generate plots

plots <- create_errorbar_plots(point_estimates, standard_errors, titles)

final_plot <- (plots[[1]] + plots[[2]] + plots[[3]])/(plots[[5]] + plots[[6]] + plots[[7]]) +
  plot_annotation(title = 'Placebo Tests with Nonzero Cutoffs (ATT Effects)')

ggsave(filename="./figures/graph_robustness_placebo_test.pdf", width=10)
