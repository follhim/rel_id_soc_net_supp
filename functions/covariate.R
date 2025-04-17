check_correlations <- function(data, focal_vars, demo_vars, significance_level = 0.05) {
  library(dplyr)
  library(tidyr)
  library(purrr)
  
  # Function to calculate correlation and p-value
  cor_test <- function(x, y) {
    test <- cor.test(x, y)
    c(correlation = test$estimate, p_value = test$p.value)
  }
  
  # Calculate correlations and p-values
  results <- expand.grid(focal = focal_vars, demo = demo_vars) %>%
    mutate(
      cor_results = map2(
        focal, demo, 
        ~cor_test(data[[.x]], data[[.y]])
      )
    ) %>%
    unnest_wider(cor_results)
  
  # Filter significant correlations
  significant <- results %>%
    filter(p_value < significance_level) %>%
    arrange(focal, p_value)
  
  return(significant)
}