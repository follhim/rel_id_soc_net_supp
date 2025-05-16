library(tidyverse)
library(jtools)

glm_supp_tab <- function(bivariate_model, control_model, digits_est = 2, digits_p = 3) {
  # Get outputs for both models - for SE and CI
  bivariate_summ <- summ(bivariate_model, digits = digits_p, scale = T)
  bivariate_ci <- summ(bivariate_model, digits = digits_p, scale = T, confint = TRUE)
  
  control_summ <- summ(control_model, digits = digits_p, scale = T)
  control_ci <- summ(control_model, digits = digits_p, scale = T, confint = TRUE)
  
  # Extract all needed tables
  bivariate_coefs <- bivariate_summ$coeftable %>% 
    as.data.frame() %>%
    rownames_to_column("Var")
  
  control_coefs <- control_summ$coeftable %>% 
    as.data.frame() %>%
    rownames_to_column("Var")
  
  bivariate_ci_vals <- bivariate_ci$coeftable %>% 
    as.data.frame() %>%
    rownames_to_column("Var")
  
  control_ci_vals <- control_ci$coeftable %>% 
    as.data.frame() %>%
    rownames_to_column("Var")
  
  # Join the tables
  bivariate_data <- bivariate_coefs %>%
    left_join(bivariate_ci_vals %>% select(Var, `2.5%`, `97.5%`), by = "Var")
  
  control_data <- control_coefs %>%
    left_join(control_ci_vals %>% select(Var, `2.5%`, `97.5%`), by = "Var")
  
  # Create formatting template based on specified digits
  est_format <- paste0("%.", digits_est, "f (%.", digits_est, "f)")
  p_format <- paste0("%.", digits_p, "f")
  ci_format <- paste0("[%.", digits_est, "f, %.", digits_est, "f]")
  
  # Create the formatted tibble with headers as separate rows
  result_table <- bind_rows(
    # Bivariate model header row
    tibble(
      Var = "Bivariate Model",
      `β (SE)` = "",  # Changed to beta symbol
      `p value` = "",
      `95% CI` = ""
    ),
    
    # Bivariate model coefficients
    bivariate_data %>%
      mutate(
        `β (SE)` = sprintf(est_format, Est., `S.E.`),  # Changed to beta symbol
        `p value` = ifelse(p < 0.001, "<0.001", sprintf(p_format, p)),
        `95% CI` = sprintf(ci_format, `2.5%`, `97.5%`)
      ) %>%
      select(Var, `β (SE)`, `p value`, `95% CI`),  # Changed to beta symbol
    
    # Control model header row
    tibble(
      Var = "Control Model",
      `β (SE)` = "",  # Changed to beta symbol
      `p value` = "",
      `95% CI` = ""
    ),
    
    # Control model coefficients
    control_data %>%
      mutate(
        `β (SE)` = sprintf(est_format, Est., `S.E.`),  # Changed to beta symbol
        `p value` = ifelse(p < 0.001, "<0.001", sprintf(p_format, p)),
        `95% CI` = sprintf(ci_format, `2.5%`, `97.5%`)
      ) %>%
      select(Var, `β (SE)`, `p value`, `95% CI`)  # Changed to beta symbol
  )
  
  return(result_table)
}