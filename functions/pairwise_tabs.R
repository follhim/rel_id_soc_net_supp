create_pairwise_table <- function(model, specs, method = "tukey", digits = 2, 
                                  title = NULL, docx_path = "master_tables.docx") {
  require(emmeans)
  require(dplyr)
  require(flextable)
  require(officer)
  
  # Get emmeans and effect sizes
  em_results <- emmeans(model, specs = specs) %>%
    eff_size(sigma = sigma(model), 
             edf = df.residual(model),
             method = method)
  
  results_df <- as.data.frame(em_results)
  n_comparisons <- nrow(results_df)
  
  # Get marginal means for M and SD columns
  marginal_means <- emmeans(model, specs = specs)
  means_df <- as.data.frame(marginal_means)
  
  # Extract the grouping variable name and values
  group_var <- all.vars(as.formula(paste("~", specs)))[1]
  group_levels <- means_df[[group_var]]
  
  # Get the original data to calculate SDs by group
  model_data <- model$model
  group_sds <- model_data %>%
    group_by(!!sym(group_var)) %>%
    summarise(sd_val = sd(!!sym(names(model_data)[1]), na.rm = TRUE), .groups = 'drop') %>%
    arrange(!!sym(group_var))
  
  # Create M(SD) format
  m_sd_values <- paste0(round(means_df$emmean, digits), " (", 
                        round(group_sds$sd_val, digits), ")")
  
  # Use group levels directly for pairwise comparison headers
  # Assuming standard order: 1vs2, 1vs3, 2vs3 for 3 groups
  if (length(group_levels) == 3) {
    first_labels <- c(group_levels[1], group_levels[1], group_levels[2])
    second_labels <- c(group_levels[2], group_levels[3], group_levels[3])
  } else {
    # Fallback to parsing contrast labels
    contrast_parts <- strsplit(as.character(results_df$contrast), " - ")
    first_labels <- sapply(contrast_parts, `[`, 1)
    second_labels <- sapply(contrast_parts, `[`, 2)
  }
  
  # Prepare pairwise comparison values
  est <- round(results_df$effect.size, digits)
  ci <- paste0("[", round(results_df$lower.CL, digits), ", ", round(results_df$upper.CL, digits), "]")
  
  # Create data row with M(SD) columns first, then pairwise comparisons
  m_sd_cols <- as.data.frame(t(m_sd_values), stringsAsFactors = FALSE)
  colnames(m_sd_cols) <- paste0("group", seq_len(length(group_levels)))
  
  # Interleave pairwise comparison columns: Estimate, CI for each comparison
  pairwise_data <- as.data.frame(as.list(c(rbind(est, ci))), stringsAsFactors = FALSE)
  pairwise_col_keys <- as.vector(rbind(
    paste0("comp", seq_len(n_comparisons), "_first"),
    paste0("comp", seq_len(n_comparisons), "_second")
  ))
  colnames(pairwise_data) <- pairwise_col_keys
  
  # Combine M(SD) and pairwise data
  data_row <- cbind(m_sd_cols, pairwise_data)
  
  # Create column keys for header
  m_sd_col_keys <- paste0("group", seq_len(length(group_levels)))
  all_col_keys <- c(m_sd_col_keys, pairwise_col_keys)
  
  # Header data frame for flextable multi-row header
  # M(SD) columns - hardcoded group names
  m_sd_header <- data.frame(
    col_keys = m_sd_col_keys,
    Group1 = c("Current", "Former", "Never"),
    Group2 = rep("M (SD)", 3),
    stringsAsFactors = FALSE
  )
  
  # Pairwise comparison columns - hardcoded comparison names
  pairwise_header <- data.frame(
    col_keys = pairwise_col_keys,
    Group1 = c("Current", "Former", "Current", "Never", "Former", "Never"),
    Group2 = rep(c("Estimate", "95% CI"), 3),
    stringsAsFactors = FALSE
  )
  
  # Combine headers
  header_df <- rbind(m_sd_header, pairwise_header)
  
  # Create flextable
  ft <- flextable::flextable(data_row)
  ft <- flextable::set_header_df(ft, mapping = header_df, key = "col_keys")
  ft <- flextable::set_table_properties(ft, layout = "autofit")
  ft <- flextable::font(ft, fontname = "Times New Roman", part = "all")
  ft <- flextable::align(ft, align = "center", part = "all")
  ft <- flextable::bold(ft, part = "header")
  
  # Add horizontal lines below each header row and data row (thin)
  n_header <- flextable::nrow_part(ft, part = "header")
  ft <- flextable::hline(ft, i = 1:n_header, border = officer::fp_border(width = 0.75), part = "header")
  ft <- flextable::hline(ft, i = 1, border = officer::fp_border(width = 1, color = "#333333"), part = "body")
  
  if (!is.null(title)) {
    ft <- flextable::add_header_lines(ft, values = title)
  }
  
  ft # Show table in RStudio
  
  # Output to Word document
  if (!file.exists(docx_path)) {
    doc <- officer::read_docx()
  } else {
    doc <- officer::read_docx(docx_path)
  }
  doc <- flextable::body_add_flextable(doc, value = ft)
  doc <- officer::body_add_par(doc, " ") # Blank line
  
  print(doc, target = docx_path)
  ft
}