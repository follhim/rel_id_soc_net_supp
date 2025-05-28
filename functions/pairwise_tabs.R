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
  
  # Split contrast labels into two parts for each comparison
  contrast_parts <- strsplit(as.character(results_df$contrast), " - ")
  first_labels <- sapply(contrast_parts, `[`, 1)
  second_labels <- sapply(contrast_parts, `[`, 2)
  
  # Prepare value row
  est <- round(results_df$effect.size, digits)
  ci <- paste0("[", round(results_df$lower.CL, digits), ", ", round(results_df$upper.CL, digits), "]")
  
  # Interleave columns: Estimate, CI for each comparison
  data_row <- as.data.frame(as.list(c(rbind(est, ci))), stringsAsFactors = FALSE)
  
  # Assign unique colnames
  col_keys <- as.vector(rbind(
    paste0("comp", seq_len(n_comparisons), "_first"),
    paste0("comp", seq_len(n_comparisons), "_second")
  ))
  colnames(data_row) <- col_keys
  
  # Header data frame for flextable multi-row header
  header_df <- data.frame(
    col_keys = col_keys,
    Group1 = as.vector(rbind(first_labels, second_labels)),
    Group2 = rep(c("Estimate", "95% CI"), n_comparisons),
    stringsAsFactors = FALSE
  )
  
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
  
  print(ft) # Show table in RStudio
  
  # Output to Word document
  if (!file.exists(docx_path)) {
    doc <- officer::read_docx()
  } else {
    doc <- officer::read_docx(docx_path)
  }
  doc <- flextable::body_add_flextable(doc, value = ft)
  doc <- officer::body_add_par(doc, " ") # Blank line
  
  print(doc, target = docx_path)
  invisible(ft)
}