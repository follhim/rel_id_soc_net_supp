create_lm_table <- function(base_model, control_model, title = NULL, docx_path = "master_tables.docx") {
  require(jtools)
  require(broom)
  require(dplyr)
  require(flextable)
  require(officer)
  
  # Function to process a single model
  process_model <- function(model, model_name) {
    # Get model summary with confidence intervals
    model_summary <- jtools::summ(model, 
                                  digit = 2,
                                  scale = TRUE,
                                  confint = TRUE)
    
    # Extract tidy results
    tidy_results <- broom::tidy(model_summary)
    
    # Create the formatted table
    table <- tidy_results %>%
      mutate(
        # Format b (SE) column
        `*b* (SE)` = sprintf("%.2f (%.2f)", estimate, std.error),
        
        # Format p-value column with special handling for < .001
        `*p* value` = case_when(
          p.value < 0.001 ~ "< .001",
          TRUE ~ sub("^0\\.", ".", sprintf("%.3f", p.value))
        ),
        
        # Format 95% CI column
        `95% CI` = sprintf("[%.2f, %.2f]", conf.low, conf.high)
      ) %>%
      select(term, `*b* (SE)`, `*p* value`, `95% CI`)
    
    # Add model section header
    header_row <- data.frame(
      term = model_name,
      `*b* (SE)` = "",
      `*p* value` = "",
      `95% CI` = "",
      stringsAsFactors = FALSE
    )
    names(header_row) <- names(table)
    
    # Combine header with data
    result <- rbind(header_row, table)
    return(result)
  }
  
  # Process both models
  base_table <- process_model(base_model, "Bivariate Model")
  control_table <- process_model(control_model, "Control Model")
  
  # Combine tables
  combined_table <- rbind(base_table, control_table)
  
  # Create flextable
  ft <- flextable::flextable(combined_table)
  
  # Format the table
  ft <- flextable::set_table_properties(ft, layout = "autofit")
  ft <- flextable::font(ft, fontname = "Times New Roman", part = "all")
  
  # Make model section headers bold
  model_rows <- which(combined_table$term %in% c("Bivariate Model", "Control Model"))
  ft <- flextable::bold(ft, i = model_rows, part = "body")
  
  # Format column headers to have italicized parts
  ft <- flextable::compose(ft, j = 1, value = flextable::as_paragraph(""), part = "header")
  ft <- flextable::compose(ft, j = 2, value = flextable::as_paragraph(flextable::as_i("b"), " (SE)"), part = "header")
  ft <- flextable::compose(ft, j = 3, value = flextable::as_paragraph(flextable::as_i("p"), " value"), part = "header")
  ft <- flextable::compose(ft, j = 4, value = flextable::as_paragraph("95% CI"), part = "header")
  
  # Add some spacing and formatting
  ft <- flextable::padding(ft, padding = 3, part = "all")
  ft <- flextable::align(ft, align = "left", part = "all")
  ft <- flextable::align(ft, j = 2:4, align = "center", part = "header")
  
  # Add title if provided
  if (!is.null(title)) {
    ft <- flextable::add_header_lines(ft, values = title)
  }
  
  # Show in RStudio
  print(ft)
  
  # Output to Word document
  if (!file.exists(docx_path)) {
    doc <- officer::read_docx()
  } else {
    doc <- officer::read_docx(docx_path)
  }
  doc <- flextable::body_add_flextable(doc, value = ft)
  doc <- officer::body_add_par(doc, " ") # Blank line
  
  print(doc, target = docx_path)
  
  return(ft)
}