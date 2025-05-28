create_anova_table <- function(model, title = NULL, docx_path = "master_tables.docx") {
  require(car)
  require(broom)
  require(dplyr)
  require(flextable)
  require(officer)
  
  # Compute ANOVA table
  table <- car::Anova(model, type = 3) %>%
    broom::tidy() %>%
    select(term, statistic, df, p.value) %>%
    mutate(
      statistic = round(statistic, 3),
      df = round(df, 3),
      p.value = ifelse(is.na(p.value), NA, sub("^0\\.", ".", sprintf("%.3f", p.value)))
    )
  
  # Create flextable
  ft <- flextable::flextable(table)
  ft <- flextable::set_table_properties(ft, layout = "autofit")
  ft <- flextable::font(ft, fontname = "Times New Roman", part = "all")
  
  # Add title if provided
  if (!is.null(title)) {
    ft <- flextable::add_header_lines(ft, values = title)
  }
  
  print(ft) # Show in RStudio
  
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