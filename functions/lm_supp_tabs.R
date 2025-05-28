create_lm_table <- function(model, title = NULL, docx_path = "master_tables.docx") {
  require(jtools)
  require(broom)
  require(dplyr)
  require(flextable)
  require(officer)
  
  table <- jtools::summ(model, 
                        digit = 2,
                        scale = TRUE) %>%
    broom::tidy() %>%
    select(-statistic) %>%
    mutate(
      B_SE = sprintf("%.2f (%.2f)", estimate, std.error),
      p.value = sub("^0\\.", ".", sprintf("%.3f", p.value))
    ) %>%
    select(term, B_SE, p.value)
  
  table$CI <- jtools::summ(model, 
                           digit = 2,
                           scale = TRUE,
                           confint = TRUE) %>%
    broom::tidy() %>%
    mutate(CI = sprintf("[%.2f, %.2f]", conf.low, conf.high)) %>%
    pull(CI)
  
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