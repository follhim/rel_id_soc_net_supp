#' APA 7 Style Correlation Table with Shifted Descriptives (Lower Triangle)
#' 
#' Creates a properly formatted APA 7 style correlation table with superscript asterisks
#' and proper lower triangle orientation when descriptives are shifted
#'
#' @param data Data frame containing variables for correlation
#' @param filename Output filename (should end in .docx)
#' @param show.conf.interval Whether to display confidence intervals
#' @param show.sig.stars Whether to display significance stars
#' @param show.pvalue Whether to display p-values
#' @param landscape Whether to create landscape-oriented output
#' @param shift.descriptives Whether to display descriptives as rows at bottom
#' @param cor.methods Named vector specifying correlation methods for variables
#' @return An object with the correlation table data
#' @examples
#' # Basic usage
#' enhanced_cor_table(attitude)
#' 
#' # With shifted descriptives
#' enhanced_cor_table(attitude, shift.descriptives = TRUE)
enhanced_cor_table <- function(data, 
                               filename = NA, 
                               show.conf.interval = TRUE, 
                               show.sig.stars = TRUE, 
                               show.pvalue = TRUE, 
                               landscape = TRUE,
                               shift.descriptives = FALSE, 
                               cor.methods = NULL) {
  
  # Check if required packages are installed
  if (!requireNamespace("officer", quietly = TRUE) || 
      !requireNamespace("flextable", quietly = TRUE)) {
    if (!is.na(filename)) {
      warning("Packages 'officer' and 'flextable' are required for DOCX output.\n",
              "Install them using: install.packages(c('officer', 'flextable'))\n",
              "Returning table object without saving file.")
    }
  }
  
  # HELPER FUNCTIONS
  
  # Format numbers according to APA style
  txt_number <- function(x, digits = 2) {
    if (is.na(x)) {
      return(NA)
    }
    
    if (abs(x) < 0.001) {
      return("< .001")
    }
    
    if (abs(x) < 1) {
      formatted <- format(round(x, digits), nsmall = digits)
      return(sub("0\\.", "\\.", formatted))
    } else {
      return(format(round(x, digits), nsmall = digits))
    }
  }
  
  # Format confidence intervals
  txt_ci <- function(ctest) {
    ci <- ctest$conf.int
    ci.text <- paste("[", txt_number(ci[1]), ", ", txt_number(ci[2]), "]", sep = "")
    return(ci.text)
  }
  
  # Format correlation coefficient with stars - preparing for later superscript conversion
  txt_r <- function(ctest, show_stars = TRUE) {
    if (show_stars) {
      if (ctest$p.value < 0.001) {
        return(paste(txt_number(ctest$estimate), "~~~***~~~", sep = ""))
      } else if (ctest$p.value < 0.01) {
        return(paste(txt_number(ctest$estimate), "~~~**~~~", sep = ""))
      } else if (ctest$p.value < 0.05) {
        return(paste(txt_number(ctest$estimate), "~~~*~~~", sep = ""))
      } else {
        return(txt_number(ctest$estimate))
      }
    } else {
      return(txt_number(ctest$estimate))
    }
  }
  
  # Format p-values for display
  txt_p <- function(ctest) {
    if (ctest$p.value < 0.001) {
      return("p < .001")
    } else if (ctest$p.value < 0.01) {
      return("p < .01")
    } else if (ctest$p.value < 0.05) {
      return("p < .05")
    } else {
      return(paste("p = ", txt_number(ctest$p.value), sep = ""))
    }
  }
  
  # Calculate correlation based on method
  calculate_correlation <- function(x, y, method = "pearson") {
    if (method == "spearman") {
      return(cor.test(x, y, method = "spearman"))
    } else if (method == "pointbiserial") {
      # Point-biserial is technically Pearson with a dichotomous variable
      return(cor.test(x, y))
    } else {
      # Default to Pearson
      return(cor.test(x, y))
    }
  }
  
  # Process input data
  data <- as.data.frame(data)
  
  # Keep only numeric columns
  df_col <- dim(data)[2]
  column_is_numeric <- c()
  for (i in 1:df_col) {
    column_is_numeric[i] <- is.numeric(data[,i])
  }
  
  if (!all(column_is_numeric)) {
    warning("Non-numeric columns have been removed from the analysis.")
    data <- data[,column_is_numeric]
  }
  
  # Get dimensions
  number_variables <- ncol(data)
  number_columns <- number_variables - 1
  
  # Initialize matrices for output
  output_cor <- matrix(" ", number_variables, number_variables)
  output_ci <- matrix(" ", number_variables, number_variables)
  output_pvalue <- matrix(" ", number_variables, number_variables)
  output_descriptives <- matrix(" ", number_variables, 3)
  
  # Create variable names
  var_names <- names(data)
  output_variable_names <- paste(as.character(1:number_variables), ". ", var_names, sep="")
  
  # Calculate descriptive statistics
  for (i in 1:number_variables) {
    output_descriptives[i,1] <- as.character(sum(!is.na(data[,i]), na.rm=TRUE))
    output_descriptives[i,2] <- txt_number(mean(data[,i], na.rm=TRUE))
    output_descriptives[i,3] <- txt_number(sd(data[,i], na.rm=TRUE))
  }
  
  # Calculate correlations
  for (i in 1:number_variables) {
    for (j in 1:number_variables) {
      if (j < i) {
        x <- data[,i]
        y <- data[,j]
        
        # Determine correlation method
        method <- "pearson" # default
        if (!is.null(cor.methods)) {
          if (var_names[i] %in% names(cor.methods)) {
            method <- cor.methods[var_names[i]]
          }
          if (var_names[j] %in% names(cor.methods)) {
            method <- cor.methods[var_names[j]]
          }
        }
        
        # Calculate correlation
        ctest <- tryCatch({
          calculate_correlation(x, y, method)
        }, error = function(e) {
          warning(paste("Error calculating correlation between", var_names[i], "and", var_names[j], ":", e$message))
          list(estimate = NA, p.value = NA, conf.int = c(NA, NA))
        })
        
        # Format outputs
        output_cor[i,j] <- txt_r(ctest, show.sig.stars)
        output_ci[i,j] <- txt_ci(ctest)
        output_pvalue[i,j] <- txt_p(ctest)
      }
    }
  }
  
  # Create output table
  if (!shift.descriptives) {
    # Standard format with descriptives in columns
    
    # Create a data frame directly
    df_out <- data.frame(Variable = character(number_variables),
                         N = character(number_variables),
                         M = character(number_variables),
                         SD = character(number_variables),
                         stringsAsFactors = FALSE)
    
    # Add correlation columns
    for (j in 1:number_variables) {
      df_out[paste0(j)] <- ""
    }
    
    # Fill in the data frame
    for (i in 1:number_variables) {
      # Variable name and descriptives
      df_out$Variable[i] <- output_variable_names[i]
      df_out$N[i] <- output_descriptives[i,1]
      df_out$M[i] <- output_descriptives[i,2]
      df_out$SD[i] <- output_descriptives[i,3]
      
      # Correlations
      for (j in 1:number_variables) {
        if (j < i) {
          df_out[i, j+4] <- output_cor[i,j]
        }
      }
    }
    
    # Format column names properly
    colnames(df_out) <- c("Variable", "N", "M", "SD", as.character(1:number_variables))
    
    # Store as output matrix for consistency
    output_matrix <- as.matrix(df_out)
  } 
  else {
    # IMPROVED shifted descriptives with LOWER triangle (not upper)
    
    # Create a data frame for the correlation matrix
    df_out <- data.frame(Variable = character(number_variables),
                         stringsAsFactors = FALSE)
    
    # Add correlation columns
    for (j in 1:number_variables) {
      df_out[paste0(j)] <- ""
    }
    
    # Fill in the data frame with variable names
    for (i in 1:number_variables) {
      df_out$Variable[i] <- output_variable_names[i]
    }
    
    # Fill in LOWER triangle correlations
    for (i in 1:number_variables) {
      for (j in 1:number_variables) {
        if (j < i) {  # This is for lower triangle
          df_out[i, j+1] <- output_cor[i,j]
        }
      }
    }
    
    # Add descriptive statistics rows at the bottom
    n_row <- c("N", output_descriptives[,1])
    m_row <- c("M", output_descriptives[,2])
    sd_row <- c("SD", output_descriptives[,3])
    
    # Combine into final data frame
    df_out_with_desc <- rbind(
      df_out,
      n_row,
      m_row,
      sd_row
    )
    
    # Format column names properly
    colnames(df_out_with_desc) <- c("Variable", as.character(1:number_variables))
    
    # Store as output matrix for consistency
    output_matrix <- as.matrix(df_out_with_desc)
  }
  
  # Create table title and notes
  table_title <- "Descriptive Statistics and Correlations"
  
  # Create APA style notes
  note_text <- "Note. N = number of cases. M = mean. SD = standard deviation."
  
  if (show.sig.stars) {
    sig_note <- "* indicates p < .05. ** indicates p < .01. *** indicates p < .001."
  }
  
  # Add note about correlation methods if provided
  if (!is.null(cor.methods) && length(cor.methods) > 0) {
    methods_note <- "Correlation methods: "
    for (i in 1:length(cor.methods)) {
      var_name <- names(cor.methods)[i]
      method <- cor.methods[i]
      methods_note <- paste(methods_note, var_name, " (", method, ")", 
                            ifelse(i < length(cor.methods), ", ", ""), sep="")
    }
  }
  
  # Create return object
  result <- list(
    table.title = table_title,
    table.body = output_matrix,
    table.note = note_text,
    landscape = landscape
  )
  
  class(result) <- "enhanced.cor.table"
  
  # Print table to console
  cat("\n", table_title, "\n\n")
  print(output_matrix, quote = FALSE)
  cat("\n", note_text, "\n")
  if (show.sig.stars) cat(sig_note, "\n")
  if (!is.null(cor.methods) && length(cor.methods) > 0) cat(methods_note, "\n")
  
  # Create and save DOCX file if filename is provided
  if (!is.na(filename)) {
    if (!requireNamespace("officer", quietly = TRUE) || 
        !requireNamespace("flextable", quietly = TRUE)) {
      warning("Packages 'officer' and 'flextable' are required for DOCX output.")
    } else {
      # Ensure filename ends with .docx (change from .doc to .docx)
      if (grepl("\\.doc$", filename)) {
        filename <- sub("\\.doc$", ".docx", filename)
        warning("Changed file extension from .doc to .docx for better compatibility.")
      } else if (!grepl("\\.docx$", filename)) {
        filename <- paste0(filename, ".docx")
      }
      
      # Create flextable directly from the data frame
      df_table <- as.data.frame(output_matrix, stringsAsFactors = FALSE)
      ft <- flextable::flextable(df_table)
      
      # Style the table according to APA 7 guidelines - NO BOLD anywhere
      # Set font to Times New Roman
      ft <- flextable::font(ft, fontname = "Times New Roman", part = "all")
      
      # Set font size to 12pt
      ft <- flextable::fontsize(ft, size = 12, part = "all")
      
      # Center align cells except the first column (variable names)
      ft <- flextable::align(ft, align = "center", part = "all")
      ft <- flextable::align(ft, align = "left", j = 1, part = "all")
      
      # CLEAR ALL BORDERS FIRST
      ft <- flextable::border_remove(ft)
      
      # Add APA 7 style borders - horizontal lines with SAME width/style
      # Top border - same as other lines
      ft <- flextable::hline_top(ft, border = officer::fp_border(width = 0.5), part = "header")
      
      # Border after header - same as other lines
      ft <- flextable::hline_bottom(ft, border = officer::fp_border(width = 0.5), part = "header")
      
      # Bottom border - same as other lines
      ft <- flextable::hline_bottom(ft, border = officer::fp_border(width = 0.5), part = "body")
      
      # AUTO-FIT THE TABLE
      ft <- flextable::autofit(ft)
      
      # Replace the marker placeholders with actual superscripts
      for (i in 1:dim(df_table)[1]) {
        for (j in 1:dim(df_table)[2]) {
          cell_value <- df_table[i, j]
          
          if (is.character(cell_value) && grepl("~~~\\*\\*\\*~~~", cell_value)) {
            value <- sub("~~~\\*\\*\\*~~~", "", cell_value)
            ft <- flextable::compose(ft, i = i, j = j, 
                                     value = flextable::as_paragraph(
                                       flextable::as_chunk(value),
                                       flextable::as_sup("***")
                                     ))
          } else if (is.character(cell_value) && grepl("~~~\\*\\*~~~", cell_value)) {
            value <- sub("~~~\\*\\*~~~", "", cell_value)
            ft <- flextable::compose(ft, i = i, j = j,
                                     value = flextable::as_paragraph(
                                       flextable::as_chunk(value),
                                       flextable::as_sup("**")
                                     ))
          } else if (is.character(cell_value) && grepl("~~~\\*~~~", cell_value)) {
            value <- sub("~~~\\*~~~", "", cell_value)
            ft <- flextable::compose(ft, i = i, j = j,
                                     value = flextable::as_paragraph(
                                       flextable::as_chunk(value),
                                       flextable::as_sup("*")
                                     ))
          }
        }
      }
      
      # Create a new Word document
      doc <- officer::read_docx()
      
      # Add main table to document (with superscript asterisks)
      doc <- flextable::body_add_flextable(doc, ft)
      
      # Set orientation if landscape
      if (landscape) {
        doc <- officer::body_end_section_landscape(doc)
      }
      
      # Save the document
      tryCatch({
        print(doc, target = filename)
        cat("Table saved to", filename, "\n")
      }, error = function(e) {
        warning("Error saving file: ", e$message)
      })
    }
  }
  
  return(result)
}

# Print method for enhanced.cor.table objects
print.enhanced.cor.table <- function(x, ...) {
  cat("\n", x$table.title, "\n\n")
  print(x$table.body, quote = FALSE)
  cat("\n", x$table.note, "\n")
  invisible(x)
}