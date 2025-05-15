vars <- c("White", "Black", "Asian", "Pacific Islander", 
          "Native American", "Native Hawaiian", "Latine", "MENA", 
          "Multiracial", "Another", "Refused")

# Create a function to generate a descriptive label for each combination
create_combination_label <- function(row) {
  selected <- names(row)[row == 1]
  if (length(selected) == 0) return("None selected")
  paste(selected, collapse = " + ")
}

# Create the frequency table of combinations
race_combination <- re_mult_dat %>%
  # Select only the variables of interest
  select(all_of(vars)) %>%
  # Group by all variables to find unique combinations
  group_by(across(all_of(vars))) %>%
  # Count occurrences of each combination
  summarize(frequency = n(), .groups = "drop") %>%
  # Filter to only include rows where at least one variable equals 1
  filter(rowSums(across(all_of(vars))) > 0) %>%
  # Add a descriptive label for each combination
  mutate(combination = apply(select(., all_of(vars)), 1, create_combination_label)) %>%
  # Reorder columns for better readability
  select(combination, frequency, everything()) %>%
  # Sort by frequency in descending order
  arrange(desc(frequency))

# View the result
print(race_combination, n = Inf)  # Print all rows