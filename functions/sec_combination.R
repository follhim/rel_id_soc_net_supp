# Load required libraries
library(dplyr)
library(tibble)

# Assuming your data is in a data frame called 'si_multiple'

# Function to create a string representation of each row's combination
get_combination <- function(row) {
  selected <- names(row)[row == 1]
  if(length(selected) == 0) return("None")
  return(paste(selected, collapse = " + "))
}

# Remove rows with NA values
si_valid <- si_multiple[complete.cases(si_multiple), ]

# Create a vector to store the combinations
combinations <- character(nrow(si_valid))

# Loop through each row to identify the combination
for(i in 1:nrow(si_valid)) {
  combinations[i] <- get_combination(si_valid[i, ])
}

# Count the frequency of each combination
combo_counts <- table(combinations)

# Create a tibble
combinations_tibble <- tibble(
  Combination = names(combo_counts),
  Count = as.numeric(combo_counts)
)

# Calculate percentages
combinations_tibble <- combinations_tibble %>%
  mutate(Percentage = round(Count / nrow(si_valid) * 100, 1)) %>%
  arrange(desc(Count))

# Print summary statistics
cat("Total Valid Responses:", nrow(si_valid), "\n")
cat("Total Unique Combinations:", nrow(combinations_tibble), "\n\n")

# Display the tibble
sex_comb <- combinations_tibble

# If you want to save this to a CSV file
# write_csv(combinations_tibble, "sexual_identity_combinations.csv")