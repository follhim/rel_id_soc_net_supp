#################### RACE AND ETHNICITY #############################
library(dplyr)
library(stringr)
library(tidyr)

# Full rewrite with only the lookup table approach
# No is_white, is_black, etc. flags

# Step 1: Create the raw race_combo variable
data <- data %>%
  mutate(
    # Create string combinations of all selected race/ethnicity identities
    race_combo = case_when(
      # For each rei_ variable, append the category name if it's selected (1)
      TRUE ~ paste0(
        if_else(rei_1 == 1, "White_", ""),
        if_else(rei_2 == 1, "Black_", ""),
        if_else(rei_3 == 1, "Asian_", ""),
        if_else(rei_4 == 1, "Pacific Islander_", ""),
        if_else(rei_5 == 1, "Native American_", ""),
        if_else(rei_6 == 1, "Native Hawaiian_", ""),
        if_else(rei_7 == 1, "MENA_", ""),
        if_else(rei_8 == 1, "Latine_", ""),
        if_else(rei_9 == 1, "Multiracial_", ""),
        if_else(rei_10 == 1, "Another racial identity_", ""),
        if_else(rei_11 == 1, "Prefer not to answer_", "")
      )
    ),
    
    # Clean up: Remove trailing underscore and handle blank values
    race_combo = case_when(
      race_combo == "" ~ "None selected",
      TRUE ~ str_remove(race_combo, "_$")
    )
  )

# Step 2: Count the frequency of each unique combination (race1)
combo_counts <- data %>%
  count(race_combo, sort = TRUE) %>%
  rename(frequency = n)

# Print out the unique combinations and their frequencies
print("Race1 - Raw combinations of all responses:")
print(combo_counts, n = Inf)

# Step 3: Create a lookup table for race2 categories
race2_lookup <- tribble(
  ~race_combo, ~race2,
  # Single-race categories
  "Asian", "Asian Non-Latine",
  "Black", "Black Non-Latine",
  "Latine", "Latine Non-White",
  "White", "White Non-Latine",
  "MENA", "MENA",
  
  # Special combination
  "White_Latine", "White Latine",
  
  # All other combinations go to Multiracial/ethnic
  "White_Asian", "Multiracial/ethnic",
  "White_Asian_Multiracial", "Multiracial/ethnic",
  "White_Black_Multiracial", "Multiracial/ethnic",
  "Black_Native American", "Multiracial/ethnic",
  "Multiracial", "Multiracial/ethnic",
  "White_Black_Latine_Multiracial", "Multiracial/ethnic",
  "White_Latine_Multiracial", "Multiracial/ethnic",
  "White_MENA", "Multiracial/ethnic",
  "Asian_Latine", "Multiracial/ethnic",
  "Asian_Multiracial", "Multiracial/ethnic",
  "Asian_Pacific Islander", "Multiracial/ethnic",
  "Black_Latine_Multiracial", "Multiracial/ethnic",
  "Latine_Multiracial", "Multiracial/ethnic",
  "White_Black", "Multiracial/ethnic",
  "White_Native American_Latine_Multiracial", "Multiracial/ethnic",
  "Black_Another racial identity", "Multiracial/ethnic",
  "Black_Asian", "Multiracial/ethnic",
  "Black_Prefer not to answer", "Multiracial/ethnic",
  "Multiracial_Another racial identity", "Multiracial/ethnic",
  "Pacific Islander_Latine", "Multiracial/ethnic",
  "White_Another racial identity", "Multiracial/ethnic",
  "White_Black_Asian_Pacific Islander_Native American_Native Hawaiian_MENA_Latine_Multiracial_Another racial identity", "Multiracial/ethnic",
  "White_Native American", "Multiracial/ethnic",
  "White_Native American_Latine", "Multiracial/ethnic",
  "Black_Latine", "Multiracial/ethnic"
)

# Step 4: Apply the lookup table to create the race2 variable
# First, check the structure of the lookup table
print("Structure of race2_lookup:")
str(race2_lookup)

# Apply lookup more explicitly
data <- data %>%
  mutate(
    race2_category = NA_character_  # Start with NA
  )

# Manually handle each mapping 
for (i in 1:nrow(race2_lookup)) {
  combo <- race2_lookup$race_combo[i]
  category <- race2_lookup$race2[i]
  
  # Update the race2_category for matching rows
  data$race2_category[data$race_combo == combo] <- category
}

# Convert to factor with the specified ordering
data <- data %>%
  mutate(
    race2 = factor(
      race2_category,
      levels = c(
        "Asian Non-Latine",
        "Black Non-Latine",
        "Latine Non-White",
        "White Non-Latine", 
        "MENA",
        "White Latine",
        "Multiracial/ethnic"
      )
    )
  )

# Create table showing distribution of race2
race2_distribution <- data %>%
  count(race2) %>%
  mutate(percentage = n / sum(n, na.rm = TRUE) * 100)

print("Race2 distribution:")
print(race2_distribution)

# Show NA values separately
na_count <- sum(is.na(data$race2))
print(paste("Number of NA values in race2:", na_count))

# Optional: Show detailed breakdown of which combinations weren't matched
unmatched_combos <- data %>%
  filter(is.na(race2)) %>%
  count(race_combo, sort = TRUE) %>%
  rename(frequency = n)

print("Combinations not assigned to any race2 category:")
print(unmatched_combos, n = Inf)
#################### GENDER IDENTITY #############################

data <- data %>%
  mutate(gender = case_when(
    is.na(gi) ~ NA,
    gi %in% c(1) ~ "cisman",
    gi %in% c(4) ~ "ciswoman",
    gi %in% c(5, 6, 7, 8, 9, 10) ~ "tgd",
    TRUE ~ NA
  ))


#################### SEXUAL ORIENTATION #############################
library(dplyr)
library(stringr)
library(tidyr)

# Step 1: Create a comprehensive string identifier for all sexual identity combinations
data <- data %>%
  mutate(
    # Create string combinations of all selected sexual identities
    sex_id_combo = case_when(
      # For each si_ variable, append the category name if it's selected (1)
      TRUE ~ paste0(
        if_else(si_1 == 1, "Gay_", ""),
        if_else(si_2 == 1, "Lesbian_", ""),
        if_else(si_3 == 1, "Bisexual_", ""),
        if_else(si_4 == 1, "Pansexual_", ""),
        if_else(si_5 == 1, "Heterosexual/straight_", ""),
        if_else(si_6 == 1, "Queer_", ""),
        if_else(si_7 == 1, "Asexual_", ""),
        if_else(si_8 == 1, "Demisexual_", ""),
        if_else(si_9 == 1, "Questioning/unsure_", ""),
        if_else(si_10 == 1, "Another sexual identity_", "")
      )
    ),
    
    # Clean up: Remove trailing underscore and handle blank values
    sex_id_combo = case_when(
      rowSums(is.na(select(., si_1:si_10))) == 10 ~ NA_character_,  # All NAs
      sex_id_combo == "" ~ "None selected",
      TRUE ~ str_remove(sex_id_combo, "_$")
    ),
    
    # Count selections for reference
    selection_count = rowSums(select(., si_1:si_10) == 1, na.rm = TRUE)
  )

# Step 2: Create sex1 variable - the raw combination string (original combinations)
data <- data %>%
  mutate(
    sex1 = sex_id_combo
  )

# Count the frequency of each sex1 category
sex1_counts <- data %>%
  count(sex1, sort = TRUE) %>%
  rename(frequency = n)

print("Original sexual identity combinations (sex1):")
print(sex1_counts, n = Inf)

# Step 3: Create sex2 - First level of cleaning (Apply rule for Queer and Heterosexual/straight)
data <- data %>%
  mutate(
    # Create a temporary variable for combinations without "Queer"
    temp_combo = str_replace(sex_id_combo, "Queer_", ""),
    temp_combo = str_replace(temp_combo, "_Queer", ""),
    
    # Create a temporary variable for combinations without "Heterosexual/straight"
    temp_combo2 = str_replace(temp_combo, "Heterosexual/straight_", ""),
    temp_combo2 = str_replace(temp_combo2, "_Heterosexual/straight", ""),
    
    # Apply the recoding rules
    sex2 = case_when(
      # Single selections - keep as is
      selection_count == 1 ~ sex_id_combo,
      
      # Nothing selected or NA
      sex_id_combo == "None selected" ~ "None selected",
      is.na(sex_id_combo) ~ NA_character_,
      
      # Rule 1: If combination includes "Queer" and one other identity, use the other identity
      selection_count == 2 & grepl("Queer", sex_id_combo) ~ temp_combo,
      
      # Rule 2: If combination includes "Heterosexual/straight" and one other identity, use the other identity
      selection_count == 2 & grepl("Heterosexual/straight", sex_id_combo) ~ temp_combo2,
      
      # If both rules apply (Queer AND Heterosexual/straight with one other), use the other identity
      selection_count == 3 & grepl("Queer", sex_id_combo) & grepl("Heterosexual/straight", sex_id_combo) ~ 
        str_replace(str_replace(sex_id_combo, "Queer_", ""), "_Queer", "") %>%
        str_replace(., "Heterosexual/straight_", "") %>%
        str_replace(., "_Heterosexual/straight", ""),
      
      # All other combinations remain as they are
      TRUE ~ sex_id_combo
    )
  )

# Step 4: Clean up sex2 to remove any remaining underscores that might be left
data <- data %>%
  mutate(
    sex2 = case_when(
      sex2 == "" ~ "None selected",  # In case removing both parts left an empty string
      TRUE ~ str_remove(sex2, "^_"),  # Remove leading underscore if present
      TRUE ~ str_remove(sex2, "_$")   # Remove trailing underscore if present
    )
  )

# Count the frequency of each sex2 category
sex2_counts <- data %>%
  count(sex2, sort = TRUE) %>%
  rename(frequency = n)

print("Sexual identity combinations after first recoding (sex2):")
print(sex2_counts, n = Inf)

# Step 5: Create sex3 - a simple variable that keeps single identities and labels the rest as "Multiple"
data <- data %>%
  mutate(
    # Count how many identities remain in sex2
    remaining_count = str_count(sex2, "_") + 1,
    
    sex3 = case_when(
      is.na(sex2) ~ NA_character_,
      sex2 == "None selected" ~ "None selected",
      
      # Single identities remain as they are
      remaining_count == 1 ~ sex2,
      
      # All multiple combinations get labeled as "Multiple Sexual Identities"
      TRUE ~ "Multiple Sexual Identities"
    ),
    
    # Convert to factor with logical ordering
    sex3 = factor(
      sex3,
      levels = c(
        "Gay", "Lesbian", "Bisexual", "Pansexual", "Heterosexual/straight",
        "Queer", "Asexual", "Demisexual", "Questioning/unsure", 
        "Another sexual identity", "Multiple Sexual Identities", "None selected"
      )
    )
  )

# Count the frequency of each sex3 category
sex3_counts <- data %>%
  count(sex3, sort = TRUE) %>%
  rename(frequency = n)

print("Sexual identity simplified (sex3):")
print(sex3_counts)

# Step 6: Create sex4 - initial categorization of monosexual vs. plurisexual
data <- data %>%
  mutate(
    # Create helper flags to identify key patterns in sex2
    has_gay_lesbian = grepl("Gay", sex2) | grepl("Lesbian", sex2),
    has_plurisex_identity = grepl("Bisexual", sex2) | grepl("Pansexual", sex2) | grepl("Demisexual", sex2),
    has_asexual = grepl("Asexual", sex2),
    is_queer_only = sex2 == "Queer",  # Only when Queer is the only identity
    is_asexual_only = sex2 == "Asexual",  # Only when Asexual is the only identity
    is_gay_lesbian_combo = sex2 == "Gay_Lesbian" | sex2 == "Lesbian_Gay",  # Specifically the Gay+Lesbian combo
    is_questioning = sex2 == "Questioning/unsure",  # Only when Questioning/unsure is the only identity
    
    # Apply the initial categorization rules
    sex4 = case_when(
      # Missing values
      is.na(sex2) ~ NA_character_,
      sex2 == "None selected" ~ "None selected",
      
      # Rule: Gay_Lesbian combination = Monosexual
      is_gay_lesbian_combo ~ "Monosexual",
      
      # Rule: Monosexual = Gay or Lesbian only, or Gay/Lesbian + Asexual
      (sex2 == "Gay" | sex2 == "Lesbian") ~ "Monosexual",
      (has_gay_lesbian & has_asexual & !has_plurisex_identity & !str_count(sex2, "_") > 1) ~ "Monosexual",
      sex2 == "Heterosexual/straight" ~ "Monosexual",
      
      # Rule: Plurisexual = contains Bisexual, Pansexual, or Demisexual
      has_plurisex_identity ~ "Plurisexual",
      
      # Rule: Asexual alone = Keep as is
      is_asexual_only ~ "Asexual",
      
      # Rule: Queer alone or Queer + Asexual = Keep as is
      is_queer_only ~ "Queer",
      (sex2 == "Queer_Asexual" | sex2 == "Asexual_Queer") ~ "Queer",
      
      # Rule: Questioning/unsure alone = Keep as is
      is_questioning ~ "Questioning/unsure",
      
      # All other cases
      TRUE ~ "Other"
    )
  )

# Count the frequency of each sex4 category
sex4_counts <- data %>%
  count(sex4, sort = TRUE) %>%
  rename(frequency = n)

print("Initial monosexual vs. plurisexual categorization (sex4):")
print(sex4_counts)

# Examine what's in the "Other" category in sex4
other_in_sex4 <- data %>%
  filter(sex4 == "Other") %>%
  count(sex2, sort = TRUE) %>%
  rename(frequency = n)

print("Contents of 'Other' category in sex4:")
print(other_in_sex4, n = Inf)

# Step 7: Create sex5 - final categorization with specific handling of remaining cases
data <- data %>%
  mutate(
    # Final categorization
    sex5 = case_when(
      # Keep all categories from sex4 except "Other"
      sex4 != "Other" ~ sex4,
      
      # Specific combinations from the "Other" category that should be Monosexual
      sex2 == "Gay_Queer_Asexual" ~ "Monosexual",
      sex2 == "Gay_Questioning/unsure" ~ "Monosexual",
      sex2 == "Lesbian_Queer_Asexual" ~ "Monosexual",
      
      # All remaining cases are coded as NA
      TRUE ~ NA_character_
    ),
    
    # Convert to factor with logical ordering
    sex5 = factor(
      sex5,
      levels = c("Monosexual", "Plurisexual", "Asexual", "Queer", "Questioning/unsure", "None selected")
    )
  )

# Count the frequency of each sex5 category
sex5_counts <- data %>%
  count(sex5, sort = TRUE) %>%
  rename(frequency = n)

print("Final monosexual vs. plurisexual categorization (sex5):")
print(sex5_counts)

# See which combinations ended up as NA in sex5
na_in_sex5 <- data %>%
  filter(is.na(sex5)) %>%
  count(sex2, sort = TRUE) %>%
  rename(frequency = n)

print("Combinations that became NA in sex5:")
print(na_in_sex5, n = Inf)
