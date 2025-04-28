#################### RACE AND ETHNICITY #############################
data <- data %>%
  # Step 1: Create race1 variable
  mutate(
    # Count how many race options were selected
    race_selection_count = rowSums(
      select(., rei_1, rei_2, rei_3, rei_4, rei_5, rei_6, rei_7, rei_8, rei_9, rei_10, rei_11) == 1, 
      na.rm = TRUE
    ),
    
    # Create race1 variable with exclusive categories
    race1 = case_when(
      # Check if multiple race options were selected
      race_selection_count > 1 ~ "Multiple",
      
      # Single race selections
      rei_1 == 1 ~ "White",
      rei_2 == 1 ~ "Black",
      rei_3 == 1 ~ "Asian",
      rei_4 == 1 ~ "Pacific Islander",
      rei_5 == 1 ~ "Native American",
      rei_6 == 1 ~ "Native Hawaiian",
      rei_7 == 1 ~ "MENA",
      rei_8 == 1 ~ "Latine",
      rei_9 == 1 ~ "Multiracial",
      rei_10 == 1 ~ "Another racial identity",
      rei_11 == 1 ~ "Prefer not to answer",
      
      # No race selections
      race_selection_count == 0 ~ "None selected",
      
      # Fallback for any other cases
      TRUE ~ "Missing"
    ),
    
    # Convert to factor with logical ordering
    race1 = factor(
      race1,
      levels = c(
        "White", "Black", "Asian", "Pacific Islander", 
        "Native American", "Native Hawaiian", "MENA", "Latine",
        "Multiracial", "Another racial identity", "Multiple",
        "Prefer not to answer", "None selected", "Missing"
      )
    ),
    
    # Step 2: Create race2 variable
    race2 = case_when(
      # If Multiple or Multiracial, recode as Multiracial/ethnic
      race1 %in% c("Multiple", "Multiracial") ~ "Multiracial/ethnic",
      
      # Keep all other categories as they are
      TRUE ~ as.character(race1)
    ),
    
    # Convert to factor with logical ordering
    race2 = factor(
      race2,
      levels = c(
        "White", "Black", "Asian", "Pacific Islander", 
        "Native American", "Native Hawaiian", "MENA", "Latine",
        "Multiracial/ethnic", "Another racial identity",
        "Prefer not to answer", "None selected", "Missing"
      )
    ),
    
    # Step 3: Create race3 as a labeled factor (not numeric)
    race3 = factor(
      case_when(
        race2 == "White" ~ "White",
        race2 == "Black" ~ "Black",
        race2 == "Asian" ~ "Asian",
        race2 == "MENA" ~ "MENA",
        race2 == "Latine" ~ "Latine",
        race2 == "Multiracial/ethnic" ~ "Multiracial/ethnic",
        # Include any other categories that appear in your data
        TRUE ~ NA_character_  # NA for all other categories
      ),
      levels = c(
        "White", "Black", "Asian", "MENA", "Latine", "Multiracial/ethnic"
      )
    )
  )

# Check distributions
table(data$race1, useNA = "ifany")
table(data$race2, useNA = "ifany")
table(data$race3, useNA = "ifany")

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
# Create the variables in multiple steps
data <- data %>%
  # STEP 1: Create sex_id1 with basic categorization and multiple group
  mutate(
    # Count selections
    selection_count = rowSums(select(., si_1:si_10) == 1, na.rm = TRUE),
    
    # Create the initial sex_id1 variable
    sex_id1 = case_when(
      # All NA values
      rowSums(is.na(select(., si_1:si_10))) == 10 ~ NA_character_,
      
      # No selections at all
      selection_count == 0 ~ "None selected",
      
      # Multiple selections
      selection_count > 1 ~ "Multiple",
      
      # Single selections
      si_1 == 1 ~ "Gay",
      si_2 == 1 ~ "Lesbian",
      si_3 == 1 ~ "Bisexual",
      si_4 == 1 ~ "Pansexual",
      si_5 == 1 ~ "Heterosexual/straight",
      si_6 == 1 ~ "Queer",
      si_7 == 1 ~ "Asexual",
      si_8 == 1 ~ "Demisexual",
      si_9 == 1 ~ "Questioning/unsure",
      si_10 == 1 ~ "Another sexual identity",
      
      TRUE ~ NA_character_
    ),
    
    # Convert to factor
    sex_id1 = factor(
      sex_id1,
      levels = c(
        "Gay", "Lesbian", "Bisexual", "Pansexual", "Heterosexual/straight",
        "Queer", "Asexual", "Demisexual", "Questioning/unsure", 
        "Another sexual identity", "Multiple", "None selected"
      )
    )
  ) %>%
  
  # STEP 2: Create sex_id2 by recoding "Multiple" cases into more specific categories
  mutate(
    sex_id2 = case_when(
      # If not multiple, keep the original category
      sex_id1 != "Multiple" ~ as.character(sex_id1),
      
      # Specific multiple categories
      # Both Gay and Lesbian (exclusively)
      si_1 == 1 & si_2 == 1 & rowSums(select(., si_3:si_10) == 1, na.rm = TRUE) == 0 ~ "Lesbian/Gay",
      
      # Both Pansexual and Demisexual
      si_4 == 1 & si_8 == 1 ~ "Plurisexual",
      
      # Either Pansexual OR Demisexual (with other identities)
      (si_4 == 1 | si_8 == 1) ~ "Plurisexual",
      
      # Keep as "Multiple" if none of the above
      TRUE ~ "Multiple"
    ),
    
    # Convert to factor
    sex_id2 = factor(
      sex_id2,
      levels = c(
        "Lesbian/Gay", "Gay", "Lesbian", "Bisexual", 
        "Plurisexual", "Pansexual", "Demisexual", "Asexual", "Questioning/unsure", 
        "Another sexual identity", "Heterosexual/straight", 
        "Queer", "Multiple", "None selected"
      )
    )
  ) %>%
  
  # STEP 3: Create the final dichotomous variable
  mutate(
    plurisexual = case_when(
      sex_id2 %in% c("Gay", "Lesbian", "Lesbian/Gay", "Heterosexual/straight") ~ "Monosexual",
      sex_id2 %in% c("Bisexual", "Plurisexual", "Pansexual", "Demisexual", "Queer", "Asexual") ~ "Plurisexual",
      TRUE ~ NA_character_
    ),
    
    # Convert to factor
    plurisexual = factor(
      plurisexual, 
      levels = c("Monosexual", "Plurisexual")
    )
  )

# Check distributions of each variable
table(data$sex_id1, useNA = "ifany")
table(data$sex_id2, useNA = "ifany")

table(data$plurisexual, useNA = "ifany")