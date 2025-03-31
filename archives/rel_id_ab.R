# Check Currents
which(data$rel_identity2 == "Never; Never; Never; Never; Never; Never; Never; Never; Never; Never; Never; Never; Never; Never; Never; Current")

## Check one response
paired_format <- data %>% 
  slice(51) %>% 
  select(rsi_curr_1:rsi_curr_27, rsi_past_1:rsi_past_27) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "name", values_to = "value") %>%
  tidyr::separate(name, into = c("rsi", "type", "index"), sep = "_") %>%
  select(type, index, value) %>%
  tidyr::pivot_wider(names_from = type, values_from = value) %>%
  mutate(formatted = paste0("rsi_past_", index, " ", past, " | rsi_curr_", index, " ", curr))

cat(paired_format$formatted, sep = "\n")

### How were they coded?
data %>%
  slice(279) %>%
  select(rel_identity1, rel_identity2, rel_identity3)


# Participants to Remove
# 279