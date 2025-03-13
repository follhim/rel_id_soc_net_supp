# Check Currents
which(data$rel_identity1 == "Current; Former")

## Check one response
paired_format <- data %>% 
  slice(126) %>% 
  select(rsi_curr_1:rsi_curr_27, rsi_past_1:rsi_past_27) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "name", values_to = "value") %>%
  tidyr::separate(name, into = c("rsi", "type", "index"), sep = "_") %>%
  select(type, index, value) %>%
  tidyr::pivot_wider(names_from = type, values_from = value) %>%
  mutate(formatted = paste0("rsi_past_", index, " ", past, " | rsi_curr_", index, " ", curr))

cat(paired_format$formatted, sep = "\n")

### How were they coded?
data %>%
  slice(123) %>%
  select(rel_identity1, rel_identity2, rel_identity3)

### Decision = Current ###

# Former Abnormalities
which(data$rel_identity1 == "Former; Former")

## 5 ###
paired_format <- data %>% 
  slice(5) %>% 
  select(rsi_curr_1:rsi_curr_27, rsi_past_1:rsi_past_27) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "name", values_to = "value") %>%
  tidyr::separate(name, into = c("rsi", "type", "index"), sep = "_") %>%
  select(type, index, value) %>%
  tidyr::pivot_wider(names_from = type, values_from = value) %>%
  mutate(formatted = paste0("rsi_past_", index, " ", past, " | rsi_curr_", index, " ", curr)) 

cat(paired_format$formatted, sep = "\n")

data %>%
  slice(5) %>%
  select(rel_identity1, rel_identity2, rel_identity3)

### Decison: Former ###

## 53 ###
paired_format <- data %>% 
  slice(53) %>% 
  select(rsi_curr_1:rsi_curr_27, rsi_past_1:rsi_past_27) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "name", values_to = "value") %>%
  tidyr::separate(name, into = c("rsi", "type", "index"), sep = "_") %>%
  select(type, index, value) %>%
  tidyr::pivot_wider(names_from = type, values_from = value) %>%
  mutate(formatted = paste0("rsi_past_", index, " ", past, " | rsi_curr_", index, " ", curr)) 

cat(paired_format$formatted, sep = "\n")

data %>%
  slice(53) %>%
  select(rel_identity1, rel_identity2, rel_identity3)

### Decison: Former ###

## 61 ##
paired_format <- data %>% 
  slice(61) %>% 
  select(rsi_curr_1:rsi_curr_27, rsi_past_1:rsi_past_27) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "name", values_to = "value") %>%
  tidyr::separate(name, into = c("rsi", "type", "index"), sep = "_") %>%
  select(type, index, value) %>%
  tidyr::pivot_wider(names_from = type, values_from = value) %>%
  mutate(formatted = paste0("rsi_past_", index, " ", past, " | rsi_curr_", index, " ", curr)) 

cat(paired_format$formatted, sep = "\n")

data %>%
  slice(61) %>%
  select(rel_identity1, rel_identity2, rel_identity3)

### Decison: Former ###

## 85 ##
paired_format <- data %>% 
  slice(85) %>% 
  select(rsi_curr_1:rsi_curr_27, rsi_past_1:rsi_past_27) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "name", values_to = "value") %>%
  tidyr::separate(name, into = c("rsi", "type", "index"), sep = "_") %>%
  select(type, index, value) %>%
  tidyr::pivot_wider(names_from = type, values_from = value) %>%
  mutate(formatted = paste0("rsi_past_", index, " ", past, " | rsi_curr_", index, " ", curr)) 

cat(paired_format$formatted, sep = "\n")

data %>%
  slice(5) %>%
  select(rel_identity1, rel_identity2, rel_identity3)

## 99 ###
paired_format <- data %>% 
  slice(5) %>% 
  select(rsi_curr_1:rsi_curr_27, rsi_past_1:rsi_past_27) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "name", values_to = "value") %>%
  tidyr::separate(name, into = c("rsi", "type", "index"), sep = "_") %>%
  select(type, index, value) %>%
  tidyr::pivot_wider(names_from = type, values_from = value) %>%
  mutate(formatted = paste0("rsi_past_", index, " ", past, " | rsi_curr_", index, " ", curr)) 

cat(paired_format$formatted, sep = "\n")

data %>%
  slice(5) %>%
  select(rel_identity1, rel_identity2, rel_identity3)

## 128 ###
paired_format <- data %>% 
  slice(5) %>% 
  select(rsi_curr_1:rsi_curr_27, rsi_past_1:rsi_past_27) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "name", values_to = "value") %>%
  tidyr::separate(name, into = c("rsi", "type", "index"), sep = "_") %>%
  select(type, index, value) %>%
  tidyr::pivot_wider(names_from = type, values_from = value) %>%
  mutate(formatted = paste0("rsi_past_", index, " ", past, " | rsi_curr_", index, " ", curr)) 

cat(paired_format$formatted, sep = "\n")

data %>%
  slice(5) %>%
  select(rel_identity1, rel_identity2, rel_identity3)

## 158 ###
paired_format <- data %>% 
  slice(5) %>% 
  select(rsi_curr_1:rsi_curr_27, rsi_past_1:rsi_past_27) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "name", values_to = "value") %>%
  tidyr::separate(name, into = c("rsi", "type", "index"), sep = "_") %>%
  select(type, index, value) %>%
  tidyr::pivot_wider(names_from = type, values_from = value) %>%
  mutate(formatted = paste0("rsi_past_", index, " ", past, " | rsi_curr_", index, " ", curr)) 

cat(paired_format$formatted, sep = "\n")

data %>%
  slice(5) %>%
  select(rel_identity1, rel_identity2, rel_identity3)

## 167 ###
paired_format <- data %>% 
  slice(5) %>% 
  select(rsi_curr_1:rsi_curr_27, rsi_past_1:rsi_past_27) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "name", values_to = "value") %>%
  tidyr::separate(name, into = c("rsi", "type", "index"), sep = "_") %>%
  select(type, index, value) %>%
  tidyr::pivot_wider(names_from = type, values_from = value) %>%
  mutate(formatted = paste0("rsi_past_", index, " ", past, " | rsi_curr_", index, " ", curr)) 

cat(paired_format$formatted, sep = "\n")

data %>%
  slice(5) %>%
  select(rel_identity1, rel_identity2, rel_identity3)

## 179 ###
paired_format <- data %>% 
  slice(5) %>% 
  select(rsi_curr_1:rsi_curr_27, rsi_past_1:rsi_past_27) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "name", values_to = "value") %>%
  tidyr::separate(name, into = c("rsi", "type", "index"), sep = "_") %>%
  select(type, index, value) %>%
  tidyr::pivot_wider(names_from = type, values_from = value) %>%
  mutate(formatted = paste0("rsi_past_", index, " ", past, " | rsi_curr_", index, " ", curr)) 

cat(paired_format$formatted, sep = "\n")

data %>%
  slice(5) %>%
  select(rel_identity1, rel_identity2, rel_identity3)


## 215 ###
paired_format <- data %>% 
  slice(5) %>% 
  select(rsi_curr_1:rsi_curr_27, rsi_past_1:rsi_past_27) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "name", values_to = "value") %>%
  tidyr::separate(name, into = c("rsi", "type", "index"), sep = "_") %>%
  select(type, index, value) %>%
  tidyr::pivot_wider(names_from = type, values_from = value) %>%
  mutate(formatted = paste0("rsi_past_", index, " ", past, " | rsi_curr_", index, " ", curr)) 

cat(paired_format$formatted, sep = "\n")

data %>%
  slice(5) %>%
  select(rel_identity1, rel_identity2, rel_identity3)


## 246 ###
paired_format <- data %>% 
  slice(5) %>% 
  select(rsi_curr_1:rsi_curr_27, rsi_past_1:rsi_past_27) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "name", values_to = "value") %>%
  tidyr::separate(name, into = c("rsi", "type", "index"), sep = "_") %>%
  select(type, index, value) %>%
  tidyr::pivot_wider(names_from = type, values_from = value) %>%
  mutate(formatted = paste0("rsi_past_", index, " ", past, " | rsi_curr_", index, " ", curr)) 

cat(paired_format$formatted, sep = "\n")

data %>%
  slice(5) %>%
  select(rel_identity1, rel_identity2, rel_identity3)


## 262 ###
paired_format <- data %>% 
  slice(5) %>% 
  select(rsi_curr_1:rsi_curr_27, rsi_past_1:rsi_past_27) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "name", values_to = "value") %>%
  tidyr::separate(name, into = c("rsi", "type", "index"), sep = "_") %>%
  select(type, index, value) %>%
  tidyr::pivot_wider(names_from = type, values_from = value) %>%
  mutate(formatted = paste0("rsi_past_", index, " ", past, " | rsi_curr_", index, " ", curr)) 

cat(paired_format$formatted, sep = "\n")

data %>%
  slice(5) %>%
  select(rel_identity1, rel_identity2, rel_identity3)


## 304 ###
paired_format <- data %>% 
  slice(5) %>% 
  select(rsi_curr_1:rsi_curr_27, rsi_past_1:rsi_past_27) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "name", values_to = "value") %>%
  tidyr::separate(name, into = c("rsi", "type", "index"), sep = "_") %>%
  select(type, index, value) %>%
  tidyr::pivot_wider(names_from = type, values_from = value) %>%
  mutate(formatted = paste0("rsi_past_", index, " ", past, " | rsi_curr_", index, " ", curr)) 

cat(paired_format$formatted, sep = "\n")

data %>%
  slice(5) %>%
  select(rel_identity1, rel_identity2, rel_identity3)


## 306 ###
paired_format <- data %>% 
  slice(5) %>% 
  select(rsi_curr_1:rsi_curr_27, rsi_past_1:rsi_past_27) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "name", values_to = "value") %>%
  tidyr::separate(name, into = c("rsi", "type", "index"), sep = "_") %>%
  select(type, index, value) %>%
  tidyr::pivot_wider(names_from = type, values_from = value) %>%
  mutate(formatted = paste0("rsi_past_", index, " ", past, " | rsi_curr_", index, " ", curr)) 

cat(paired_format$formatted, sep = "\n")

data %>%
  slice(5) %>%
  select(rel_identity1, rel_identity2, rel_identity3)
