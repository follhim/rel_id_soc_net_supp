pacman::p_load(tidyverse, memisc, haven, labelled, here)

# Select columns 19 to 2072
data %>%
  dplyr::select(19:2072) %>%
  write_sav(path = here("data", "data_031125.sav"))


sav_data <- read_sav(here("data", "data_031125.sav"))

codebook <- memisc::codebook(sav_data)
Write(codebook, file = here("codebook", "cb_031125.txt"))


data %>%
  dplyr::select(rsi_curr_1:rsi_curr_27, rsi_past_1:rsi_past_27) %>%
  names()

data %>%
  dplyr::select(rsi_curr_1:rsi_curr_27, rsi_past_1:rsi_past_27) %>%
  var_label()
