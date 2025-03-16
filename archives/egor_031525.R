# this was code I tried using from Allyson, which I ended up not using.
# ## EGO DATA ##
# 
# ego_vars <- data %>% 
#   select(1:526) %>%
#   mutate(egoID = 1:n()) %>%
#   select(egoID, everything())
# 
# 
# ## ALTER DATA
# ### ALTER NAMES ###
# alterlist_vars <- data %>% 
#   select(alt_list_1:alt_list_10) %>%
#   mutate(egoID = 1:n()) %>%
#   select(egoID, everything())
# 
# ### ALTER VARIABLES ###
# alt_vars <- data %>%
#   select(536:2070) %>%
#   mutate(egoID = 1:n()) %>%
#   select(egoID, everything())
# 
# ### ALTER PAIRS ###
# alterpairs_vars <- data %>% 
#   select(ap1_2:ap9_10) %>%
#   mutate(egoID = 1:n()) %>%
#   select(egoID, everything())
# 
# ## MERGED EGO+ALTER DATA ##
# merged1 <- ego_vars %>%
#   inner_join(alterlist_vars, by = "egoID")
# 
# ## MERGE, merge the result with alter_vars
# merged2 <- merged1 %>%
#   inner_join(alt_vars, by = "egoID")
# 
# ## Finally, merge the result with alterpairs_vars
# final_merged <- merged2 %>%
#   inner_join(alterpairs_vars, by = "egoID")