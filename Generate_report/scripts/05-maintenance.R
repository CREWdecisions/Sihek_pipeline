#   ________________________________________________________________________________________________
#   Set up                                                                                      ####
#   ________________________________________________________________________________________________

# Create a data frame with the circumference of the original trees
# NOTE: This vector must match the order and length of Arboreal ACOs in cleaned_ACO_data.
# SYNTHETIC DEMONSTRATION: fictional tree circumferences (cm), not field measurements.
all_circumference <- c(
  103, 33, 117, 120, 86, 93, 61, 117, 89, 101, 46, 54, 103, 80, 98,
  70, 128, 47, 33, 119, 99, 136, 111, 123, 38, 123, 98, 55, 107, 47,
  117, 42, 114, 32, 144, 41, 150, 135, 142, 41, 103, 40, 47, 114, 96,
  97, 88, 67, 54, 99, 64, 125, 87, 62, 97, 105, 44, 62, 40, 47,
  89, 131, 86, 150, 76, 129, 138, 142, 117, 141, 42, 45, 106, 97, 75,
  148, 145, 141, 37, 92, 69, 35, 149, 45, 48, 83, 30, 103, 59, 71,
  30, 32, 101, 127, 95, 52, 101, 88, 118, 51, 147, 75, 87, 35, 79,
  42, 87, 47, 64, 89, 140, 84, 101, 63, 48, 127, 85, 97, 46, 139,
  57, 94, 135, 99, 112, 69, 106, 144, 141, 40, 112, 93, 142, 38, 101,
  41, 63, 104, 83, 79, 126, 136, 80, 47, 51, 85, 121, 34, 125, 131
)

circumferences_df <- cleaned_ACO_data %>%
  filter(str_detect(ID, "A ")) %>%
  select(patch, ID) %>%
  mutate(circumference = all_circumference)

#   ________________________________________________________________________________________________
#   Replacement                                                                                 ####
#   ________________________________________________________________________________________________

# specify the replacement action based on the decay and date column
replacement <- cleaned_ACO_data %>%
  mutate(
    new_ID = str_extract(ID, "^(G|A)"),
    across(c(surveyed, moved, repaired, replaced), ~ !is.na(.x)),
    check = case_when(
      heavy | replaced ~ "full",
      medium | repaired ~ "partial",
      light | none | moved | surveyed ~ "no",
      TRUE ~ NA_character_
    )
  )

# count how often each replacement action took place grouped by arboreal/ground ACO
replacement_counts <- replacement %>%
  group_by(new_ID, check) %>%
  summarise(number = n(), .groups = "drop")

# count total number of ground ACO
nr_ground_ACO <- replacement_counts %>%
  filter(new_ID == "G", !is.na(check)) %>%
  summarise(total = sum(number)) %>%
  pull(total)

# count total number of arboreal ACO
nr_arboreal_ACO <- replacement_counts %>%
  filter(new_ID == "A", !is.na(check)) %>%
  summarise(total = sum(number)) %>%
  pull(total)

# switch counts to "all" or "none" where applicable
replacement_counts <- replacement_counts %>%
  mutate(
    number_new = case_when(
      new_ID == "G" & number == nr_ground_ACO ~ "all",
      new_ID == "A" & number == nr_arboreal_ACO ~ "all",
      number == 0 ~ "none",
      TRUE ~ as.character(number)
    )
  )

# create data frames to calculate the about of equipment needed
ground_ACO_replacement <- replacement %>%
  select(ID, check, new_ID) %>%
  filter(check == "partial" | check == "full", new_ID == "G")

arboreal_ACO_replacement <- replacement %>%
  select(ID, check, new_ID) %>%
  filter(check == "partial" | check == "full", new_ID == "A") %>%
  left_join(circumferences_df, by = "ID") %>%
  mutate(buffered = circumference + 5)

#   ________________________________________________________________________________________________
#   Clean up                                                                                    ####
#   ________________________________________________________________________________________________

##  ................................................................................................
##  Remove variables                                                                            ####
##  ................................................................................................

rm(all_circumference, circumferences_df, replacement)

##  ................................................................................................
##  Variables in text                                                                           ####
##  ................................................................................................

# # Maintenance
# nrow(cleaned_ACO_data) - missing_ACO
# ACO_summary$surveyed
# ACO_summary$repaired
# ACO_summary$replaced
# ACO_summary$moved
#
# ## Ground ACO
# nr_ground_ACO
# replacement_counts %>% filter(new_ID == "G", check == "full") %>% pull(number_new)
# replacement_counts %>% filter(new_ID == "G", check == "partial") %>% pull(number_new)
# replacement_counts %>% filter(new_ID == "G", check == "no") %>% pull(number_new)
#
# ## Arboreal ACO
# nr_arboreal_ACO
# replacement_counts %>% filter(new_ID == "A", check == "full") %>% pull(number_new)
# replacement_counts %>% filter(new_ID == "A", check == "partial") %>% pull(number_new)
# replacement_counts %>% filter(new_ID == "A", check == "no") %>% pull(number_new)
#
# ## Materials used
# 2 * nrow(ground_ACO_replacement)
# 4 * nrow(ground_ACO_replacement)
# nrow(ground_ACO_replacement)
# ceiling(sum(arboreal_ACO_replacement$buffered, na.rm = TRUE)/100)
# sum(arboreal_ACO_replacement$circumference, na.rm = TRUE)/100
