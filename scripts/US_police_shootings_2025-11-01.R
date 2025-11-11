library(tidyverse)
library(lighthouse)
library(janitor)

## Police Shootings in the United States: 2015-2024
## link to dataset and variable info on Kaggle:
## https://www.kaggle.com/datasets/aquibahmad7/police-shootings-in-the-united-states-2015-2024

# load data
data_raw <- read_csv("Data/2024-07-23-washington-post-police-shootings-export.csv") %>% clean_names()

view(data_raw)
glimpse(data_raw)

data_raw %>% count(armed) %>% in_excel()

# clean up dataset and create new necessary variables 
vic_data <- mutate(data_raw,
  # rename demographic variables (clarifying that they represent victim's info)
  vic_name = name, 
  vic_age = age,
  # convert to logical
  vic_gender = as.logical(gender),
  # derive day, month, and year from date variable 
  year = year(date),
  month = month(date),
  day = day(date),
  armed = case_when(
    armed == "blunt_object" ~ "blunt object",
    # collapsing all unknown/undetermined into single category 
    armed == "undetermined" ~ "unknown",
    # when all previous conditions are FALSE, return the existing value from the armed column --> 
    TRUE ~ armed 
  ),
  # create armed flag
  # include if armed with ANY object
  armed_logical = if_else(
    !str_detect(armed, regex("unknown", ignore_case = TRUE)) & !is.na(armed), # false if unknown or NA 
  TRUE,
  FALSE
),
  # create firearm flag 
  # create logical vector where "TRUE" represents person WAS armed with gun
  firearm = str_detect(armed, regex("gun", ignore_case = TRUE)),
) %>% 
  # parse multiple victim weapon entries into single fields
  # separate into multiple columns, then can use rowSums() to create new var of total count of weapons per person
separate(
    armed,
    into = c("vic_weapon1", "vic_weapon2", "vic_weapon3"),
    sep = ",\\s*",
    fill = "right",
    extra = "drop"
  )

vic_data %>% count(firearm)

vic_data %>% select(vic_weapon1, vic_weapon2, vic_weapon3) %>% in_excel()
vic_data %>% count(vic_weapon1, vic_weapon2, vic_weapon3)






