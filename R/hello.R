# Loading all  necessary libraries
# library(tidyverse)
# load library()
library(janitor)
library(lubridate)
library(dplyr)
library("readr")
# Load the dataset and clean names for better formatting
df <- read_csv("Delta State 3rd UPDATE Line list Report on Human Rabies Outbreak_DumebiNCDC_1st_June_31st_Oct_2023 - Sheet1.csv") %>%
  clean_names()

# Data Cleaning
df_clean <- df %>%
  mutate(
    date_of_report = dmy(date_of_report),
    date_of_investigation = dmy(date_of_investigation),
    date_of_birth = ymd(date_of_birth),
    date_of_outcome = dmy(date_of_outcome)
  )
