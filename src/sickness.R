# Load libraries ----------------------------------------------------------

library("tidyverse")
library("lubridate")
library("bbplot")
library("scales")

# Read from files ---------------------------------------------------------

file_path = list.files(path = "data/processed/sickness",
                       pattern = "csv",
                       full.names = TRUE)
sickness <- read_csv(file_path)

# Reformat table ----------------------------------------------------------

sickness <- sickness %>%
  mutate(
    date = as.Date(date, format = "%d.%m.%y"),
    year = year(date),
    sickness = as.factor(sickness)
  )

# Evaluate ----------------------------------------------------------------

sickness %>%
  mutate(sickdays = ifelse(sickness == "Healthy", 0, 1)) %>%
  select(year, sickdays) %>%
  group_by(year) %>%
  summarise(
    sickdays = sum(sickdays),
  )
