library(tidyverse)
library(readxl)
library(camrprojects)

chr_file_path <- '/Users/brynevohr/Dropbox (Partners HealthCare)/Systematic Review/'

df_data_raw <- read_xlsx(path = file.path(chr_file_path, 'Effect Size Coding.xlsx'), sheet = 'Sheet2') |>
  filter(!is.na(Outcome)) |>
  select(-c(contains('Question'), contains('Comment')))

df_raw_means <- df_data_raw |>
  filter(!is.na(M1)) |>
  select(-starts_with('Count'))

df_raw_counts <- df_data_raw |>
  filter(!is.na(`Count1 (using)`)) |>
  select(-c(starts_with('M'), starts_with('SD'), starts_with('SE')))




