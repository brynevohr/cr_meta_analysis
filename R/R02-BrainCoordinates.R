# R01-BrainCoordinates.R
# Prep brain coordinate files for analysis.
#
# Maintained by Bryn Evohr <bevohr@mgh.harvard.edu>.
# Last Modified: 2024-07-18

#### Load Libraries and Data ####

library(tidyverse)
library(readxl)
library(camrprojects)

# update file path with the location of Dropbox on your computer
chr_file_path <- '/Users/brynevohr/Dropbox (Partners HealthCare)/Systematic Review'

df_software_raw <- read.csv(file.path(chr_file_path, 'software_analysis.07.09.24.csv')) |>
  select(Study.ID, File.Type, Txt.File) |>
  mutate(
    Study.ID = Study.ID |> recode('Vollstädt-Klein 2011' = 'Vollstadt-Klein 2011'),
    File.Type = ifelse(Study.ID == 'Regier 2021', 'spm', File.Type) |> str_remove('\\?')
  )

df_study_raw <- read_xlsx(file.path(chr_file_path, 'Sean Updated Extraction Excel Copy.xlsx')) |>
  select(`Study ID`, `Total N`) |>
  transmute(
    Study.ID = `Study ID`,
    N = `Total N`
  )

df_coord_raw <- read_xlsx(file.path(chr_file_path, 'Brain_Coordinates_07.17.24.JG.xlsx')) |>
  select() |>
  mutate(
    Study.ID = Study.ID |> str_remove('et al., '),
    Contrast.Type = Contrast.Type |> recode('Task X Treatment X Time' = 'Task X Time X Treatment', 'Task X Time X Outcome X Treatment' = 'Task X Time X Treatment X Outcome', 'Task X Outcome X Treatment' = 'Task X Treatment X Outcome', 'Task X Group X Time' = 'Task X Time X Group'),
    Time = Time |> recode('Both (Pre and During)' = 'Both', 'Both (Pre and Post)' = 'Both'),
    t.value = case_when(
      checked.for.sign == 'should be negative' ~ t.value*-1,
      checked.for.sign != 'should be negative' ~ t.value,
      is.na(checked.for.sign) ~ t.value
    ),
    delete = case_when(
      checked.for.sign == 'delete' ~ TRUE,
      checked.for.sign != 'delete' ~ FALSE,
      is.na(checked.for.sign) ~ FALSE
    )
  ) |>
  filter(delete != TRUE) |>
  select(-c(checked.for.sign, delete))

#### Process Data ####

df_coord_prep <- df_coord_raw |>
  mutate(
    Study.Merge = str_extract(Study.ID, '^[a-zA-Z]+[\\-]{0,1}[a-zA-Z]+\\s\\d{4}')
  ) |>
  left_join(df_software_raw, by = c('Study.Merge' = 'Study.ID'), relationship = "many-to-many") |>
  left_join(df_study_raw, by = c('Study.ID' = 'Study.ID'), relationship = "many-to-many") |>
  select(-Study.Merge) |>
  mutate(
    Coord.Specify = case_when(
      Coordinate.Type == 'MNI' ~ 'mni',
      Coordinate.Type == 'Talairach' & str_detect(Txt.File, 'brett') ~ 'brett'
    ),
    FileName = paste0(Study.ID |> str_remove_all('-| '), '.', File.Type, '_', Coord.Specify, '.txt')
  ) |>
  select(-c(Coordinate.Type, File.Type, Txt.File, Coord.Specify))

#### Summarize Contrasts ####

df_coord_raw |>
  select(Study.ID, Contrast.Type) |>
  distinct() |>
  group_by(Contrast.Type) |>
  count() |>
  View()

#### Generate Files ####

##### All Contrasts #####

vchr_files <- df_coord_prep |>
  select(FileName) |>
  distinct() |>
  pull()

for (i in 1:length(vchr_files)) {
  
  df_coord_prep |>
    filter(FileName == vchr_files[i]) |>
    select(X, Y, Z, t.value) -> df_coord_file
  
  write.table(df_coord_file, file = paste0('data/all/', vchr_files[i]), sep = ",",
              row.names = FALSE, col.names = FALSE)
  
}

df_study_table <- df_coord_prep |>
  transmute(
    study = Study.ID |> str_remove_all('-| '),
    n1 = N,
    t_thr = 3.0
  ) |>
  distinct()

write.table(df_study_table, file = 'data/all/sdm_table.txt', sep = "\t",
            row.names = FALSE, col.names = TRUE, quote = FALSE)

