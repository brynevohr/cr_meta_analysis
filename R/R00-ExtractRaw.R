# R00-ExtractRaw.R
# Script to extract raw files for processing.
#
# Maintained by Bryn Evohr <bevohr@mgh.harvard.edu>.
# Last Modified: 2025-01-09

ext_covidence <- function (chr_file_path) {
  
  df_covidence_raw <- read_xlsx(file.path(chr_file_path, 'Data Extraction/Covidence.xlsx'))
  
}

ext_software <- function (chr_file_path) {
  
  df_software_raw <- read.csv(file.path(chr_file_path, 'Data Extraction/software.csv')) |>
    select(Study.ID, File.Type, Txt.File) |>
    mutate(
      Study.ID = Study.ID |> recode('Vollstädt-Klein 2011' = 'Vollstadt-Klein 2011'),
      File.Type = ifelse(Study.ID == 'Regier 2021', 'spm', File.Type) |> str_remove('\\?')
    ) |>
    group_by(Study.ID) |>
    mutate(
      instance = row_number(),
      Study.ID = case_when(
        Study.ID == 'Prisciandaro 2013' & instance == 1 ~ 'Prisciandaro 2013a',
        Study.ID == 'Prisciandaro 2013' & instance == 2 ~ 'Prisciandaro 2013b',
        Study.ID == 'Wiers 2015' & instance == 1 ~ 'Wiers 2015a',
        Study.ID == 'Wiers 2015' & instance == 2 ~ 'Wiers 2015b',      
        TRUE ~ Study.ID
      )
    ) |>
    select(-instance)
  
}

ext_brain_coord <- function (chr_file_path) {
  
  df_coord_raw <- read_xlsx(file.path(chr_file_path, 'Data Extraction/Brain_Coordinates.xlsx')) |>
    select(-starts_with('...')) |>
    rename(
      N1 = `N.OneSample.Sample1 (All or Treatment)`,
      N2 = `N.Sample2 (Placebo or Controls)`
    )
  
}

ext_effect_size <- function (chr_file_path) {
  
  df_effects_raw <- read_xlsx(path = file.path(chr_file_path, 'Data Extraction/Effect Size Coding.xlsx'), sheet = 'All') |>
    filter(!is.na(Outcome)) |>
    select(-c(contains('Question'), contains('Comment')))
  
}
