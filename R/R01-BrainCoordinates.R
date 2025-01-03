# R01-BrainCoordinates.R
# Script to process brain coordinate files for analysis.
#
# Maintained by Bryn Evohr <bevohr@mgh.harvard.edu>.
# Last Modified: 2024-12-16

func_brain_coord <- function (chr_file_path) {
  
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
  
  df_coord_raw <- read_xlsx(file.path(chr_file_path, 'Data Extraction/Brain_Coordinates.xlsx')) |>
    select(-starts_with('...')) |>
    rename(
      N1 = `N.OneSample.Sample1 (All or Treatment)`,
      N2 = `N.Sample2 (Placebo or Controls)`
    ) |>
    transmute(
      Study.ID = Study.ID |> str_remove('et al., '),
      Coordinate.Type,
      Contrast.Type = Contrast.Type |> recode('Task X Treatment X Time' = 'Task X Time X Treatment', 'Task X Time X Outcome X Treatment' = 'Task X Time X Treatment X Outcome', 'Task X Outcome X Treatment' = 'Task X Treatment X Outcome', 'Task X Group X Time' = 'Task X Time X Group', 'Task x Group' = 'Task X Group'),
      Cue.Contrast,
      Time.Contrast,
      Treatment.Contrast,
      Group.Contrast,
      Outcome.Contrast = case_when(
        str_detect(Outcome.Contrast, 'Abstinent>Relapse|good') ~ 'Good',
        str_detect(Outcome.Contrast, 'Relapse>Abstinent|bad|worse') ~ 'Bad'
      ),
      Time = Time |> recode('Both (Pre and During)' = 'Both', 'Both (Pre and Post)' = 'Both'),
      Sample = case_when(
        str_detect(Contrast.Type, 'Group') | (str_detect(Sample, 'Treatment|Treament') & str_detect(Sample, 'Control')) ~ 'Treatment + Control',
        str_detect(Sample, 'Treatment|Treament') & str_detect(Sample, 'Placebo|Sham') ~ 'Treatment + Placebo',
        str_detect(Sample, 'Treatment') & !str_detect(Sample, 'Placebo|Control') ~ 'Treatment',
        str_detect(Sample, 'Placebo') & !str_detect(Sample, 'Treatment') ~ 'Placebo',
        str_detect(Sample, 'Abstinen|Relapse') ~ 'Treatment'
      ),
      N.Total.Sample1 = case_when(
        !str_detect(Contrast.Type, 'Treatment|Group') & !is.na(N2) ~ rowSums(across(matches('N1|N2'))),
        is.na(N1) & !is.na(N2) ~ N2,
        TRUE ~ N1
      ),
      VST.N1 = ifelse(is.na(N1) & !is.na(N2), N2, NA),
      N.Total.Sample1 = coalesce(N.Total.Sample1, VST.N1),
      N.Sample2 = case_when(
        str_detect(Contrast.Type, 'Treatment|Group') & !is.na(N2) ~ N2
      ),
      X,
      Y,
      Z,
      T.Value = t.value,
      P.Threshold = ifelse(corrected == 'y' & threshold == 0.05, 0.001, threshold),
      Outcome.Type = case_when(
        str_detect(outcome.type, 'abstinen|drinking|urine|lapse') ~ 'Direct',
        str_detect(outcome.type, 'craving|retention') ~ 'Proxy'
      )
    ) |>
    select(-c(VST.N1))
  
  df_coord_prep <- df_coord_raw |>
    mutate(
      Study.Merge = str_extract(Study.ID, '^[a-zA-Z]+[\\-]{0,1}[a-zA-Z]+\\s\\d{4}+[a-b]{0,1}'),
    ) |>
    left_join(df_software_raw, by = c('Study.Merge' = 'Study.ID')) |>
    select(-Study.Merge) |>
    mutate(
      Coord.Specify = case_when(
        Coordinate.Type == 'MNI' ~ 'mni',
        Coordinate.Type == 'Talairach' & str_detect(Txt.File, 'brett') ~ 'brett'
      ),
      FileName = paste0(Study.ID |> str_remove_all('-| '), '.', File.Type, '_', Coord.Specify, '.txt')
    ) |>
    select(-c(Coordinate.Type, File.Type, Txt.File, Coord.Specify)) |>
    mutate(across(c(X,Y,Z), parse_number)) |>
    mutate(
      T.Value = abs(T.Value),
      T.Value = case_when(
        Contrast.Type == 'Task alone' & Cue.Contrast == 'Neutral>Drug' ~ -1 * T.Value,
        Contrast.Type == 'Task alone' & Cue.Contrast == 'Drug>Neutral' ~ T.Value,
        Contrast.Type == 'Task X Time' & Time.Contrast == 'Pre>Post' ~ -1 * T.Value,
        Contrast.Type == 'Task X Time' & Time.Contrast == 'Post>Pre' ~ T.Value,
        Contrast.Type == 'Task X Outcome' & Outcome.Contrast == 'Bad' ~ -1 * T.Value,
        Contrast.Type == 'Task X Outcome' & Outcome.Contrast == 'Good' ~ T.Value,
        Contrast.Type == 'Task X Treatment' & Treatment.Contrast == 'Placebo>Treatment' & Cue.Contrast == 'Drug>Neutral' ~ -1 * T.Value,
        Contrast.Type == 'Task X Treatment' & Treatment.Contrast == 'Treatment>Placebo' & Cue.Contrast == 'Drug>Neutral' ~ T.Value,
        Contrast.Type == 'Task X Treatment' & Treatment.Contrast == 'Placebo>Treatment' & Cue.Contrast == 'Neutral>Drug' ~ T.Value,
        Contrast.Type == 'Task X Treatment' & Treatment.Contrast == 'Treatment>Placebo' & Cue.Contrast == 'Neutral>Drug' ~ -1 * T.Value,
        Contrast.Type == 'Task X Group' & Group.Contrast == 'Control>Patient' & Cue.Contrast == 'Drug>Neutral' ~ -1 * T.Value,
        Contrast.Type == 'Task X Group' & Treatment.Contrast == 'Patient>Control' & Cue.Contrast == 'Drug>Neutral' ~ T.Value,
        Contrast.Type == 'Task X Group' & Treatment.Contrast == 'Control>Patient' & Cue.Contrast == 'Neutral>Drug' ~ T.Value,
        Contrast.Type == 'Task X Group' & Treatment.Contrast == 'Patient>Control' & Cue.Contrast == 'Neutral>Drug' ~ -1 * T.Value,
        TRUE ~ T.Value
      ),
    )
  
}

