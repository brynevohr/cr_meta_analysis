# R03-CovidenceData.R
# Script to process and clean study data from Covidence.
#
# Maintained by Bryn Evohr <bevohr@mgh.harvard.edu>.
# Last Modified: 2024-10-18

func_cov_data <- function (chr_file_path) {
  
  df_covidence_raw <- read_xlsx(file.path(chr_file_path, 'Data Extraction/Covidence.xlsx'))
  
  df_covidence_info <- df_covidence_raw |>
    transmute(
      Study.ID = `Study ID`,
      Gender = Gender |> factor(),
      Study.Design = `Study design` |> recode('Other: Study 1: Cohort \r\nStudy 2: Non-Randomized Experimental Study' = 'Cohort study, Non-randomised experimental study'),
      Study.Design = ifelse(str_detect(Study.ID, 'Machielsen'), 'Randomised controlled trial', Study.Design),
      Cue.Type = `Cue Type` |> recode('Audio-Visual (video w/audio. both cues)' = 'Audio-Visual', 'Images' = 'Visual (Images)', 'Imagery (descriptions)' = 'Imagery', 'Imagining cues to trigger craving and handling and smelling favorite alcoholic beverage' = 'Imagery, Olfaction', 'Other' = 'Visual (Videos)'),
      Drug.Type = `Drug Type` |> recode('Alcohol ; Cocaine ; Amphetamines' = 'Stimulants', 'Alcohol ; Cocaine ; Opioids ; Amphetamines  ; Cannabis ; Other' = 'Alcohol, Opioids, Stimulants, Cannabis, Hallucinogens', 'Amphetamines' = 'Stimulants', 'Cocaine' = 'Stimulants'),
      Treatment.Type = `Treatment Type` |> str_replace_all(' ; ', ', '),
      Outcome.Measures = `Outcome Measures` |> str_replace_all(' ; |; ', ', ') |> str_remove_all('\\?'),
      Scanning.Timeline = `Scanning Timeline` |> str_replace_all(' ; ', ', '),
      Time.Between.Scans = `If two scans, time between scans` |> recode('3-4 weeks (2-4 weeks in covidence)' = '3-4 weeks', '2-4 weeks (The treatment group completed all 3 scans in 11.19 +/- 4.04 days)\r\nThe control group completed all 3 scans in 10.88 +/- 4.16 days \"' = '2-4 weeks')
    )
  
}
