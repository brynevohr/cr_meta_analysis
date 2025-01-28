# R03-CovidenceData.R
# Script to process and clean study data from Covidence.
#
# Maintained by Bryn Evohr <bevohr@mgh.harvard.edu>.
# Last Modified: 2025-01-14

proc_cov_data <- function (df_covidence_raw) {
  
  df_covidence_info <- df_covidence_raw |>
    transmute(
      Study.ID = `Study ID`,
      Gender = Gender |> factor(),
      Study.Design = `Study design` |> recode('Other: Study 1: Cohort \r\nStudy 2: Non-Randomized Experimental Study' = 'Cohort study, Non-randomised experimental study'),
      Study.Design = ifelse(str_detect(Study.ID, 'Machielsen'), 'Randomised controlled trial', Study.Design),
      Cue.Type = `Cue Type` |> recode('Audio-Visual (video w/audio. both cues)' = 'Audio-Visual', 'Images' = 'Visual (Images)', 'Imagery (descriptions)' = 'Imagery', 'Imagining cues to trigger craving and handling and smelling favorite alcoholic beverage' = 'Imagery, Olfaction', 'Other' = 'Visual (Videos)'),
      Drug.Type = `Drug Type` |> recode('Alcohol ; Cocaine ; Amphetamines' = 'Stimulants', 'Alcohol ; Cocaine ; Opioids ; Amphetamines  ; Cannabis ; Other' = 'Alcohol, Opioids, Stimulants, Cannabis, Hallucinogens', 'Amphetamines' = 'Stimulants', 'Cocaine' = 'Stimulants'),
      Treatment.Type = `Treatment Type` |> str_replace_all(' ; ', ', '),
      Active.Treatment = case_when(
        Study.ID %in% c('Bach 2020', 'Karch 2019', 'Kiefer 2015', 'Klausen 2022', 'Kosten 2006', 'Lukas 2013', 'Priscindario 2013b', 'Schulte 2019') ~ str_remove(Treatment.Type, 'Behavioral, '),
        TRUE ~ Treatment.Type
      ),
      Outcome.Measures = `Outcome Measures` |> str_replace_all(' ; |; ', ', ') |> str_remove_all('\\?'),
      Scanning.Timeline = `Scanning Timeline` |> str_replace_all(' ; ', ', '),
      Time.Between.Scans = `If two scans, time between scans` |> recode('3-4 weeks (2-4 weeks in covidence)' = '3-4 weeks', '2-4 weeks (The treatment group completed all 3 scans in 11.19 +/- 4.04 days)\r\nThe control group completed all 3 scans in 10.88 +/- 4.16 days \"' = '2-4 weeks'),
      Weeks.Detailed = `If two scans, time in between S1 and S2 (updated/more specific)`
    )
  
}
