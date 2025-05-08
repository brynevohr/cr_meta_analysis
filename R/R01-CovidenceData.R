# R01-CovidenceData.R
# Script to process and clean study data from Covidence.
#
# Maintained by Bryn Evohr <bevohr@mgh.harvard.edu>.
# Last Modified: 2025-04-23

proc_cov_data <- function (df_covidence_raw) {
  
  df_covidence_info <- df_covidence_raw |>
    separate(`Age (Group 1)`, into = c('Age.N1', 'Age.Mean1', 'Age.SD1'), sep = ' ') |>
    separate(`Age (Group 2)`, into = c('Age.N2', 'Age.Mean2', 'Age.SD2'), sep = ' ') |>
    separate(`Age (Group 3)`, into = c('Age.N3', 'Age.Mean3', 'Age.SD3'), sep = ' ') |>
    separate(`Age (Group 4)`, into = c('Age.N4', 'Age.Mean4', 'Age.SD4'), sep = ' ') |>
    suppressWarnings() |>
    transmute(
      Study.ID = `Study ID`,
      Gender = Gender |> factor(),
      N = `Total N` |> as.numeric(),
      N.Female = `N Female` |> str_extract('^\\d{1,2}') |> as.numeric(),
      Age.Full = `Age (Mean + SD)`,
      Age.N1 = Age.N1 |> str_remove(',') |> as.numeric(),
      Age.Mean1 = Age.Mean1 |> as.numeric(),
      Age.SD1 = Age.SD1 |> str_remove_all('\\(|\\)') |> as.numeric(),
      Age.N2 = Age.N2 |> str_remove(',') |> as.numeric(),
      Age.Mean2 = Age.Mean2 |> as.numeric(),
      Age.SD2 = Age.SD2 |> str_remove_all('\\(|\\)') |> as.numeric(),
      Age.N3 = Age.N3 |> str_remove(',') |> as.numeric(),
      Age.Mean3 = Age.Mean3 |> as.numeric(),
      Age.SD3 = Age.SD3 |> str_remove_all('\\(|\\)') |> as.numeric(),
      Age.N4 = Age.N4 |> str_remove(',') |> as.numeric(),
      Age.Mean4 = Age.Mean4 |> as.numeric(),
      Age.SD4 = Age.SD4 |> str_remove_all('\\(|\\)') |> as.numeric(),
      Pooled.Age.Mean = case_when(
        !is.na(Age.Mean4) ~ round((Age.N1 * Age.Mean1 + Age.N2 * Age.Mean2 + Age.N3 * Age.Mean3 + Age.N4 * Age.Mean4)/(Age.N1 + Age.N2 + Age.N3 + Age.N4), 1),
        !is.na(Age.Mean3) ~ round((Age.N1 * Age.Mean1 + Age.N2 * Age.Mean2 + Age.N3 * Age.Mean3)/(Age.N1 + Age.N2 + Age.N3), 1),
        !is.na(Age.Mean2) ~ round((Age.N1 * Age.Mean1 + Age.N2 * Age.Mean2)/(Age.N1 + Age.N2), 1)
      ),
      Pooled.Age.SD = case_when(
        !is.na(Age.SD4) ~ round(sqrt(((Age.N1-1) * Age.SD1^2 + (Age.N2-1) * Age.SD2^2 + (Age.N3-1) * Age.SD3^2 + (Age.N4-1) * Age.SD4^2)/(Age.N1 + Age.N2 + Age.N3 + Age.N4 - 4)), 1),
        !is.na(Age.SD3) ~ round(sqrt(((Age.N1-1) * Age.SD1^2 + (Age.N2-1) * Age.SD2^2 + (Age.N3-1) * Age.SD3^2)/(Age.N1 + Age.N2 + Age.N3 - 3)), 1),
        !is.na(Age.SD2) ~ round(sqrt(((Age.N1-1) * Age.SD1^2 + (Age.N2-1) * Age.SD2^2)/(Age.N1 + Age.N2 - 2)), 1)
      ),
      Pooled.Age = case_when(
        str_detect(Age.Full, '^\\d') & !str_detect(Age.Full, '[A-Z]|[a-z]') ~ Age.Full,
        !is.na(Pooled.Age.Mean) & !is.na(Pooled.Age.SD) ~ paste0(Pooled.Age.Mean, ' (', Pooled.Age.SD, ')'),
        !is.na(Pooled.Age.Mean) ~ paste0(Pooled.Age.Mean)
      ),
      Percent.Female = round(N.Female/N*100, 1),
      Study.Design = `Study design` |> recode('Non-randomised experimental study' = 'Non-randomized clinical trial', 'Randomised controlled trial' = 'Randomized controlled trial'),
      Cue.Type = `Cue Type` |> recode('Audio-Visual (video w/audio. both cues)' = 'Audio-Visual', 'Images' = 'Visual (Images)', 'Imagery (descriptions)' = 'Imagery', 'Imagining cues to trigger craving and handling and smelling favorite alcoholic beverage' = 'Imagery, Olfaction', 'Other' = 'Visual (Videos)'),
      Drug.Type = `Drug Type` |> recode('Alcohol ; Cocaine ; Amphetamines' = 'Stimulants', 'Alcohol ; Cocaine ; Opioids ; Amphetamines  ; Cannabis ; Other' = 'Alcohol, Opioids, Stimulants, Cannabis, Hallucinogens', 'Amphetamines' = 'Stimulants', 'Cocaine' = 'Stimulants'),
      Treatment.Type = `Treatment Type` |> str_replace_all(' ; ', ', ') |> str_replace('Pharamcological', 'Pharmacological'),
      Active.Treatment = case_when(
        Study.ID %in% c('Bach 2020', 'Karch 2019', 'Kiefer 2015', 'Klausen 2022', 'Kosten 2006', 'Lukas 2013', 'Priscindario 2013b', 'Schulte 2019') ~ str_remove(Treatment.Type, 'Behavioral, '),
        TRUE ~ Treatment.Type
      ),
      Specific.Treatment = Intervention,
      Population,
      Abstinent.At.Baseline = `Abstinent at baseline?`,
      Outcome.Measures = `Outcome Measures` |> str_replace_all(' ; |; ', ', ') |> str_remove_all('\\?'),
      Scanning.Timeline = `Scanning Timeline` |> str_replace_all(' ; ', ', '),
      Time.Between.Scans = case_when(
        is.na(`Time Between Analyzed Scans (for 3+ scans only)`) ~ `If two scans, time between scans` |> recode('3-4 weeks (2-4 weeks in covidence)' = '3-4 weeks', '2-4 weeks (The treatment group completed all 3 scans in 11.19 +/- 4.04 days)\r\nThe control group completed all 3 scans in 10.88 +/- 4.16 days \"' = '1-2 weeks', '≤ 1 week' = '< 1 week', '2 weeks' = '1-2 weeks', '10 weeks' = '1-3 months', '2-4 weeks' = '3-4 weeks'),
        str_detect(`Time Between Analyzed Scans (for 3+ scans only)`, 'day') ~ '< 1 week',
        str_detect(`Time Between Analyzed Scans (for 3+ scans only)`, '1-2 weeks') ~ '1-2 weeks',
        str_detect(`Time Between Analyzed Scans (for 3+ scans only)`, '5 weeks') ~ '1-3 months',
      ) |> factor(levels = c('< 1 week', '1-2 weeks', '3-4 weeks', '1-3 months', '> 3 months')),
      Weeks.Detailed = `If two scans, time in between S1 and S2 (updated/more specific)`
    ) |>
    select(-matches('Age\\.'))
  
}
