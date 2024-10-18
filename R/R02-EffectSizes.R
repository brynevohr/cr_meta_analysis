# R00-EffectSizes.R
# Compute effect sizes for individual studies.
#
# Maintained by Bryn Evohr <bevohr@mgh.harvard.edu>.
# Last Modified: 2024-10-16

#### Load Libraries and Data ####

library(tidyverse)
library(readxl)
library(camrprojects)

# update file path with the location of Dropbox on your computer
chr_file_path <- config::get('input-root')$dropbox

df_data_raw <- read_xlsx(path = file.path(chr_file_path, 'Data Extraction/Effect Size Coding.xlsx'), sheet = 'Sheet2') |>
  filter(!is.na(Outcome)) |>
  select(-c(contains('Question'), contains('Comment')))

#### Process Raw Data ####

df_raw_means <- df_data_raw |>
  filter(!is.na(M1)) |>
  select(-starts_with('Count'))

df_raw_counts <- df_data_raw |>
  filter(!is.na(`Count1 (using)`)) |>
  select(-c(starts_with('M'), starts_with('SD'), starts_with('SE'))) |>
  select(1:8)

#### Compute Effect Sizes ####

# The Handbook of Research Synthesis and Meta-Analysis, relevant sections:
  # 12.3 The Standardized Mean Difference d and g (pg. 225, PDF pg. 231)
    # 12.3.1 Computing d and g, Independent Groups (pg. 226)
    # 12.3.2 Computing d and g, Pre-Post Scores or Matched Groups (pg. 227)
  # 12.5 Converting Effect Sizes from One Metric to Another (pg. 231, PDF pg. 237)
    # 12.5.1 Converting from the Log Odds Ratio to d (pg. 232)

# calculate Cohen's d for independent groups (example - run different formula for pre-post scores)
df_means_calc <- df_raw_means |>
  filter(!is.na(M1)) |>
  select(-starts_with('Count')) |>
  filter(`Between or within group?` == 'within group') |>
  mutate(
    # calculate SD from SE (SE * sqrt(n) = SD)
    SD1_from_SE1 = SE1 * (sqrt(N1)),
    SD2_from_SE2 = SE2 * (sqrt(N2)),
    SD1 = coalesce(SD1, SD1_from_SE1),
    # combine presented and calculated SDs
    SD2 = coalesce(SD2, SD2_from_SE2),
    
    # # we need to calculate correlation between paired groups to find value 
    # # calculate within-groups standard deviation
    # SD_Within = (SD2 - SD1)/sqrt(2 * (1 - corr)),
    # # calculate Cohen's d
    # Cohens_d = (M1 - M2)/SD_Within,
    # # calculate variance of Cohen's d
    # Cohens_d_variance = (
    #   ((N1 + N2)/(N1 * N2)) + 
    #     ((Cohens_d^2)/(2 * (N1 + N2)))
    # ),
    # Cohens_d_SE = sqrt(Cohens_d_variance)
  )

df_means_calc <- df_raw_means |>
  filter(!is.na(M1)) |>
  select(-starts_with('Count')) |>
  filter(`Between or within group?` == 'between group') |>
  mutate(
    # calculate SD from SE (SE * sqrt(n) = SD)
    SD1_from_SE1 = SE1 * (sqrt(N1)),
    SD2_from_SE2 = SE2 * (sqrt(N2)),
    SD1 = coalesce(SD1, SD1_from_SE1),
    # combine presented and calculated SDs
    SD2 = coalesce(SD2, SD2_from_SE2),
    # calculate within-groups standard deviation
    SD_Within = sqrt(
      (((N1 - 1) * (SD1^2)) + ((N2 - 1) * (SD2^2)))/
        (N1 + N2 - 2)
    ),
    # calculate Cohen's d
    Cohens_d = (M1 - M2)/SD_Within,
    # calculate variance of Cohen's d
    Cohens_d_variance = (
      ((N1 + N2)/(N1 * N2)) + 
        ((Cohens_d^2)/(2 * (N1 + N2)))
    ),
    Cohens_d_SE = sqrt(Cohens_d_variance)
  )

# calculate odds ratio then convert to Cohen's d

df_raw_counts |>
  rename(
    CountUsing.T1 = `Count1 (using)`,
    CountUsing.T2 = `Count2 (using)`,
  ) |>
  filter(CountUsing.T1 == 0) |>
  mutate(
    CountUsing.T2,
    CountNotUsing.T2 = N2 - CountUsing.T2
  ) |> 
  group_by(Study) |> 
  filter(any(row_number() == 2)) |>
  ungroup() |>
  mutate(
    Condition = case_when(
      str_detect(`Study Group`, 'Control|Placebo|sham|only|relapse prevention|Acamprosate') ~ 'Placebo',
      `Study Group` == 'Intensive Withdraw Treatment (Not Abstinent)' ~'Placebo',
      TRUE ~ 'Treatment'
    ),
    .after = Study
  ) |>
  select(Study, Condition, starts_with('Count')) |> 
  pivot_wider(
    names_from = Condition,
    values_from = c(CountUsing.T1, CountUsing.T2, CountNotUsing.T2)
  ) |> 
  View()

df_counts_calc <- df_raw_counts |>
  mutate(
    OddsUsing.T1 = `Count1 (using)`,
    OddsNotUsing.T1 = N1 - `Count1 (using)`,
    OddsUsing.T2 = `Count2 (using)`,
    OddsNotUsing.T2 = N2 - `Count2 (using)`,
    Odds_Using_T1 = OddsUsing.T1/OddsNotUsing.T1,
    Odds_Using_T2 = OddsUsing.T2/OddsNotUsing.T2,
    #Odds_Ratio = 
  )
#wald OR from class 5?? find
# TODO: finalize effect size calculations, turn into function
