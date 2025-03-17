# R06-TablesFigures.R
# Script to generate tables and figures for manuscript.
#
# Maintained by Bryn Evohr <bevohr@mgh.harvard.edu>.
# Last Modified: 2025-03-17

#### Load ####

targets::tar_load_globals()
tar_load_everything()
library(PRISMA2020)
library(flextable)

#### PRISMA Diagram ####

# https://cran.r-project.org/web/packages/PRISMA2020/PRISMA2020.pdf 
# interactive Shiny app: https://estech.shinyapps.io/prisma_flowdiagram/ 

read.csv(file.path(chr_file_path, 'Data Extraction/PRISMA/PRISMA.csv')) |>
  PRISMA_data() |>
  PRISMA_flowdiagram(
  interactive = FALSE,
  previous = FALSE,
  other = FALSE,
  detail_databases = TRUE,
  detail_registers = FALSE,
  fontsize = 12,
  font = "Helvetica",
  title_colour = "Goldenrod1",
  greybox_colour = "Gainsboro",
  main_colour = "Black",
  arrow_colour = "Black",
  arrow_head = "normal",
  arrow_tail = "none",
  side_boxes = TRUE
) |>
  PRISMA_save(
    filename = file.path(chr_file_path, 'Data Extraction/PRISMA/PRISMA_diagram.svg'),
    filetype = 'svg',
    overwrite = TRUE
  )

#### Table 1 ####

df_table1_analyses <- df_coord_info |>
  left_join(df_covidence_info, by = 'Study.ID') |>
  mutate(
    Contrast.Type = case_when(
      Contrast.Type == 'Task X Outcome' & Time == 'Post Treatment' ~ 'All Only',
      Contrast.Type == 'Task X Treatment' & Time == 'Pre Treatment' ~ 'All Only',
      TRUE ~ Contrast.Type
    ),
    N = case_when(
      # crossover design - don't double-count placebo and treatment
      Contrast.Type == 'Task X Treatment' & Study.ID == 'Li 2020'~ N.Total.Sample1, 
      TRUE ~ rowSums(across(c(N.Total.Sample1, N.Sample2)), na.rm = TRUE)
    )
  ) |>
  select(Study.ID, Contrast.Type, N) |>
  distinct() |> 
  arrange(Study.ID, desc(N)) |> 
  group_by(Contrast.Type, Study.ID) |>
  filter(row_number() == 1) |> 
  ungroup() |>
  summarise(
    Studies = length(Study.ID),
    N = sum(N),
    .by = Contrast.Type
  ) |>
  rename(Analysis = Contrast.Type) |>
  filter(str_detect(Analysis, 'Task X Outcome$|Task X Time$|Task X Treatment$|Task X Time X Treatment$')) |>
  mutate(
    Analysis = Analysis |> str_remove('Task X ') |> str_replace(' X ', ' x ')
  )

df_table1_all <- df_coord_info |>
  left_join(df_covidence_info, by = 'Study.ID') |>
  mutate(
    N = case_when(
      # crossover design - don't double-count placebo and treatment
      Contrast.Type == 'Task X Treatment' & Study.ID == 'Li 2020'~ N.Total.Sample1, 
      TRUE ~ rowSums(across(c(N.Total.Sample1, N.Sample2)), na.rm = TRUE)
    )
  ) |>
  select(Study.ID, Drug.Type, N) |>
  distinct()  |> 
  arrange(Study.ID, desc(N)) |> 
  group_by(Study.ID) |>
  filter(row_number() == 1) |> 
  ungroup() |> 
  mutate(
    Alcohol = Drug.Type == 'Alcohol',
    Alc.N = ifelse(Alcohol == TRUE, N, NA),
    Nicotine = Drug.Type == 'Nicotine',
    Nic.N = ifelse(Nicotine == TRUE, N, NA)
  ) |>
  select(-Drug.Type) |>
  summarise(
    Studies.All = length(Study.ID),
    Studies.Alcohol = sum(Alcohol, na.rm = TRUE),
    Studies.Nicotine = sum(Nicotine, na.rm = TRUE),
    N.All = sum(N),
    N.Alcohol = sum(Alc.N, na.rm = TRUE),
    N.Nicotine = sum(Nic.N, na.rm = TRUE)
  ) |> 
  pivot_longer(
    cols = contains('Studies'),
    names_to = 'Analysis',
    values_to = 'Studies'
  ) |> 
  transmute(
    Analysis = Analysis |> str_remove('Studies\\.'),
    Studies,
    N = Analysis |> case_match(
      'All' ~ N.All,
      'Alcohol' ~ N.Alcohol,
      'Nicotine' ~ N.Nicotine
    ),
    Analysis = ifelse(Analysis == 'All', Analysis, paste0('All (', Analysis, ')'))
  )

df_table1_prep <- rbind(df_table1_analyses, df_table1_all) |>
  mutate(
    Analysis = Analysis |> factor(levels = c(
      'All',
      'Outcome',
      'Time',
      'Treatment',
      'Time x Treatment',
      'All (Alcohol)',
      'All (Nicotine)'
    ))
  ) |>
  arrange(Analysis)

#### Summary Table ####

df_analyses <- df_coord_info |>
  select(Study.ID, Contrast.Type) |>
  distinct() |>
  filter(str_detect(Contrast.Type, 'Task X Outcome$|Task X Time$|Task X Treatment$|Task X Time X Treatment$')) |>
  mutate(
    Contrast.Type = Contrast.Type |> str_remove('Task X ') |> str_replace(' X ', '')
  ) |>
  pivot_wider(
    names_from = Contrast.Type,
    values_from = Contrast.Type
  ) |> 
  relocate(Treatment, .before = TimeTreatment) |>
  unite(col = 'Analyses', 2:5, sep = ', ', na.rm = TRUE) |>
  right_join(df_covidence_info |> select(Study.ID, Drug.Type), by = join_by(Study.ID)) |>
  mutate(
    Analyses = case_when(
      Drug.Type == 'Alcohol' ~ paste0('All, ', Analyses, ', All (Alcohol)'),
      Drug.Type == 'Nicotine' ~ paste0('All, ', Analyses, ', All (Nicotine)'),
      TRUE ~ paste0('All, ', Analyses),
    ) |> str_replace('TimeTreatment', 'Time x Treatment') |> str_remove(', NA')
  ) |> 
  select(-Drug.Type) |>
  arrange(Study.ID)

df_summary_table <- df_analyses |>
  full_join(df_covidence_info, by = join_by(Study.ID)) |>
  transmute(
    Study = Study.ID,
    Analyses,
    Study.Design = Study.Design |> str_replace('andomised', 'andomized'),
    Cue.Type,
    Drug.Type = Drug.Type |> recode('Alcohol, Opioids, Stimulants, Cannabis, Hallucinogens' = 'Polysubstance'),
    Treatment.Type = Treatment.Type |> recode('Pharamcological' = 'Pharmacological'),
    Specific.Treatment = NA,
    Population = NA,
    Percent.Female = NA,
    Age = NA,
    Time.Between.Scans = NA
  ) |>
  arrange(Study)

df_summary_table |>
  select(1:5) |>
  ffcar::ffcar_flextable(c('Study', 'Study Design', 'Cue Type', 'Drug Type', 'Treatment Type'), int_font_size = 10) |>
  vline(j = c(1), part = 'body') -> obj_flex_summary

obj_doc <- officer::read_docx() |>
  extofficer::word_add_table(
    obj_flex_summary,
    string = 'eTable: Characteristics of Included Studies'
  )

chr_full_file_name <- 
  chr_file_path %p% "/Results/Figures" %p% "/" %p% 
  'Table-IncludedStudies' %p% 
  format( Sys.time(), '%Y_%m_%d' ) %p% 
  '.docx'

obj_doc %>% 
  print(
    chr_full_file_name
  )

