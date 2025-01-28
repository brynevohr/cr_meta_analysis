# R06-TablesFigures.R
# Script to generate tables and figures for manuscript.
#
# Maintained by Bryn Evohr <bevohr@mgh.harvard.edu>.
# Last Modified: 2020-01-14

#### Load ####

targets::tar_load_globals()
library(PRISMA2020)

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

#### Summary Table ####

df_table1_prep <- df_coord_info |>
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
  filter(str_detect(Analysis, 'Task'))

vchr_studies <- df_coord_info |> select(Study.ID) |> distinct() |> pull()

df_summary_table <- df_covidence_info |>
  filter(Study.ID %in% vchr_studies) |>
  transmute(
    Study = Study.ID,
    Study.Design,
    Cue.Type,
    Drug.Type,
    Treatment.Type,
    Specific.Treatment = NA,
    Population = NA,
    Percent.Female = NA,
    Age = NA,
    Time.Between.Scans = NA
  ) |>
  arrange(Study)

