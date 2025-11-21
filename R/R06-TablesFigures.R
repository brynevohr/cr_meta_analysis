# R06-TablesFigures.R
# Script to generate tables and figures for manuscript.
#
# Maintained by Bryn Evohr <bevohr@mgh.harvard.edu>.
# Last Modified: 2025-11-20

#### Load ####

targets::tar_load_globals()
tar_load_everything()

# library(PRISMA2020)
library(DiagrammeR)
library(glue)
library(DiagrammeRsvg)
library(rsvg)
library(flextable)
library(officer)

#### PRISMA Diagram ####

# https://cran.r-project.org/web/packages/PRISMA2020/PRISMA2020.pdf 
# interactive Shiny app: https://estech.shinyapps.io/prisma_flowdiagram/ 

# p_prisma <- read.csv(file.path(chr_file_path, 'Data Extraction/PRISMA/PRISMA.csv')) |>
#   PRISMA_data() |>
#   PRISMA_flowdiagram(
#   interactive = FALSE,
#   previous = FALSE,
#   other = FALSE,
#   detail_databases = TRUE,
#   detail_registers = FALSE,
#   fontsize = 12,
#   font = "Helvetica",
#   title_colour = "Goldenrod1",
#   greybox_colour = "Gainsboro",
#   main_colour = "Black",
#   arrow_colour = "Black",
#   arrow_head = "normal",
#   arrow_tail = "none",
#   side_boxes = TRUE
# ) 
# 
# p_prisma |>
#   PRISMA_save(
#     filename = file.path(chr_file_path, 'Results/Figures/PRISMA_diagram.svg'),
#     filetype = 'svg',
#     overwrite = TRUE
#   )

diag_prisma <- grViz(
  glue("digraph my_flowchart {{ 
      graph[splines = ortho]
      node [fontname = Helvetica, shape = box, width = 4, height = 1, minlen = 2]
      
        node1[label = <2705 Records identified through database searching<br ALIGN = 'LEFT'/>&emsp; - 583 PubMed<br ALIGN = 'LEFT'/>&emsp; - 1108 Embase<br ALIGN = 'LEFT'/>&emsp; - 360 PsycInfo<br ALIGN = 'LEFT'/>&emsp; - 300 Web of Science<br ALIGN = 'LEFT'/>&emsp; - 354 Cochrane Library<br ALIGN = 'LEFT'/>>]
                
        blank1[label = '', width = 0.01, height = 0.01]
        excluded1[label = <1197 Duplicate records<br ALIGN = 'LEFT'/>>]
        
        node1 -> blank1[dir = none];
        blank1 -> excluded1[minlen = 2];
        {{ rank = same; blank1 excluded1 }}
        
        node2[label = <1508 Records screened in title/abstract review<br ALIGN = 'LEFT'/>>]
        blank1 -> node2;
                
        blank2[label = '', width = 0.01, height = 0.01]
        excluded2[label = <1342 Records excluded<br ALIGN = 'LEFT'/>>]
        
        node2 -> blank2[dir = none];
        blank2 -> excluded2[minlen = 2];
        {{ rank = same; blank2 excluded2 }}
        
        node3[label = <166 Full-text articles assessed for eligibility<br ALIGN = 'LEFT'/>>]
        blank2 -> node3;
                
        blank3[label = '', width = 0.01, height = 0.01]
        excluded3[label = <115 Articles excluded<br ALIGN = 'LEFT'/>&emsp; - 49 Not primary research<br ALIGN = 'LEFT'/>&emsp; - 19 Brain coordinates not presented<br ALIGN = 'LEFT'/>&emsp; - 12 Scan after intervention only<br ALIGN = 'LEFT'/>&emsp; - 11 No drug cues presented<br ALIGN = 'LEFT'/>&emsp; - 10 No treatment<br ALIGN = 'LEFT'/>&emsp; - 7 Single dose/session of treatment<br ALIGN = 'LEFT'/>&emsp; - 2 Not fMRI<br ALIGN = 'LEFT'/>&emsp; - 2 Pediatric population<br ALIGN = 'LEFT'/>&emsp; - 1 Less than 5 participants<br ALIGN = 'LEFT'/>&emsp; - 1 Not SUD population<br ALIGN = 'LEFT'/>&emsp; - 1 Not peer-reviewed research<br ALIGN = 'LEFT'/>>]
        
        node3 -> blank3[dir = none];
        blank3 -> excluded3[minlen = 2];
        {{ rank = same; blank3 excluded3 }}
        
        node4[label = <51 articles included in meta-analysis<br ALIGN = 'LEFT'/>>]
        blank3 -> node4;
      
        
     }}")
)

export_svg(diag_prisma) |> charToRaw() |> rsvg_pdf(file.path(chr_file_path, 'Results/Figures/PRISMA_diagram.pdf'))

#### Study-Level Tables ####

df_coord_info |> 
  filter(Contrast.Type == 'Task X Outcome' & Time != 'Post Treatment') |> 
  select(Study.ID, Outcome, Outcome.Type) |> 
  distinct() |>
  group_by(Study.ID, Outcome.Type) |>
  summarise(
    Outcome = paste0(Outcome, collapse = ', '),
    .groups = 'drop'
  ) |> 
  mutate(
    Outcome = paste0(Outcome.Type, ': ', Outcome |> str_replace('urine|urines', 'urine drug test') |> str_replace('injections \\(retention\\)', 'naltrexone injections (treatment retention)'))
  ) |>
  select(-Outcome.Type) -> df_outcomes

df_study_characteristics <- df_coord_info |>
  select(Study.ID, Contrast.Type, Time) |>
  filter(str_detect(Contrast.Type, 'Task X Time$|Task X Time X Treatment$') | (Contrast.Type == 'Task X Outcome' & Time != 'Post Treatment')) |>
  select(-Time) |>
  distinct() |>
  mutate(
    Contrast.Type = Contrast.Type |> str_remove('Task X ') |> str_replace(' X ', '')
  ) |>
  pivot_wider(
    names_from = Contrast.Type,
    values_from = Contrast.Type
  ) |> 
  unite(col = 'Analyses', 2:4, sep = ', ', na.rm = TRUE) |>
  right_join(df_covidence_info |> select(Study.ID, Drug.Type), by = join_by(Study.ID)) |>
  mutate(
    Analyses = paste0('Omnibus, ', Analyses) |> str_replace('Outcome', 'Predictive biomarker') |> str_replace('Time, TimeTreatment', 'Response biomarker (time, time x treatment)') |> str_replace('TimeTreatment', 'Response biomarker (time x treatment)') |> str_replace('Time', 'Response biomarker (time)') |> str_remove(', NA')
  ) |> 
  select(-Drug.Type) |>
  arrange(Study.ID) |>
  full_join(df_covidence_info, by = join_by(Study.ID)) |>
  left_join(df_outcomes, by = join_by(Study.ID)) |>
  transmute(
    Study = Study.ID,
    Analyses,
    Treatment = Specific.Treatment,
    Study.Design = Study.Design,
    Cue.Type,
    # Treatment.Type,
    # Active.Treatment,
    Time.Between.Scans = Time.Between.Scans |> as.character() |> replace_na('Baseline only'),
    Predictive.Biomarker.Outcome = Outcome
  ) |>
  arrange(Study)

df_study_population <- df_coord_info |>
  mutate(
    N.Analyzed = case_when(
      # crossover design - don't double-count placebo and treatment
      Contrast.Type == 'Task X Treatment' & Study.ID == 'Li 2020'~ N.Total.Sample1, 
      TRUE ~ rowSums(across(c(N.Total.Sample1, N.Sample2)), na.rm = TRUE)
    )
  ) |>
  select(Study.ID, N.Analyzed) |>
  distinct()  |> 
  arrange(Study.ID, desc(N.Analyzed)) |> 
  group_by(Study.ID) |>
  filter(row_number() == 1) |> 
  ungroup() |>
  right_join(df_covidence_info, by = join_by(Study.ID)) |>
  transmute(
    Study = Study.ID,
    Primary.Substance = Drug.Type |> recode('Alcohol, Opioids, Stimulants, Cannabis, Hallucinogens' = 'Polysubstance'),
    # Population,
    N = N.Analyzed,
    Percent.Female = round(N.Female/N*100, 1),
    Age = ifelse(!is.na(Pooled.Age), Pooled.Age, 'Not Reported'),
    Abstinent.Before.Treatment = Abstinent.At.Baseline
  ) |>
  arrange(Study)

#### Table 1 ####

left_join(df_study_characteristics, df_study_population, by = join_by(Study)) |>
  left_join(df_covidence_info |> select(Study.ID, Treatment.Type, Active.Treatment), by = join_by(Study == Study.ID)) |>
  separate(Age, into = c('Age', 'SD'), sep = ' ') |>
  transmute(
    Study.ID = Study,
    Analyses,
    Omnibus = str_detect(Analyses, 'Omnibus'),
    Outcome = str_detect(Analyses, 'Predictive'),
    Time = str_detect(Analyses, 'time\\)|time\\,'),
    TimeTreatment = str_detect(Analyses, 'time x treatment'),
    N,
    Age = case_when(
      str_detect(Age, 'Not') ~ NA,
      TRUE ~ as.numeric(Age)
    ),
    SD = case_when(
      str_detect(SD, 'Reported') ~ NA,
      TRUE ~ SD |> str_remove_all('\\(|\\)') |> as.numeric()
    ),
    Percent.Female,
    Percent.Male = 100-Percent.Female,
    Pharmacological = str_detect(Treatment.Type, 'Pharma'), 
    Psychosocial = str_detect(Treatment.Type, 'Behav'), 
    Circuit.Based = str_detect(Treatment.Type, 'Brain'),
    Primary.Substance
  ) |>
  suppressWarnings() -> df_table1_prep

sum_table1 <- function (df_table1_prep, var) {
  
  eqVar <- rlang::enquo(var)
  dpVar <- deparse(substitute(var))
  
  df_table1_prep |>
    filter(!!eqVar == TRUE) |>
    mutate(
      Age_Mean.Weighted = Age * N,
      Age_SD.Weighted = (N-1) * SD^2
    ) |>
    summarise(
      N.Studies = n(),
      N.Subjects = sum(N),
      Age_Mean = (sum(Age_Mean.Weighted, na.rm = TRUE)/sum(N)) |> round(1),
      Age_SD = (sqrt(sum(Age_SD.Weighted, na.rm = TRUE)/(sum(N, na.rm = TRUE) - 51))) |> round(1),
      Percent.Female_Mean = mean(Percent.Female) |> round(1),
      Percent.Female_SD = sd(Percent.Female) |> round(1),
      Percent.Male_Mean = mean(Percent.Male) |> round(1),
      Percent.Male_SD = sd(Percent.Male) |> round(1),
      Pharmacological_N = sum(Pharmacological),
      Pharmacological_Percent = round(Pharmacological_N/N.Studies*100),
      Psychosocial_N = sum(Psychosocial),
      Psychosocial_Percent = round(Psychosocial_N/N.Studies*100),
      Circuit.Based_N = sum(Circuit.Based),
      Circuit.Based_Percent = round(Circuit.Based_N/N.Studies*100),
      Alcohol_N = sum(Primary.Substance == 'Alcohol'),
      Alcohol_Percent = round(Alcohol_N/N.Studies*100),
      Nicotine_N = sum(Primary.Substance == 'Nicotine'),
      Nicotine_Percent = round(Nicotine_N/N.Studies*100),
      Stimulants_N = sum(Primary.Substance == 'Stimulants'),
      Stimulants_Percent = round(Stimulants_N/N.Studies*100),
      Opioids_N = sum(Primary.Substance == 'Opioids'),
      Opioids_Percent = round(Opioids_N/N.Studies*100),
      Cannabis_N = sum(Primary.Substance == 'Cannabis'),
      Cannabis_Percent = round(Cannabis_N/N.Studies*100),
      Polysubstance_N = sum(Primary.Substance == 'Polysubstance'),
      Polysubstance_Percent = round(Polysubstance_N/N.Studies*100)
    ) |>
    transmute(
      Age = paste0(Age_Mean, ' (', Age_SD, ')'),
      Percent.Female = paste0(Percent.Female_Mean, ' (', Percent.Female_SD, ')'),
      Percent.Male = paste0(Percent.Male_Mean, ' (', Percent.Male_SD, ')'),
      Treatment.Type = '',
      Pharmacological = paste0(Pharmacological_N, ' (', Pharmacological_Percent, '%)'),
      Psychosocial = paste0(Psychosocial_N, ' (', Psychosocial_Percent, '%)'),
      Circuit.Based = paste0(Circuit.Based_N, ' (', Circuit.Based_Percent, '%)'),
      Primary.Substance = '',
      Alcohol = paste0(Alcohol_N, ' (', Alcohol_Percent, '%)'),
      Nicotine = paste0(Nicotine_N, ' (', Nicotine_Percent, '%)'),
      Stimulants = paste0(Stimulants_N, ' (', Stimulants_Percent, '%)'),
      Opioids = paste0(Opioids_N, ' (', Opioids_Percent, '%)'),
      Cannabis = paste0(Cannabis_N, ' (', Cannabis_Percent, '%)'),
      Polysubstance = paste0(Polysubstance_N, ' (', Polysubstance_Percent, '%)')
    ) |>
    t() |>
    as.data.frame() |>
    tibble::rownames_to_column('Measure') |>
    mutate(Measure = ifelse(str_detect(Measure, 'Pharm|Psycho|Circuit|Alc|Nic|Stim|Opi|Cann|Poly'), paste0('-- ', Measure), Measure)) -> df_summary_all
  
  colnames(df_summary_all) <- c('Measure', dpVar)
  
  df_summary_all
  
}

df_table1_sum <- reduce(
  list(
    sum_table1(df_table1_prep, var = Omnibus),
    sum_table1(df_table1_prep, var = Outcome),
    sum_table1(df_table1_prep, var = Time),
    sum_table1(df_table1_prep, var = TimeTreatment)
  ),
  left_join,
  by = join_by(Measure)
)

df_table1_n_analyses <- df_coord_info |>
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
    N.Studies = length(Study.ID),
    N.Subjects = sum(N),
    .by = Contrast.Type
  ) |>
  rename(Analysis = Contrast.Type) |>
  filter(str_detect(Analysis, 'Task X Outcome$|Task X Time$|Task X Time X Treatment$')) |>
  mutate(
    Analysis = Analysis |> str_remove('Task X ') |> str_replace(' X ', ' x ')
  )

df_table1_n_all <- df_coord_info |>
  left_join(df_covidence_info, by = 'Study.ID') |>
  mutate(
    N = case_when(
      # crossover design - don't double-count placebo and treatment
      Contrast.Type == 'Task X Treatment' & Study.ID == 'Li 2020'~ N.Total.Sample1, 
      TRUE ~ rowSums(across(c(N.Total.Sample1, N.Sample2)), na.rm = TRUE)
    )
  ) |>
  select(Study.ID, N) |>
  distinct()  |> 
  arrange(Study.ID, desc(N)) |> 
  group_by(Study.ID) |>
  filter(row_number() == 1) |> 
  ungroup() |> 
  summarise(
    N.Studies = length(Study.ID),
    N.Subjects = sum(N),
  ) |>
  mutate(
    Analysis = 'Omnibus',
    .before = N.Studies
  )

df_table1_n <- rbind(df_table1_n_analyses, df_table1_n_all) |>
  mutate(
    Analysis = Analysis |>
      recode('Time x Treatment' = 'TimeTreatment') |>
      factor(levels = c('Omnibus', 'Outcome', 'Time', 'TimeTreatment'))
  ) |>
  arrange(Analysis) |>
  t() |>
  as.data.frame() |>
  tibble::rownames_to_column('Measure') |>
  janitor::row_to_names(1) |>
  rename(Measure = Analysis)

df_table1 <- rbind(df_table1_n, df_table1_sum) |>
  mutate(
    Measure = Measure |> recode('N.Studies' = 'No. of studies', 'N.Subjects' = 'No. of subjects', 'Age' = 'Age in years; Mean (SD)', 'Percent.Female' = '% Female; Mean (SD)', 'Percent.Male' = '% Male; Mean (SD)', 'Treatment.Type' = 'Treatment type; No. (%)', '-- Circuit.Based' = '-- Circuit-based', 'Primary.Substance' = 'Primary substance; No. (%)')
  )

#### Coordinate Tables ####

df_coordinates_updated <- readxl::read_xlsx(path = file.path(chr_file_path, 'Results/Coordinates/SDM_Coordinates.xlsx'), sheet = 'SDM_Coordinates') |>
  select(Analysis, MNI.Coordinate, Region.Final)

df_sdm_results |> 
  transmute(
    Analysis = contrast,
    Region = region,
    MNI.Coordinate = paste(mni_x, mni_y, mni_z, sep = ', '),
    Uncorrected_Voxels = voxels_uncorrected,
    Uncorrected_Z = sdm_z_uncorrected,
    Uncorrected_P = sdm_p_uncorrected,
    Corrected_Voxels = voxels_tfceCorrected,
    Corrected_Z = sdm_z_tfceCorrected,
    Corrected_P = sdm_p_tfceCorrected,
    Heterogeneity.I2 = I_2, 
    Metabias.P = metabias_p, 
    Excess.Significance.P = excess_sig_p
  ) |>
  mutate(
    across(matches('\\.P|_P'), ~case_when(
      .x < 0.001 ~ '< 0.001',
      TRUE ~ round(.x, 3) |> as.character()
    )),
    across(matches('\\.Z|_Z|\\.I'), ~round(.x, 3))
  ) |>
  left_join(df_coordinates_updated, by = join_by(Analysis, MNI.Coordinate)) |>
  mutate(
    Region = ifelse(!is.na(Region.Final), Region.Final, Region)
  ) |>
  select(-Region.Final) -> df_coord_prep

# run to update manual coordinate review spreadsheet
# df_coord_prep |>
#   select(1:6) |>
#   mutate(Region.Final = '') |>
#   write.csv(file = file.path(chr_file_path, 'Results/Coordinates/SDM_Coordinates.csv'), row.names = FALSE)

colnames(df_coord_prep) <- c('Analysis', 'Region', 'MNI Coordinate', 'Uncorrected_Voxels', 'Uncorrected_Z Score', 'Uncorrected_P-Value', 'TFCE Corrected_Voxels', 'TFCE Corrected_Z Score', 'TFCE Corrected_P-Value', 'Heterogeneity I2', 'Metabias \nP-Value', 'Excess Significance \nP-Value')

df_coord_prep |>
  filter(Analysis == 'All') |>
  select(-Analysis) -> df_coord_omnibus

df_coord_prep |>
  filter(Analysis == 'OutcomePre') |>
  select(-Analysis) -> df_coord_predictive

df_coord_prep |>
  filter(Analysis == 'Time') |>
  select(-Analysis) -> df_coord_response_time

df_coord_prep |>
  filter(Analysis == 'TimeTreatment') |>
  select(-Analysis) -> df_coord_time_treatment

df_coord_prep |>
  filter(Analysis == 'AllAlc') |>
  select(-Analysis) -> df_coord_omnibus_alc

df_coord_prep |>
  filter(Analysis == 'AllPharm') |>
  select(-Analysis) -> df_coord_omnibus_pharm

df_coord_prep |>
  filter(Analysis == 'AllPsych') |>
  select(-Analysis) -> df_coord_omnibus_psych

#### Print Outputs ####

df_table1 |>
  ffcar::ffcar_flextable(c('Measure', 'Omnibus', 'Predictive Biomarker', 'Response Biomarker \n(Time)', 'Response Biomarker \n(Time x Treatment)'), int_font_size = 10) |>
  width(j = 1, width = 2, unit = "in") |>
  compose(part = 'header', i = 1, j = 3,
          value = as_paragraph('Predictive Biomarker', as_sup('a'))) |>
  compose(part = 'header', i = 1, j = 4,
          value = as_paragraph('Response Biomarker \n(Time)', as_sup('b'))) |>
  compose(part = 'header', i = 1, j = 5,
          value = as_paragraph('Response Biomarker \n(Time x Treatment)', as_sup('c'))) |>
  compose(part = 'body', i = 5, j = 1,
          value = as_paragraph('Treatment type; No. (%)', as_sup('d'))) -> obj_flex_table1

fp_text_prop <- fp_text(font.size = 10)
prop_mod_super <- update(fp_text_prop, vertical.align = 'superscript')
prop_mod_italics <- update(fp_text_prop, italic = TRUE)

tbl1_footnote_a <- fpar(ftext('a', prop = prop_mod_super), ftext(' Studies reporting cue-induced activation measured before treatment that is statistically associated with a future clinical outcome (e.g., abstinence, relapse, craving reduction).', prop = fp_text_prop))
tbl1_footnote_b <- fpar(ftext('b', prop = prop_mod_super), ftext(' Studies reporting within-subject changes in cue-induced activation from baseline (pre-treatment) to follow-up (post-treatment).', prop = fp_text_prop))
tbl1_footnote_c <- fpar(ftext('c', prop = prop_mod_super), ftext(' Studies reporting significant interactions between time (pre- vs. post-treatment) and treatment group (active vs. control).', prop = fp_text_prop))
tbl1_footnote_d <- fpar(ftext('d', prop = prop_mod_super), ftext(' Counts sum to greater than 100% as several studies used multiple treatment modalities.', prop = fp_text_prop))

df_study_population |>
  ffcar::ffcar_flextable(c('Study', 'Primary Substance', 'N', '% Female', 'Age', 'Abstinent/ Detoxified \nBefore Treatment'), int_font_size = 10) |>
  # vline(j = c(1), part = 'body') |>
  width(j = 1, width = 1.5, unit = "in") |>
  width(j = 2, width = 2, unit = "in") |>
  width(j = c(3:5), width = 1, unit = "in") -> obj_flex_population

df_study_characteristics |>
  ffcar::ffcar_flextable(c('Study', 'Included Meta-Analyses', 'Treatment', 'Study Design', 'Cue Type', 'Time Between Scans', 'Predictive Biomarker Outcome'), int_font_size = 10) |>
  width(j = 1, width = 1.5, unit = "in") |>
  width(j = c(2:3), width = 1.8, unit = "in") |>
  width(j = c(4:6), width = 1, unit = "in") |>
  width(j = 7, width = 1.5, unit = "in") -> obj_flex_characteristics

format_flex_coord <- function (obj_flex) {
  
  obj_flex |>
    separate_header(split = '_', opts = c("span-top", "bottom-vspan")) |>
    compose(part = 'header', i = 1, j = 9,
            value = as_paragraph('Heterogeneity \nI', as_sup('2'))) |> 
    width(j = 1, width = 1.75, unit = "in") |> 
    width(j = 2, width = 1, unit = "in") |> 
    width(j = c(3:8), width = 0.65, unit = "in") |> 
    width(j = 9, width = 1.1, unit = "in") |> 
    width(j = 10, width = 0.75, unit = "in") |> 
    width(j = 11, width = 1, unit = "in")
  
}

df_coord_omnibus |>
  ffcar::ffcar_flextable(colnames(df_coord_omnibus), int_font_size = 10) |>
  format_flex_coord() -> obj_flex_coord_omnibus

df_coord_predictive |>
  ffcar::ffcar_flextable(colnames(df_coord_predictive), int_font_size = 10) |>
  format_flex_coord() -> obj_flex_coord_predictive

df_coord_response_time |>
  ffcar::ffcar_flextable(colnames(df_coord_response_time), int_font_size = 10) |>
  format_flex_coord() -> obj_flex_coord_response_time

df_coord_time_treatment |>
  ffcar::ffcar_flextable(colnames(df_coord_time_treatment), int_font_size = 10) |>
  format_flex_coord() -> obj_flex_coord_time_treatment

df_coord_omnibus_alc |>
  ffcar::ffcar_flextable(colnames(df_coord_omnibus_alc), int_font_size = 10) |>
  format_flex_coord() -> obj_flex_coord_omnibus_alc

df_coord_omnibus_pharm |>
  ffcar::ffcar_flextable(colnames(df_coord_omnibus_pharm), int_font_size = 10) |>
  format_flex_coord() -> obj_flex_coord_omnibus_pharm

df_coord_omnibus_psych |>
  ffcar::ffcar_flextable(colnames(df_coord_omnibus_psych), int_font_size = 10) |>
  format_flex_coord() -> obj_flex_coord_omnibus_psych

tbl_coord_comment_1 <- fpar(ftext('I', prop = fp_text_prop), ftext('2', prop = prop_mod_super), ftext(' quantifies the proportion of variability in voxel-wise effect sizes that is due to true differences between studies, with higher values (e.g. >50) indicating greater heterogeneity and lower consistency in activation patterns across studies.', prop = fp_text_prop))

tbl_coord_comment_2 <- fpar(ftext('The metabias ', prop = fp_text_prop), ftext('p', prop = prop_mod_italics), ftext('-value is a statistical measure used to detect potential publication bias or small-study effects in a meta-analysis. It assesses whether smaller studies tend to report disproportionately larger effect sizes compared to larger studies, which may suggest selective reporting of positive findings. If the metabias ', prop = fp_text_prop), ftext('p', prop = prop_mod_italics), ftext('-value is <0.05, this indicates statistically significant evidence of bias, suggesting that the results of the meta-analysis may be influenced by the selective publication of studies with larger or more favorable effects.', prop = fp_text_prop))

tbl_coord_comment_3 <- fpar(ftext('The excess significance ', prop = fp_text_prop), ftext('p', prop = prop_mod_italics), ftext('-value tests whether there are more significant findings across studies than expected given their statistical power, with a ', prop = fp_text_prop), ftext('p', prop = prop_mod_italics), ftext('-value < 0.05 suggesting potential reporting bias or inflation of effects due to selective publication.', prop = fp_text_prop))

par_linebreak <- fpar(ftext('', prop = fp_text_prop))

obj_doc <- officer::read_docx() |>
  extofficer::word_add_table(
    obj_flex_table1,
    string = 'Table 1: Summary characteristics of included studies'
  ) |>
  body_add_fpar(tbl1_footnote_a) |>
  body_add_fpar(tbl1_footnote_b) |>
  body_add_fpar(tbl1_footnote_c) |>
  body_add_fpar(tbl1_footnote_d) |>
  # body_add_break() |>
  extofficer::word_add_table(
    obj_flex_population,
    string = 'eTable 1: Description of study demographics'
  ) |>
  # body_add_break() |>
  extofficer::word_add_table(
    obj_flex_characteristics,
    string = 'eTable 2: Description of study characteristics'
  ) |>
  body_add_break() |>
  extofficer::word_add_table(
    obj_flex_coord_omnibus,
    string = 'eTable 3: Omnibus meta-analysis results'
  ) |>
  extofficer::word_add_table(
    obj_flex_coord_predictive,
    string = 'eTable 4: Predictive biomarker meta-analysis results'
  ) |>
  extofficer::word_add_table(
    obj_flex_coord_response_time,
    string = 'eTable 5: Response biomarker (time) meta-analysis results'
  ) |>
  extofficer::word_add_table(
    obj_flex_coord_time_treatment,
    string = 'eTable 6: Response biomarker (time x treatment) meta-analysis results'
  ) |>
  extofficer::word_add_table(
    obj_flex_coord_omnibus_alc,
    string = 'eTable 7: Omnibus meta-analysis results: alcohol subgroup'
  ) |>
  extofficer::word_add_table(
    obj_flex_coord_omnibus_pharm,
    string = 'eTable 8: Omnibus meta-analysis results: pharmacological treatment subgroup'
  ) |>
  extofficer::word_add_table(
    obj_flex_coord_omnibus_psych,
    string = 'eTable 9: Omnibus meta-analysis results: psychosocial treatment subgroup'
  ) |>
  # body_add_break() |>
  body_add_fpar(tbl_coord_comment_1) |>
  body_add_fpar(par_linebreak) |>
  body_add_fpar(tbl_coord_comment_2) |>
  body_add_fpar(par_linebreak) |>
  body_add_fpar(tbl_coord_comment_3) |>
  body_end_section_landscape()

chr_full_file_name <- paste0(chr_file_path, '/Results/Figures/Tables_', format(Sys.time(), '%Y_%m_%d'), '.docx')

obj_doc %>%
  print(
    chr_full_file_name
  )

