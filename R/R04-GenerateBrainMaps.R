# R04-GenerateBrainMaps.R
# Report to generate files for SPM analysis.
#
# Maintained by Bryn Evohr <bevohr@mgh.harvard.edu>.
# Last Modified: 2025-05-13

#### Load Data ####

targets::tar_load_globals()
tar_load(df_coord_info)
tar_load(df_covidence_info)

#### Helper Functions ####

build_jackknife_tbl <- function (vchr_files) {
  
  mat <- matrix(0:0, nrow = length(vchr_files), ncol = length(vchr_files))
  mat[upper.tri(mat)] <- 1
  mat[lower.tri(mat)] <- 1
  
  df_tri <- as.data.frame(mat)
  
  colnames(df_tri) <- paste0('jk_', str_extract(vchr_files, '^([^.]+)'))
  
  df_tri |>
    mutate(
      study = str_extract(vchr_files, '^([^.]+)'),
      .before = 1
    )
  
}

#### Generate Files ####

##### Task X Time Contrasts #####

df_coord_time <- df_coord_info |>
  left_join(df_covidence_info, by = join_by(Study.ID)) |>
  filter(Contrast.Type == 'Task X Time') |>
  mutate(
    N1 = case_when(
      is.na(N.Sample2) ~ N.Total.Sample1,
      TRUE ~ rowSums(across(matches('N.Total|N.Sample')))
    ),
    # everyone scanned at time one was also scanned at time 2 for these coordinates
    N2 = N1,
    T.Threshold = qt(P.Threshold / 2, N1-1, lower.tail = FALSE)
  )

df_coord_time_sep <- df_coord_time |>
  transmute(
    Study.ID,
    N1,
    N2,
    T.Threshold,
  ) |>
  distinct() |>
  group_by(Study.ID) |>
  mutate(
    row = row_number()
  ) |>
  ungroup()

df_coord_time_prepped <- df_coord_time |>
  left_join(df_coord_time_sep, by = join_by(Study.ID, N1, N2, T.Threshold)) |>
  mutate(
    Study.ID = paste0(row, Study.ID),
    FileName = paste0(row, FileName)
  )

vchr_files_time <- df_coord_time_prepped |>
  select(FileName) |>
  distinct() |>
  pull()

for (i in 1:length(vchr_files_time)) {
  
  df_coord_time_prepped |>
    filter(FileName == vchr_files_time[i]) |>
    select(X, Y, Z, T.Value) -> df_coord_time_file
  
  write.table(df_coord_time_file, file = paste0(chr_file_path, '/Results/time_20241217/', vchr_files_time[i]), sep = ",",
              row.names = FALSE, col.names = FALSE)
  
}

df_study_table_time <- df_coord_time_prepped |>
  transmute(
    study = Study.ID |> str_remove_all('-| '),
    n1 = N1,
    n2 = N2,
    t_thr = T.Threshold,
    time = Time.Between.Scans |> as.integer()
  )|>
  distinct()

write.table(df_study_table_time, file = paste0(chr_file_path, '/Results/time_20241217/sdm_table.txt'), sep = "\t",
            row.names = FALSE, col.names = TRUE, quote = FALSE)

##### Task X Outcome Contrasts #####

df_coord_outcome <- df_coord_info |>
  filter(Contrast.Type == 'Task X Outcome' & Time != 'Post Treatment') |>
  mutate(
    N1 = case_when(
      is.na(N.Sample2) ~ N.Total.Sample1,
      TRUE ~ rowSums(across(matches('N.Total|N.Sample')))
    ),
    # everyone scanned at time one was also scanned at time 2 for these coordinates
    N2 = N1,
    T.Threshold = qt(P.Threshold / 2, N1-1, lower.tail = FALSE)
  )

df_coord_outcome_sep <- df_coord_outcome |>
  transmute(
    Study.ID,
    N1,
    N2,
    T.Threshold,
  ) |>
  distinct() |>
  group_by(Study.ID) |>
  mutate(
    row = row_number()
  ) |>
  ungroup()

df_coord_outcome_prepped <- df_coord_outcome |>
  left_join(df_coord_outcome_sep, by = join_by(Study.ID, N1, N2, T.Threshold)) |>
  mutate(
    Study.ID = paste0(row, Study.ID),
    FileName = paste0(row, FileName)
  )

vchr_files_outcome <- df_coord_outcome_prepped |>
  select(FileName) |>
  distinct() |>
  pull()

for (i in 1:length(vchr_files_outcome)) {
  
  df_coord_outcome_prepped |>
    filter(FileName == vchr_files_outcome[i]) |>
    select(X, Y, Z, T.Value) -> df_coord_outcome_file
  
  write.table(df_coord_outcome_file, file = paste0(chr_file_path, '/Results/outcome_pre_20241216/', vchr_files_outcome[i]), sep = ",",
              row.names = FALSE, col.names = FALSE)
  
}

df_study_table_outcome <- df_coord_outcome_prepped |>
  transmute(
    study = Study.ID |> str_remove_all('-| '),
    n1 = N1,
    n2 = N2,
    t_thr = T.Threshold,
    outcome_type = Outcome.Type |> case_match('Direct' ~ 0, 'Proxy' ~ 1)
  )|>
  distinct()

write.table(df_study_table_outcome, file = paste0(chr_file_path, '/Results/outcome_pre_20241216/sdm_table.txt'), sep = "\t",
            row.names = FALSE, col.names = TRUE, quote = FALSE)

##### Task X Treatment Contrasts #####

df_coord_treatment <- df_coord_info |>
  filter(Contrast.Type == 'Task X Treatment' & Time != 'Pre Treatment') |>
  mutate(
    N1 = N.Total.Sample1,
    N2 = N.Sample2,
    T.Threshold = qt(P.Threshold / 2, N1-1, lower.tail = FALSE)
  )

df_coord_treatment_sep <- df_coord_treatment |>
  transmute(
    Study.ID,
    N1,
    N2,
    T.Threshold,
  ) |>
  distinct() |>
  group_by(Study.ID) |>
  mutate(
    row = row_number()
  ) |>
  ungroup()

df_coord_treatment_prepped <- df_coord_treatment |>
  left_join(df_coord_treatment_sep, by = join_by(Study.ID, N1, N2, T.Threshold)) |>
  mutate(
    Study.ID = paste0(row, Study.ID),
    FileName = paste0(row, FileName)
  )

vchr_files_treatment <- df_coord_treatment_prepped |>
  select(FileName) |>
  distinct() |>
  pull()

for (i in 1:length(vchr_files_treatment)) {
  
  df_coord_treatment_prepped |>
    filter(FileName == vchr_files_treatment[i]) |>
    select(X, Y, Z, T.Value) -> df_coord_treatment_file
  
  write.table(df_coord_treatment_file, file = paste0(chr_file_path, '/Results/treatment_post_20241216/', vchr_files_treatment[i]), sep = ",",
              row.names = FALSE, col.names = FALSE)
  
}

df_study_table_treatment <- df_coord_treatment_prepped |>
  transmute(
    study = Study.ID |> str_remove_all('-| '),
    n1 = N1,
    n2 = N2,
    t_thr = T.Threshold,
  )|>
  distinct()

write.table(df_study_table_treatment, file = paste0(chr_file_path, '/Results/treatment_post_20241216/sdm_table.txt'), sep = "\t",
            row.names = FALSE, col.names = TRUE, quote = FALSE)

##### Task X Group Contrasts #####

df_coord_group <- df_coord_info |>
  filter(Contrast.Type == 'Task X Group') |>
  mutate(
    N1 = N.Total.Sample1,
    N2 = N.Sample2,
    T.Threshold = qt(P.Threshold / 2, N1-1, lower.tail = FALSE)
  )

df_coord_group_sep <- df_coord_group |>
  transmute(
    Study.ID,
    N1,
    N2,
    T.Threshold,
  ) |>
  distinct() |>
  group_by(Study.ID) |>
  mutate(
    row = row_number()
  ) |>
  ungroup()

df_coord_group_prepped <- df_coord_group |>
  left_join(df_coord_group_sep, by = join_by(Study.ID, N1, N2, T.Threshold)) |>
  mutate(
    Study.ID = paste0(row, Study.ID),
    FileName = paste0(row, FileName)
  )

vchr_files_group <- df_coord_group_prepped |>
  select(FileName) |>
  distinct() |>
  pull()

for (i in 1:length(vchr_files_group)) {
  
  df_coord_group_prepped |>
    filter(FileName == vchr_files_group[i]) |>
    select(X, Y, Z, T.Value) -> df_coord_group_file
  
  write.table(df_coord_group_file, file = paste0(chr_file_path, '/Results/group_20241217/', vchr_files_group[i]), sep = ",",
              row.names = FALSE, col.names = FALSE)
  
}

df_study_table_group <- df_coord_group_prepped |>
  transmute(
    study = Study.ID |> str_remove_all('-| '),
    n1 = N1,
    n2 = N2,
    t_thr = T.Threshold,
  )|>
  distinct()

write.table(df_study_table_group, file = paste0(chr_file_path, '/Results/group_20241217/sdm_table.txt'), sep = "\t",
            row.names = FALSE, col.names = TRUE, quote = FALSE)

##### All Contrasts #####

df_coord_all <- df_coord_info |>
  left_join(df_covidence_info, by = 'Study.ID') |>
  mutate(
    N = case_when(
      is.na(N.Sample2) ~ N.Total.Sample1,
      TRUE ~ rowSums(across(matches('N.Total|N.Sample')))
    ),
    T.Threshold = qt(P.Threshold / 2, N-1, lower.tail = FALSE)
  ) 

df_coord_sep <- df_coord_all |>
  transmute(
    Study.ID,
    N,
    T.Threshold,
  ) |>
  distinct() |>
  group_by(Study.ID) |>
  mutate(
    row = row_number()
  ) |>
  ungroup()

df_coord_prepped <- df_coord_all |>
  left_join(df_coord_sep, by = join_by(Study.ID, N, T.Threshold)) |>
  mutate(
    Study.ID = paste0(row, Study.ID),
    FileName = paste0(row, FileName)
  )

vchr_files <- df_coord_prepped |>
  select(FileName) |>
  distinct() |>
  pull()

for (i in 1:length(vchr_files)) {
  
  df_coord_prepped |>
    filter(FileName == vchr_files[i]) |>
    select(X, Y, Z, T.Value) -> df_coord_file
  
  write.table(df_coord_file, file = paste0(chr_file_path, '/Results/all_20241217/', vchr_files[i]), sep = ",",
              row.names = FALSE, col.names = FALSE)
  
}

df_study_table <- df_coord_prepped |>
  transmute(
    study = Study.ID |> str_remove_all('-| '),
    n1 = N,
    t_thr = T.Threshold,
    drug_type = Drug.Type |> recode('Alcohol, Opioids, Stimulants, Cannabis, Hallucinogens' = 'All'),
    drug_type_num = drug_type |> factor() |> as.integer()
  ) |>
  distinct()

write.table(df_study_table, file = paste0(chr_file_path, '/Results/all_20241217/sdm_table.txt'), sep = "\t",
            row.names = FALSE, col.names = TRUE, quote = FALSE)

##### Task x Time x Treatment #####

df_coord_time_treat <- df_coord_info |>
  left_join(df_covidence_info, by = 'Study.ID') |>
  filter(Contrast.Type == 'Task X Time X Treatment' & Multi.Direction != 'exclude') |>
  mutate(
    N1 = N.Total.Sample1,
    N2 = N.Sample2,
    T.Value = case_when(
      Multi.Direction == 'negative' ~ T.Value * -1,
      Multi.Direction == 'positive' ~ T.Value
    ),
    T.Threshold = qt(P.Threshold / 2, N1-1, lower.tail = FALSE)
  )

df_coord_time_treat_sep <- df_coord_time_treat |>
  transmute(
    Study.ID,
    N1,
    N2,
    T.Threshold,
  ) |>
  distinct() |>
  group_by(Study.ID) |>
  mutate(
    row = row_number()
  ) |>
  ungroup()

df_coord_time_treat_prepped <- df_coord_time_treat |>
  left_join(df_coord_time_treat_sep, by = join_by(Study.ID, N1, N2, T.Threshold)) |>
  mutate(
    Study.ID = paste0(row, Study.ID),
    FileName = paste0(row, FileName)
  )

vchr_files_time_treat <- df_coord_time_treat_prepped |>
  select(FileName) |>
  distinct() |>
  pull()

for (i in 1:length(vchr_files_time_treat)) {
  
  df_coord_time_treat_prepped |>
    filter(FileName == vchr_files_time_treat[i]) |>
    select(X, Y, Z, T.Value) -> df_coord_time_treat_file
  
  write.table(df_coord_time_treat_file, file = paste0(chr_file_path, '/Results/time_treatment_20250110/', vchr_files_time_treat[i]), sep = ",",
              row.names = FALSE, col.names = FALSE)
  
}

df_jk_time_treat <- build_jackknife_tbl(vchr_files_time_treat)

df_study_table_time_treat <- df_coord_time_treat_prepped |>
  transmute(
    study = Study.ID |> str_remove_all('-| '),
    n1 = N1,
    n2 = N2,
    t_thr = T.Threshold,
    treatment_type = Active.Treatment,
    treatment_type_num = Active.Treatment |> as.factor() |> forcats::fct_rev() |> as.integer(),
    time = Time.Between.Scans |> as.integer()
  ) |>
  distinct() |>
  left_join(df_jk_time_treat, by = 'study')

write.table(df_study_table_time_treat, file = paste0(chr_file_path, '/Results/time_treatment_20250110/sdm_table.txt'), sep = "\t",
            row.names = FALSE, col.names = TRUE, quote = FALSE)

##### 3+4 Way Contrasts #####

df_coord_multi <- df_coord_info |>
  filter(str_count(Contrast.Type, ' X ')>=2) |>
  mutate(
    N1 = N.Total.Sample1,
    N2 = N.Sample2,
    T.Threshold = qt(P.Threshold / 2, N1-1, lower.tail = FALSE)
  )

df_coord_multi_sep <- df_coord_multi |>
  transmute(
    Study.ID,
    N1,
    N2,
    T.Threshold,
  ) |>
  distinct() |>
  group_by(Study.ID) |>
  mutate(
    row = row_number()
  ) |>
  ungroup()

df_coord_multi_prepped <- df_coord_multi |>
  left_join(df_coord_multi_sep, by = join_by(Study.ID, N1, N2, T.Threshold)) |>
  mutate(
    Study.ID = paste0(row, Study.ID),
    FileName = paste0(row, FileName)
  )

vchr_files_multi <- df_coord_multi_prepped |>
  select(FileName) |>
  distinct() |>
  pull()

for (i in 1:length(vchr_files_multi)) {
  
  df_coord_multi_prepped |>
    filter(FileName == vchr_files_multi[i]) |>
    select(X, Y, Z, T.Value) -> df_coord_multi_file
  
  write.table(df_coord_multi_file, file = paste0(chr_file_path, '/Results/multi_20241002/', vchr_files_multi[i]), sep = ",",
              row.names = FALSE, col.names = FALSE)
  
}

df_study_table_multi <- df_coord_multi_prepped |>
  transmute(
    study = Study.ID |> str_remove_all('-| '),
    n1 = N1,
    n2 = N2,
    t_thr = T.Threshold,
  )|>
  distinct()

write.table(df_study_table_multi, file = paste0(chr_file_path, '/Results/multi_20241002/sdm_table.txt'), sep = "\t",
            row.names = FALSE, col.names = TRUE, quote = FALSE)

#### Summary Tables ####

df_coord_all |>
  select(Study.ID, N) |>
  distinct() |> 
  arrange(Study.ID, desc(N)) |> 
  group_by(Study.ID) |>
  filter(row_number() == 1) |> 
  ungroup() |>
  summarise(
    Analysis = 'All',
    Studies = length(Study.ID),
    N = sum(N)
  ) -> df_all_sum

df_coord_treatment |>
  select(Study.ID, N1, N2) |>
  distinct() |> 
  arrange(Study.ID, desc(N1)) |> 
  group_by(Study.ID) |>
  filter(row_number() == 1) |> 
  ungroup() |>
  mutate(
    # Li 2020 is a within subjects crossover design (don't double-count)
    N = ifelse(Study.ID == 'Li 2020', N1, rowSums(across(matches('N\\d{1}$')))),
  ) |>
  summarise(
    Analysis = 'Treatment',
    Studies = length(Study.ID),
    N = sum(N)
  ) -> df_treatment_sum

df_coord_time |>
  select(Study.ID, N1) |>
  distinct() |> 
  arrange(Study.ID, desc(N1)) |> 
  group_by(Study.ID) |>
  filter(row_number() == 1) |> 
  ungroup() |>
  summarise(
    Analysis = 'Time',
    Studies = length(Study.ID),
    N = sum(N1)
  ) -> df_time_sum

df_coord_outcome |>
  select(Study.ID, N1) |>
  distinct() |> 
  arrange(Study.ID, desc(N1)) |> 
  group_by(Study.ID) |>
  filter(row_number() == 1) |> 
  ungroup() |>
  summarise(
    Analysis = 'Outcome',
    Studies = length(Study.ID),
    N = sum(N1)
  ) -> df_outcome_sum

df_coord_group |>
  select(Study.ID, N1) |>
  distinct() |> 
  arrange(Study.ID, desc(N1)) |> 
  group_by(Study.ID) |>
  filter(row_number() == 1) |> 
  ungroup() |>
  summarise(
    Analysis = 'Group',
    Studies = length(Study.ID),
    N = sum(N1)
  ) -> df_group_sum

df_coord_all |>
  filter(Drug.Type == 'Alcohol') |>
  select(Study.ID, N) |>
  distinct() |> 
  arrange(Study.ID, desc(N)) |> 
  group_by(Study.ID) |>
  filter(row_number() == 1) |> 
  ungroup() |>
  summarise(
    Analysis = 'All (Alcohol)',
    Studies = length(Study.ID),
    N = sum(N)
  ) -> df_all_alc_sum

df_coord_all |>
  filter(Drug.Type == 'Nicotine') |>
  select(Study.ID, N) |>
  distinct() |> 
  arrange(Study.ID, desc(N)) |> 
  group_by(Study.ID) |>
  filter(row_number() == 1) |> 
  ungroup() |>
  summarise(
    Analysis = 'All (Nicotine)',
    Studies = length(Study.ID),
    N = sum(N)
  ) -> df_all_nic_sum

df_sum_analyses <- rbind(df_all_sum, df_outcome_sum, df_time_sum, df_treatment_sum, df_group_sum, df_all_alc_sum, df_all_nic_sum)

df_coord_info |>
  left_join(df_covidence_info, by = 'Study.ID') |>
  select(Study.ID, Drug.Type) |>
  distinct() |>
  group_by(Drug.Type) |>
  count() |>
  arrange(desc(n)) -> df_drug_types

