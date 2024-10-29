# R04-GenerateBrainMaps.R
# Report to generate files for SPM analysis.
#
# Maintained by Bryn Evohr <bevohr@mgh.harvard.edu>.
# Last Modified: 2024-10-29

#### Load Data ####

targets::tar_load_globals()
tar_load(df_coord_info)
tar_load(df_covidence_info)

#### Generate Files ####

##### Task X Time Contrasts #####

df_coord_time <- df_coord_info |>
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
  
  write.table(df_coord_time_file, file = paste0(chr_file_path, '/Results/time_20240930/', vchr_files_time[i]), sep = ",",
              row.names = FALSE, col.names = FALSE)
  
}

df_study_table_time <- df_coord_time_prepped |>
  transmute(
    study = Study.ID |> str_remove_all('-| '),
    n1 = N1,
    n2 = N2,
    t_thr = T.Threshold,
  )|>
  distinct()

write.table(df_study_table_time, file = paste0(chr_file_path, '/Results/time_20240930/sdm_table.txt'), sep = "\t",
            row.names = FALSE, col.names = TRUE, quote = FALSE)
##### Task X Outcome Contrasts #####

df_coord_outcome <- df_coord_info |>
  filter(Contrast.Type == 'Task X Outcome') |>
  mutate(
    N1 = case_when(
      is.na(N.Sample2) ~ N.Total.Sample1,
      TRUE ~ rowSums(across(matches('N.Total|N.Sample')))
    ),
    # everyone scanned at time one was also scanned at time 2 for these coordinates
    N2 = N1,
    # for corrected p = .05, change to uncorrected p = .001
    P.Threshold = ifelse(P.Threshold == .05, .001, P.Threshold),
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
  
  write.table(df_coord_outcome_file, file = paste0(chr_file_path, '/Results/outcome_20241021/', vchr_files_outcome[i]), sep = ",",
              row.names = FALSE, col.names = FALSE)
  
}

df_study_table_outcome <- df_coord_outcome_prepped |>
  transmute(
    study = Study.ID |> str_remove_all('-| '),
    n1 = N1,
    n2 = N2,
    t_thr = T.Threshold,
  )|>
  distinct()

write.table(df_study_table_outcome, file = paste0(chr_file_path, '/Results/outcome_20241021/sdm_table.txt'), sep = "\t",
            row.names = FALSE, col.names = TRUE, quote = FALSE)

##### Task X Outcome Contrasts (Pre/During) #####

df_coord_outcome_pre <- df_coord_info |>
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

df_coord_outcome_sep <- df_coord_outcome_pre |>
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

df_coord_outcome_prepped <- df_coord_outcome_pre |>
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
  
  write.table(df_coord_outcome_file, file = paste0(chr_file_path, '/Results/outcome_pre_20241011/', vchr_files_outcome[i]), sep = ",",
              row.names = FALSE, col.names = FALSE)
  
}

df_study_table_outcome <- df_coord_outcome_prepped |>
  transmute(
    study = Study.ID |> str_remove_all('-| '),
    n1 = N1,
    n2 = N2,
    t_thr = T.Threshold,
  )|>
  distinct()

write.table(df_study_table_outcome, file = paste0(chr_file_path, '/Results/outcome_pre_20241011/sdm_table.txt'), sep = "\t",
            row.names = FALSE, col.names = TRUE, quote = FALSE)

##### Task X Treatment Contrasts #####

df_coord_treatment <- df_coord_info |>
  filter(Contrast.Type == 'Task X Treatment') |>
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
  
  write.table(df_coord_treatment_file, file = paste0(chr_file_path, '/Results/treatment_20241029/', vchr_files_treatment[i]), sep = ",",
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

write.table(df_study_table_treatment, file = paste0(chr_file_path, '/Results/treatment_20241029/sdm_table.txt'), sep = "\t",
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
  
  write.table(df_coord_group_file, file = paste0(chr_file_path, '/Results/group_20241002/', vchr_files_group[i]), sep = ",",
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

write.table(df_study_table_group, file = paste0(chr_file_path, '/Results/group_20241002/sdm_table.txt'), sep = "\t",
            row.names = FALSE, col.names = TRUE, quote = FALSE)

##### All Contrasts (Abs) #####

df_coord_all <- df_coord_info |>
  mutate(
    T.Value = abs(T.Value),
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
  
  write.table(df_coord_file, file = paste0(chr_file_path, '/Results/all_abs_20240930/', vchr_files[i]), sep = ",",
              row.names = FALSE, col.names = FALSE)
  
}

df_study_table <- df_coord_prepped |>
  transmute(
    study = Study.ID |> str_remove_all('-| '),
    n1 = N,
    t_thr = T.Threshold,
  )|>
  distinct()

write.table(df_study_table, file = paste0(chr_file_path, '/Results/all_abs_20240930/sdm_table.txt'), sep = "\t",
            row.names = FALSE, col.names = TRUE, quote = FALSE)

##### All Contrasts (Pos/Neg) #####

df_coord_all <- df_coord_info |>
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
  
  write.table(df_coord_file, file = paste0(chr_file_path, '/Results/all_20241001/', vchr_files[i]), sep = ",",
              row.names = FALSE, col.names = FALSE)
  
}

df_study_table <- df_coord_prepped |>
  transmute(
    study = Study.ID |> str_remove_all('-| '),
    n1 = N,
    t_thr = T.Threshold,
  )|>
  distinct()

write.table(df_study_table, file = paste0(chr_file_path, '/Results/all_20241001/sdm_table.txt'), sep = "\t",
            row.names = FALSE, col.names = TRUE, quote = FALSE)

##### All Contrasts (Pos/Neg) - Alcohol #####

df_coord_all_alc <- df_coord_info |>
  left_join(df_covidence_info, by = c('Study.ID' = 'Study')) |>
  filter(Drug.Type == 'Alcohol') |>
  mutate(
    N = case_when(
      is.na(N.Sample2) ~ N.Total.Sample1,
      TRUE ~ rowSums(across(matches('N.Total|N.Sample')))
    ),
    T.Threshold = qt(P.Threshold / 2, N-1, lower.tail = FALSE)
  ) 

df_coord_sep_alc <- df_coord_all_alc |>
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

df_coord_prepped_alc <- df_coord_all_alc |>
  left_join(df_coord_sep_alc, by = join_by(Study.ID, N, T.Threshold)) |>
  mutate(
    Study.ID = paste0(row, Study.ID),
    FileName = paste0(row, FileName)
  )

vchr_files_alc <- df_coord_prepped_alc |>
  select(FileName) |>
  distinct() |>
  pull()

for (i in 1:length(vchr_files_alc)) {
  
  df_coord_prepped_alc |>
    filter(FileName == vchr_files_alc[i]) |>
    select(X, Y, Z, T.Value) -> df_coord_file_alc
  
  write.table(df_coord_file_alc, file = paste0(chr_file_path, '/Results/all_alc_20241011/', vchr_files_alc[i]), sep = ",",
              row.names = FALSE, col.names = FALSE)
  
}

df_study_table_alc <- df_coord_prepped_alc |>
  transmute(
    study = Study.ID |> str_remove_all('-| '),
    n1 = N,
    t_thr = T.Threshold,
  )|>
  distinct()

write.table(df_study_table_alc, file = paste0(chr_file_path, '/Results/all_alc_20241011/sdm_table.txt'), sep = "\t",
            row.names = FALSE, col.names = TRUE, quote = FALSE)

##### All Contrasts (Pos/Neg) - Nicotine #####

df_coord_all_nic <- df_coord_info |>
  left_join(df_covidence_info, by = c('Study.ID' = 'Study')) |>
  filter(Drug.Type == 'Nicotine') |>
  mutate(
    N = case_when(
      is.na(N.Sample2) ~ N.Total.Sample1,
      TRUE ~ rowSums(across(matches('N.Total|N.Sample')))
    ),
    T.Threshold = qt(P.Threshold / 2, N-1, lower.tail = FALSE)
  ) 

df_coord_sep_nic <- df_coord_all_nic |>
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

df_coord_prepped_nic <- df_coord_all_nic |>
  left_join(df_coord_sep_nic, by = join_by(Study.ID, N, T.Threshold)) |>
  mutate(
    Study.ID = paste0(row, Study.ID),
    FileName = paste0(row, FileName)
  )

vchr_files_nic <- df_coord_prepped_nic |>
  select(FileName) |>
  distinct() |>
  pull()

for (i in 1:length(vchr_files_nic)) {
  
  df_coord_prepped_nic |>
    filter(FileName == vchr_files_nic[i]) |>
    select(X, Y, Z, T.Value) -> df_coord_file_nic
  
  write.table(df_coord_file_nic, file = paste0(chr_file_path, '/Results/all_nic_20241011/', vchr_files_nic[i]), sep = ",",
              row.names = FALSE, col.names = FALSE)
  
}

df_study_table_nic <- df_coord_prepped_nic |>
  transmute(
    study = Study.ID |> str_remove_all('-| '),
    n1 = N,
    t_thr = T.Threshold,
  )|>
  distinct()

write.table(df_study_table_nic, file = paste0(chr_file_path, '/Results/all_nic_20241011/sdm_table.txt'), sep = "\t",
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
    Studies = length(Study.ID),
    N = sum(N)
  )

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
    Studies = length(Study.ID),
    N = sum(N)
  )

df_coord_time |>
  select(Study.ID, N1) |>
  distinct() |> 
  arrange(Study.ID, desc(N1)) |> 
  group_by(Study.ID) |>
  filter(row_number() == 1) |> 
  ungroup() |>
  summarise(
    Studies = length(Study.ID),
    N = sum(N1)
  )

df_coord_outcome_pre |>
  select(Study.ID, N1) |>
  distinct() |> 
  arrange(Study.ID, desc(N1)) |> 
  group_by(Study.ID) |>
  filter(row_number() == 1) |> 
  ungroup() |>
  summarise(
    Studies = length(Study.ID),
    N = sum(N1)
  )

df_coord_info |>
  left_join(df_covidence_info, by = 'Study.ID') |>
  select(Study.ID, Drug.Type) |>
  distinct() |>
  group_by(Drug.Type) |>
  count() |>
  arrange(n)

