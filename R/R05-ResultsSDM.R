# R05-ResultsSDM.R
# Report to pull and process SDM analysis results.
# Note: peak coordinate results are called "extracts".
#
# Maintained by Bryn Evohr <bevohr@mgh.harvard.edu>.
# Last Modified: 2025-05-13

res_fsl_clusters <- function (chr_file_path) {
  
  # find all current results folders that may contain extracts
  vchr_cluster_paths_all <- file.path(
    chr_file_path,
    'Results',
    dir(file.path(chr_file_path, 'Results')) |>
      keep(str_detect, '\\w+_\\d{8}')
  )
  
  exclude_missing_output <- function (chr_cluster_path) {
    
    int_nrow <- dir(chr_cluster_path, full.names=TRUE, recursive = TRUE) |>
      keep(str_detect, '\\.csv$') |>
      set_names(~ .) |>
      imap_dfr(~ {
        df <- read.csv(.x)
        df['file_name'] <- .y
        df
      }) |>
      suppressWarnings() |>
      nrow()
    
    data.frame(chr_cluster_path, exclude = int_nrow == 0)
    
  }
  
  # update file paths to exclude those missing required files
  vchr_cluster_paths <- do.call(rbind, lapply(vchr_cluster_paths_all, exclude_missing_output)) |>
    filter(exclude != TRUE) |> 
    pull(chr_cluster_path)
  
  pull_cluster_output <- function (chr_cluster_path) {
    
    dir(chr_cluster_path, full.names=TRUE, recursive = TRUE) |>
      keep(str_detect, '\\.csv$') |>
      set_names(~ .) |>
      imap_dfr(~ {
        df <- read.csv(.x)
        df['file_name'] <- .y
        df
      }) |>
      suppressWarnings() |>
      transmute(
        contrast = str_extract(file_name, '(?<=Results/)(.*?)(?=/)') |> str_remove('\\_\\d{8}') |> str_replace_all('\\_', ' ') |> str_to_title() |> str_remove_all(' '),
        p_correction = case_when(
          str_detect(file_name, 'tfce') ~ 'tfceCorrected',
          TRUE ~ 'uncorrected'
        ),
        direction = case_when(
          str_detect(file_name, 'neg') ~ 'neg',
          str_detect(file_name, 'pos') ~ 'pos',
          str_detect(contrast, 'All') ~ 'pos',
          str_detect(contrast, 'Time') ~ 'neg'
        ),
        cluster_index = `Cluster.Index`,
        mni_x = `MAX.X..mm.`,
        mni_y = `MAX.Y..mm.`,
        mni_z = `MAX.Z..mm.`,
        voxels_activated = Voxels,
        cluster_p = MAX
      ) |>
      filter(voxels_activated >= 10)
    
  }
  
  # load and process all FSL results
  do.call(rbind, lapply(vchr_cluster_paths, pull_cluster_output))
  
}

res_sdm_clusters <- function (chr_file_path) {
  
  vchr_cluster_paths_all <- file.path(
    chr_file_path,
    'Results',
    dir(file.path(chr_file_path, 'Results')) |>
      keep(str_detect, '\\w+_\\d{8}')
  )
  
  exclude_missing_output <- function (chr_cluster_path) {
    
    int_length <- dir(chr_cluster_path, full.names=TRUE, recursive = FALSE) |>
      keep(str_detect, '.htm$') |>
      length()
    
    data.frame(chr_cluster_path, exclude = int_length == 0)
    
  }
  
  # update file paths to exclude those missing required files
  vchr_cluster_paths <- do.call(rbind, lapply(vchr_cluster_paths_all, exclude_missing_output)) |>
    filter(exclude != TRUE) |> 
    pull(chr_cluster_path)
  
  pull_sdm_clusters <- function (chr_cluster_path) {
    
    # helper function to select first five columns if >5 exist
    select_cols <- function (x) {
      
      if (length(x) > 5) {
        x |> select(1:5)
      } else x
      
    }
    
    # helper function to add missing columns
    add_cols <- function(df, cols) {
      
      add <- cols[!cols %in% names(df)]
      if(length(add) !=0 ) df[add] <- NA
      return(df)
      
    }
    
    dir(chr_cluster_path, full.names=TRUE, recursive = FALSE) |>
      keep(str_detect, '.htm$') |>
      set_names(~ basename(.)) |>
      imap_dfr(~ {
        
        lst_scrape_tables <- rvest::read_html(.x) |> rvest::html_table(header = TRUE, trim = TRUE)
        
        lst_tables_extract <- lapply(lst_scrape_tables, select_cols) |>
          keep(~identical(names(.x), c('MNI coordinate', 'SDM-Z', 'P', 'Voxels', 'Description')))
        
        df_scrape_coord <- rbind(
          # table of positive coordinates
          lst_tables_extract[[1]] |> select(1:5) |> filter(str_detect(Voxels, '^\\d{1,4}$') | `MNI coordinate` == '(none)') |>
            mutate(
              direction = 'pos',
              .before = `MNI coordinate`
            ),
          # table of negative coordinates
          lst_tables_extract[[2]] |> select(1:5) |> filter(str_detect(Voxels, '^\\d{1,4}$') | `MNI coordinate` == '(none)') |>
            mutate(
              direction = 'neg',
              .before = `MNI coordinate`
            )
        )
        
        df_scrape_coord['file_name'] <- .y
        df_scrape_coord
        
      }) |>
      filter(`MNI coordinate` != '(none)') |>
      transmute(
        contrast = str_extract(file_name, '(.*?)(?=\\_)'),
        p_correction = str_extract(file_name, '(?<=z\\_)(.*?)(?=\\_)'),
        direction,
        mni = `MNI coordinate`,
        sdm_z = `SDM-Z`,
        sdm_p = P,
        voxels = Voxels,
        region = Description
      ) |>
      separate_wider_delim(cols = mni, delim = ',', names = c('mni_x', 'mni_y', 'mni_z')) |>
      pivot_wider(
        names_from = p_correction,
        values_from = c(sdm_z, sdm_p, voxels)
      ) |> 
      add_cols(c("sdm_z_tfceCorrected", "sdm_z_uncorrected", "sdm_p_tfceCorrected", "sdm_p_uncorrected", "voxels_tfceCorrected", "voxels_uncorrected")) |>
      mutate(
        across(matches('sdm_p'), ~ifelse(.x == '~0', '0.000000000
', .x)),
        across(matches('mni|sdm|voxels'), as.numeric)
      ) |>
      select(!matches('sdm|voxels'), contains('uncorrected'), contains('tfceCorrected'))
    
  }
  
  # load and process all SDM cluster results
  do.call(rbind, lapply(vchr_cluster_paths, pull_sdm_clusters))
  
}

res_sdm_extracts <- function (chr_file_path) {
  
  # find all current results folders that may contain extracts
  vchr_possible_extract_paths <- file.path(
    chr_file_path,
    'Results',
    dir(file.path(chr_file_path, 'Results')) |>
      keep(str_detect, '\\w+_\\d{8}'),
    'extracts'
  )
  
  # pull only existing extracts paths
  vchr_extract_paths <- vchr_possible_extract_paths[file.exists(vchr_possible_extract_paths)]
  
  # helper function to load and process all text files
  pull_sdm_results <- function (chr_extract_path) {
    
    dir(chr_extract_path, full.names=TRUE, recursive = TRUE) |>
      keep(str_detect, '\\.txt$') |>
      set_names(~ basename(.)) |>
      imap_dfr(~ {
        df <- read.table(.x, fill = TRUE, quote="\\", sep = '\t', header = TRUE, nrows = 11)
        df['file_name'] <- .y
        df
      }) |>
      transmute(
        contrast = str_extract(file_name, '(?<=\\_)(.*?)(?=\\_)'),
        p_correction = str_extract(file_name, '(?<=z\\_)(.*?)(?=\\_)'),
        direction = ifelse(str_detect(file_name, 'neg'), 'neg', 'pos'),
        sdm_index = str_extract(file_name, '(?<=peak)(.*?)(?=\\_)') |> as.numeric(),
        mni_coord = str_extract(file_name, '(?<=peak\\d{1,2}\\_)(.*?)(?=\\.txt)'),
        p_threshold = str_extract(file_name, '(?<=p\\_)(.*?)(?=\\_)') |> as.numeric(),
        voxel_extent = str_extract(file_name, '(?<=00\\_)(.*?)(?=\\_)') |> as.numeric(),
        map = case_when(
          str_detect(map, 'Hedges') ~ 'Hedges_g',
          str_detect(map, 'tau') ~ 'tau_2',
          str_detect(map, '>H<') ~ 'H_2',
          str_detect(map, '>I<') ~ 'I_2',
          str_detect(map, '>Q<') ~ 'Q_2',
          TRUE ~ map
        ),
        estimate,
        variance,
        sdm_z
      ) |>
      separate_wider_delim(cols = mni_coord, delim = '_', names = c('mni_x', 'mni_y', 'mni_z')) |>
      mutate(across(starts_with('mni'), as.numeric)) |>
      pivot_longer(
        cols = c(estimate, variance, sdm_z),
        names_to = 'statistic',
        values_to = 'value'
      ) |>
      filter(!is.na(value)) |>
      mutate(
        map = case_when(
          statistic != 'estimate' ~ paste0(map, '_', statistic),
          TRUE ~ map
        )
      ) |>
      select(-statistic) |>
      pivot_wider(
        names_from = map,
        values_from = value
      ) |>
      # all tfce-corrected coordinates are dupes of uncorrected
      # tfce just filters out coordinates with tfce corrp > 0.95 
      filter(p_correction == 'uncorrected') |>
      select(-c(p_correction, p_threshold, voxel_extent), -matches('_I00')) -> df_results
    
    if ('corrp_tfce' %in% colnames(df_results)) {return(df_results)} else {
      
      message(paste0('TFCE corrected results not included in ', unique(df_results$contrast), ' analysis.'))
      
      df_results |>
        mutate(
          corrp_voxel = NA,
          corrp_voxel_neg = NA,
          corrp_tfce = NA,
          corrp_tfce_neg = NA
        )
      
    }
    
  }
  
  # load and process all SDM data extract results
  do.call(rbind, lapply(vchr_extract_paths, pull_sdm_results))
  
}

res_sdm_bias <- function (chr_file_path) {
  
  # find all current results folders that may contain bias plots
  vchr_possible_bias_paths <- file.path(
    chr_file_path,
    'Results',
    dir(file.path(chr_file_path, 'Results')) |>
      keep(str_detect, '\\w+_\\d{8}'),
    'plots'
  )
  
  # pull only existing bias plot paths
  vchr_bias_paths <- vchr_possible_bias_paths[file.exists(vchr_possible_bias_paths)]
  
  # helper function to load and process all text files
  pull_sdm_bias <- function (chr_bias_path) {
    
    dir(chr_bias_path, full.names=TRUE, recursive = TRUE) |>
      keep(str_detect, '\\.htm$') |>
      set_names(~ basename(.)) |>
      imap_dfr(~ {
        df <- rvest::read_html(.x) |> rvest::html_nodes('p') |> rvest::html_text()
        df['file_name'] <- .y
        df
      }) |> 
      t() |> 
      data.frame(row.names = NULL) |>
      transmute(
        metabias = X1,
        excess_sig_p = X2,
        file_name = X4
      ) |>
      separate_wider_delim(cols = 'metabias', delim = ', ', names = c('metabias_bias', 'metabias_z', 'metabias_df', 'metabias_p')) |>
      mutate(
        across(!file_name, ~str_remove(.x, '\\w{1,4}: ')),
        across(!file_name, as.numeric)
      ) |> 
      mutate(
        contrast = str_extract(file_name, '(?<=\\_)(.*?)(?=\\_)'),
        p_correction = str_extract(file_name, '(?<=z\\_)(.*?)(?=\\_)'),
        direction = ifelse(str_detect(file_name, 'neg'), 'neg', 'pos'),
        mni_coord = str_extract(file_name, '(?<=peak\\d{1,2}\\_)(.*?)(?=\\.htm)'),
        .before = metabias_bias
      ) |>
      separate_wider_delim(cols = mni_coord, delim = '_', names = c('mni_x', 'mni_y', 'mni_z')) |>
      mutate(across(starts_with('mni'), as.numeric)) |>
      # all tfce-corrected coordinates are dupes of uncorrected
      # tfce just filters out coordinates with tfce corrp > 0.95 
      filter(p_correction == 'uncorrected') |>
      select(-c(p_correction, file_name))
    
  }
  
  # load and process all SDM data bias results
  do.call(rbind, lapply(vchr_bias_paths, pull_sdm_bias))
  
}

res_sdm_all <- function (df_sdm_clusters, df_sdm_extracts, df_sdm_bias) {
  
  purrr::reduce(
    list(df_sdm_clusters, df_sdm_extracts, df_sdm_bias),
    dplyr::full_join,
    by = join_by(contrast, direction, mni_x, mni_y, mni_z)
  ) |>
    relocate(sdm_index, .after = direction) |>
    arrange(contrast, direction, sdm_index)
  
}
