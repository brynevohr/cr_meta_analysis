# _targets.R
# Pipeline specification. See https://books.ropensci.org/targets/.
#
# Maintained by Bryn Evohr <bevohr@mgh.harvard.edu>.
# Last Modified: 2025-01-28

#### Load Packages and Scripts ####

library(targets)

source('R/R00-ExtractRaw.R')
source('R/R01-CovidenceData.R')
source('R/R03-BrainCoordinates.R')
source('R/R05-ResultsSDM.R')

#### Set Options ####

chr_file_path <- config::get('input-root')$dropbox

tar_option_set(
  packages = c('tidyr', 'dplyr', 'stringr', 'readr', 'purrr', 'lubridate', 'readxl', 'camrprojects')
)

#### Build Pipeline ####

list(
  
  ##### Extract Raw Data #####
  tar_target(
    df_covidence_raw,
    ext_covidence(chr_file_path)
  ),
  tar_target(
    df_effects_raw,
    ext_effect_size(chr_file_path)
  ),
  tar_target(
    df_software_raw,
    ext_software(chr_file_path)
  ),
  tar_target(
    df_coord_raw,
    ext_brain_coord(chr_file_path)
  ),
  
  ##### Process Data #####
  tar_target(
    df_covidence_info,
    proc_cov_data(df_covidence_raw)
  ),
  tar_target(
    df_coord_info,
    proc_brain_coord(df_coord_raw, df_software_raw)
  ),
  
  ##### Organize Results #####
  tar_target(
    df_fsl_clusters,
    res_fsl_clusters(chr_file_path)
  ),
  tar_target(
    df_sdm_clusters,
    res_sdm_clusters(chr_file_path)
  ),
  tar_target(
    df_sdm_extracts,
    res_sdm_extracts(chr_file_path)
  ),
  tar_target(
    df_sdm_bias,
    res_sdm_bias(chr_file_path)
  ),
  tar_target(
    df_sdm_results,
    res_sdm_all(df_sdm_clusters, df_sdm_extracts, df_sdm_bias)
  )
  
)
