# _targets.R
# Pipeline specification. See https://books.ropensci.org/targets/.
#
# Maintained by Bryn Evohr <bevohr@mgh.harvard.edu>.
# Last Modified: 2024-09-27

#### Load Packages and Scripts ####

library(targets)
library(camrprojects)

source('R/R00-CovidenceData.R')
source('R/R01-BrainCoordinates.R')

#### Set Options ####

chr_file_path <- config::get('input-root')$dropbox

tar_option_set(
  packages = c('tidyr', 'dplyr', 'stringr', 'readr', 'lubridate', 'readxl', 'camrprojects')
)

#### Build Pipeline ####

list(
  tar_target(
    df_covidence_info,
    func_cov_data(chr_file_path)
  ),
  tar_target(
    df_coord_info,
    func_brain_coord(chr_file_path)
  )
)
