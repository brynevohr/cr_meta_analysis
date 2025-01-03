# R05-PRISMA.R
# Script to generate PRISMA diagram.
#
# Maintained by Bryn Evohr <bevohr@mgh.harvard.edu>.
# Last Modified: 2024-12-19

# https://cran.r-project.org/web/packages/PRISMA2020/PRISMA2020.pdf 
# interactive Shiny app: https://estech.shinyapps.io/prisma_flowdiagram/ 

targets::tar_load_globals()
library(PRISMA2020)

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
