# Install packages
if (!require("pacman", quietly = TRUE)) {
  utils::install.packages("pacman")
}

pacman::p_load(
  here,
  quarto,
  knitr,
  rmarkdown,
  dplyr,
  tidyr,
  purrr,
  tibble,
  withr,
  ggplot2,
  scales,
  plotly,
  htmltools,
  jsonlite,
  pdftools
)

# Set paths
pdf_output_dir <- here("reports", "PDF")
html_output_dir <- here("reports", "HTML")

# Initial data construction (for synthetic data)
# Does not need regeneration subsquently
# source(here("R", "01_generate_data.R"))

# Set the config that defines the HHSs and their chosen best-buys
hhs_config <- tibble::tribble(
  ~hhs_name     , ~best_buys             ,
  "Metro North" , c("cancer", "smoking") #,
  #"Metro South" , c("alcohol", "immunisation") ,
  #"Gold Coast"     , c("smoking", "alcohol")      ,
  #"Sunshine Coast" , c("immunisation", "cancer")
)

# Source functions ----
source("R/02_helpers.R", local = TRUE, encoding = "UTF-8")

# Function to render all the reports from the config ----
render_reports <- function(
  config,
  output_dir,
  format,
  extension
) {
  purrr::walk2(
    config$hhs_name,
    config$best_buys,
    function(hhs_name, best_buys) {
      slug <- gsub("[^a-z0-9]+", "-", tolower(hhs_name))
      filename <- paste0(slug, "-health-wellbeing-profile.", extension)
      message("Rendering ", hhs_name, " [", format, "]")
      quarto::quarto_render(
        input = "report_template.qmd",
        output_format = format,
        output_file = filename,
        execute_params = list(
          hhs_name = hhs_name,
          best_buys = as.list(best_buys)
        ),
        as_job = FALSE
      )
      move_rendered_report(filename, output_dir)
    }
  )
  invisible(output_dir)
}


# Render the pdf reports
render_reports(
  config = hhs_config,
  output_dir = pdf_output_dir,
  format = "typst",
  extension = "pdf"
)
# Render the html report
render_reports(
  config = hhs_config,
  output_dir = html_output_dir,
  format = "html",
  extension = "html"
)
