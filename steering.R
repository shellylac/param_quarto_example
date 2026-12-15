# From the repository root, source this file, then call prepare_profiles()
# and either render_html_profiles() or render_pdf_profiles().

profile_config <- function() {
  tibble::tribble(
    ~hhs_name        , ~best_buys                   ,
    "Metro North"    , c("cancer", "smoking")       ,
    "Metro South"    , c("alcohol", "immunisation") ,
    "Gold Coast"     , c("smoking", "alcohol")      ,
    "Sunshine Coast" , c("immunisation", "cancer")
  )
}

prepare_profiles <- function(root = ".", regenerate = FALSE) {
  if (!requireNamespace("pacman", quietly = TRUE)) {
    utils::install.packages("pacman")
  }
  pacman::p_load(
    "quarto",
    "knitr",
    "rmarkdown",
    "dplyr",
    "tidyr",
    "purrr",
    "tibble",
    "withr",
    "ggplot2",
    "scales",
    "plotly",
    "htmltools",
    "jsonlite",
    "pdftools"
  )
  if (!quarto::quarto_available("1.8")) {
    stop(
      "Quarto CLI 1.8 or later is required. Add it to PATH or set QUARTO_PATH to its executable.",
      call. = FALSE
    )
  }

  source(
    file.path(root, "R", "01_generate_data.R"),
    local = TRUE,
    encoding = "UTF-8"
  )
  data_dir <- file.path(root, "data")
  paths <- file.path(data_dir, paste0(profile_files, ".rds"))
  if (regenerate || !all(file.exists(paths))) {
    generate_profile_data(data_dir)
  }
  invisible(data_dir)
}

render_html_profiles <- function(config = profile_config(), root = ".") {
  render_profile_format(config, root, "html", "HTML", "html")
}

render_pdf_profiles <- function(config = profile_config(), root = ".") {
  render_profile_format(config, root, "typst", "PDF", "pdf")
}

render_profiles <- function(config = profile_config(), root = ".") {
  render_html_profiles(config, root)
  render_pdf_profiles(config, root)
  invisible(file.path(root, "reports"))
}

render_profile_format <- function(config, root, format, folder, extension) {
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  stage <- stage_profile_project(root)
  output_dir <- file.path(root, "reports", folder)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  withr::local_dir(stage)
  withr::local_envvar(c(
    QUARTO_R = R.home("bin"),
    R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)
  ))

  purrr::walk2(
    config$hhs_name,
    config$best_buys,
    function(hhs_name, best_buys) {
      slug <- gsub("[^a-z0-9]+", "-", tolower(hhs_name))
      filename <- paste0(slug, "-health-wellbeing-profile.", extension)
      message("Rendering ", hhs_name, " [", folder, "]")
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
      if (
        !file.copy(filename, file.path(output_dir, filename), overwrite = TRUE)
      ) {
        stop("Could not publish report: ", filename, call. = FALSE)
      }
    }
  )
  invisible(output_dir)
}

# Keep Quarto's temporary files out of the report and project folders.
stage_profile_project <- function(root, .local_envir = parent.frame()) {
  staging_parent <- Sys.getenv(
    if (.Platform$OS.type == "windows") "TEMP" else "TMPDIR"
  )
  if (!dir.exists(staging_parent)) {
    staging_parent <- tempdir()
  }
  stage <- withr::local_tempdir(
    pattern = "hhs-profiles-",
    tmpdir = normalizePath(staging_parent, winslash = "/", mustWork = TRUE),
    .local_envir = .local_envir
  )
  source_items <- file.path(
    root,
    c("_quarto.yml", "report_template.qmd", "R", "styles", "data")
  )
  if (!all(file.copy(source_items, stage, recursive = TRUE))) {
    stop("Could not stage the Quarto project.", call. = FALSE)
  }
  stage
}
