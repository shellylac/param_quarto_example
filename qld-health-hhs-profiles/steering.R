# Positron R console: source("qld-health-hhs-profiles/steering.R")
# To load the API without rendering, first set options(qh.profiles.autorun = FALSE).
profile_project_root <- local({
  source_paths <- lapply(sys.frames(), function(frame) frame$ofile)
  paths <- Filter(
    function(path) {
      is.character(path) && length(path) == 1L && basename(path) == "steering.R"
    },
    source_paths
  )
  normalizePath(
    if (length(paths)) dirname(tail(paths, 1)[[1]]) else ".",
    winslash = "/"
  )
})

profile_dependencies <- c(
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
  "ragg",
  "pdftools"
)

ensure_profile_packages <- function(install_missing = TRUE) {
  missing <- function() {
    profile_dependencies[
      !vapply(
        profile_dependencies,
        requireNamespace,
        quietly = TRUE,
        FUN.VALUE = logical(1)
      )
    ]
  }
  needed <- missing()
  if (length(needed) && install_missing) {
    utils::install.packages(needed)
  }
  if (length(missing())) {
    stop(
      "Missing R packages: ",
      paste(missing(), collapse = ", "),
      call. = FALSE
    )
  }
  invisible(NULL)
}

bundled_quarto_path <- function() {
  system_roots <- unname(Sys.getenv(c("ProgramFiles", "ProgramW6432")))
  local_root <- Sys.getenv("LOCALAPPDATA")
  roots <- c(
    file.path(system_roots[nzchar(system_roots)], "Positron"),
    if (nzchar(local_root)) file.path(local_root, "Programs", "Positron"),
    "/usr/lib/positron",
    "/opt/Positron"
  )
  candidates <- c(
    file.path(roots, "resources", "app", "quarto", "bin", "quarto.exe"),
    file.path(roots, "resources", "app", "quarto", "bin", "quarto"),
    "/Applications/Positron.app/Contents/Resources/app/quarto/bin/quarto"
  )
  found <- candidates[file.exists(candidates)]
  if (length(found)) normalizePath(found[[1]], winslash = "/") else NULL
}

profile_config <- function() {
  tibble::tribble(
    ~hhs_name        , ~best_buys                   ,
    "Metro North"    , c("cancer", "smoking")       ,
    "Metro South"    , c("alcohol", "immunisation") ,
    "Gold Coast"     , c("smoking", "alcohol")      ,
    "Sunshine Coast" , c("immunisation", "cancer")
  )
}

check_profile_pdf <- function(path, hhs_name) {
  size <- pdftools::pdf_pagesize(path)
  a4 <- c(210, 297) * 72 / 25.4
  if (
    nrow(size) != 4L ||
      any(abs(size$width - a4[1]) > 1 | abs(size$height - a4[2]) > 1)
  ) {
    stop(
      "Expected exactly four A4 portrait pages: ",
      basename(path),
      call. = FALSE
    )
  }
  # Catch a displaced section or a blank page, not just the overall page count.
  pages <- pdftools::pdf_text(path)
  section <- c(
    paste(hhs_name, "Hospital and Health Service"),
    "Acute care and hospitalisations",
    "Best Buys focus areas",
    "Technical notes and governance"
  )
  if (
    !all(mapply(
      function(x, y) grepl(x, gsub("[[:space:]]+", " ", y), fixed = TRUE),
      section,
      pages
    ))
  ) {
    stop("Unexpected booklet section order: ", basename(path), call. = FALSE)
  }
  invisible(path)
}

render_profiles <- function(
  hhs = NULL,
  config = NULL,
  report_date = Sys.Date(),
  install_missing = TRUE,
  regenerate = FALSE,
  quiet = FALSE,
  staging_parent = NULL,
  root = profile_project_root
) {
  ensure_profile_packages(install_missing)
  if (is.null(quarto::quarto_path()) && !nzchar(Sys.getenv("QUARTO_PATH"))) {
    bundled <- bundled_quarto_path()
    if (!is.null(bundled)) withr::local_envvar(c(QUARTO_PATH = bundled))
  }
  if (!quarto::quarto_available("1.8")) {
    stop(
      "Quarto CLI 1.8 or later is required. Add it to PATH or set QUARTO_PATH to its executable.",
      call. = FALSE
    )
  }
  if (is.null(config)) {
    config <- profile_config()
  }
  if (
    !all(c("hhs_name", "best_buys") %in% names(config)) ||
      !is.list(config$best_buys) ||
      !nrow(config) ||
      anyDuplicated(config$hhs_name)
  ) {
    stop(
      "config must have unique hhs_name rows and a best_buys list column.",
      call. = FALSE
    )
  }
  if (!is.null(hhs)) {
    if (!all(hhs %in% config$hhs_name)) {
      stop("Unknown HHS in hhs selection.", call. = FALSE)
    }
    config <- dplyr::filter(config, hhs_name %in% hhs)
  }
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  source(
    file.path(root, "R", "01_generate_data.R"),
    local = TRUE,
    encoding = "UTF-8"
  )
  source(file.path(root, "R", "02_helpers.R"), local = TRUE, encoding = "UTF-8")
  rows <- dplyr::select(config, hhs_name, best_buys)
  purrr::pwalk(rows, validate_selection)
  data_dir <- file.path(root, "data")
  paths <- file.path(data_dir, paste0(profile_files, ".rds"))
  if (regenerate || !all(file.exists(paths))) {
    generate_profile_data(data_dir)
  }
  report_date <- as.Date(report_date)
  stopifnot(length(report_date) == 1L, !is.na(report_date))

  # A private project copy keeps Quarto metadata, images and intermediates out of
  # the workspace. The CLI child process uses the same R and libraries as Positron.
  if (is.null(staging_parent)) {
    staging_parent <- Sys.getenv(
      if (.Platform$OS.type == "windows") "TEMP" else "TMPDIR"
    )
    if (!nzchar(staging_parent) || !dir.exists(staging_parent)) {
      staging_parent <- tempdir()
    }
  }
  stage <- tempfile(
    "hhs-profiles-",
    tmpdir = normalizePath(staging_parent, mustWork = TRUE)
  )
  if (!dir.create(stage)) {
    stop("Cannot create a Quarto staging directory.", call. = FALSE)
  }
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  source_items <- file.path(
    root,
    c("_quarto.yml", "report_template.qmd", "R", "styles", "data")
  )
  if (!all(file.copy(source_items, stage, recursive = TRUE))) {
    stop("Could not stage the Quarto project.", call. = FALSE)
  }
  withr::local_envvar(c(
    QUARTO_R = R.home("bin"),
    R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)
  ))

  purrr::pwalk(rows, function(hhs_name, best_buys) {
    domains <- validate_selection(hhs_name, best_buys)
    slug <- gsub(" +", "-", tolower(hhs_name))
    for (format in c("html", "typst")) {
      is_html <- identical(format, "html")
      folder <- if (is_html) "HTML" else "PDF"
      filename <- paste0(
        slug,
        "-health-wellbeing-profile.",
        if (is_html) "html" else "pdf"
      )
      output_dir <- file.path(root, "reports", folder)
      dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
      message(
        "Rendering ",
        hhs_name,
        " [",
        folder,
        "] — ",
        paste(domains, collapse = " + ")
      )
      quarto::quarto_render(
        input = file.path(stage, "report_template.qmd"),
        output_format = format,
        output_file = filename,
        execute_params = list(
          hhs_name = hhs_name,
          best_buys = as.list(domains),
          report_date = format(report_date, "%Y-%m-%d")
        ),
        quiet = quiet,
        as_job = FALSE
      )
      built <- file.path(stage, filename)
      if (!file.exists(built)) {
        stop("Quarto did not create ", filename, call. = FALSE)
      }
      if (!is_html) {
        check_profile_pdf(built, hhs_name)
      }
      if (
        !file.copy(built, file.path(output_dir, filename), overwrite = TRUE)
      ) {
        stop("Could not write report: ", filename, call. = FALSE)
      }
    }
  })
  invisible(file.path(root, "reports"))
}

if (isTRUE(getOption("qh.profiles.autorun", TRUE))) {
  render_profiles()
}
