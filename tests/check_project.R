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

validate_selection <- function(hhs_name, best_buys) {
  domains <- unlist(best_buys, use.names = FALSE)
  if (
    !is.character(hhs_name) ||
      length(hhs_name) != 1L ||
      !hhs_name %in% hhs_config
  ) {
    stop("Choose one HHS: ", paste(hhs_config, collapse = ", "), call. = FALSE)
  }
  if (
    !is.character(domains) ||
      length(domains) != 2L ||
      anyDuplicated(domains) ||
      !all(domains %in% profile_domains)
  ) {
    stop(
      "Choose two distinct Best Buy domains: ",
      paste(profile_domains, collapse = ", "),
      call. = FALSE
    )
  }
  domains
}


check_profile_config <- function(config, root = ".") {
  stopifnot(
    is.data.frame(config),
    all(c("hhs_name", "best_buys") %in% names(config)),
    nrow(config) > 0L,
    is.character(config$hhs_name),
    !anyDuplicated(config$hhs_name),
    is.list(config$best_buys)
  )
  source(
    file.path(root, "R", "01_generate_data.R"),
    local = TRUE,
    encoding = "UTF-8"
  )
  source(file.path(root, "R", "02_helpers.R"), local = TRUE, encoding = "UTF-8")
  purrr::walk2(config$hhs_name, config$best_buys, validate_selection)
  invisible(TRUE)
}

check_profile_project <- function(root = ".") {
  source(file.path(root, "steering.R"), local = TRUE, encoding = "UTF-8")
  config <- profile_config()
  check_profile_config(config, root)
  source(
    file.path(root, "R", "01_generate_data.R"),
    local = TRUE,
    encoding = "UTF-8"
  )
  source(file.path(root, "R", "02_helpers.R"), local = TRUE, encoding = "UTF-8")
  source(
    file.path(root, "R", "03_best_buy_modules.R"),
    local = TRUE,
    encoding = "UTF-8"
  )
  data <- load_profile_data(file.path(root, "data"))
  required_columns <- c(
    "hhs_name",
    "year",
    "sex",
    "age_group",
    "seifa_quintile",
    "aria_category",
    "first_nations_status",
    "indicator_category",
    "count",
    "estimate",
    "asr_per_100k",
    "lower_ci",
    "upper_ci"
  )
  stopifnot(length(data) == 8L, sum(standard_2001$standard_n) == 19413240)
  for (name in names(data)) {
    frame <- data[[name]]
    stopifnot(
      all(required_columns %in% names(frame)),
      setequal(frame$hhs_name, c(profile_hhs, profile_state)),
      all(frame$count >= 0),
      setequal(
        frame$year,
        if (name == "hosp_causes") max(profile_years) else profile_years
      )
    )
    has_ci <- !is.na(frame$lower_ci)
    stopifnot(
      all(frame$lower_ci[has_ci] <= frame$estimate[has_ci] + 1e-8),
      all(frame$upper_ci[has_ci] >= frame$estimate[has_ci] - 1e-8)
    )
  }

  annual_admissions <- data$hospitalisations |>
    dplyr::filter(
      year == max(profile_years),
      sex == "Persons",
      age_group == "All ages"
    ) |>
    dplyr::select(hhs_name, total = count)
  chapter_counts <- data$hosp_causes |>
    dplyr::summarise(chapters = sum(count), .by = hhs_name) |>
    dplyr::inner_join(annual_admissions, by = "hhs_name")
  stopifnot(
    nrow(chapter_counts) == 5L,
    all(chapter_counts$chapters == chapter_counts$total),
    sum(annual_admissions$total[annual_admissions$hhs_name %in% profile_hhs]) <
      annual_admissions$total[annual_admissions$hhs_name == profile_state]
  )
  grouped_pph <- data$pph |>
    dplyr::filter(equity_dimension == "None") |>
    dplyr::summarise(
      total = count[indicator_category == "Total"],
      parts = sum(count[indicator_category != "Total"]),
      .by = c(hhs_name, year)
    )
  stopifnot(all(grouped_pph$total == grouped_pph$parts))
  total_pph <- dplyr::filter(
    data$pph,
    equity_dimension == "None",
    indicator_category == "Total"
  )
  stopifnot(
    all(total_pph$contrast_se[total_pph$hhs_name != profile_state] > 0),
    all(is.na(total_pph$contrast_se[total_pph$hhs_name == profile_state]))
  )
  adults_smoking <- dplyr::filter(
    data$best_buys_smoking,
    equity_dimension == "None"
  ) |>
    dplyr::summarise(
      start = estimate[year == min(profile_years)],
      end = estimate[year == max(profile_years)],
      .by = hhs_name
    )
  stopifnot(all(adults_smoking$end < adults_smoking$start))
  invalid <- tryCatch(
    validate_selection("Metro North", c("cancer", "cancer")),
    error = identity
  )
  stopifnot(inherits(invalid, "error"))

  purrr::pwalk(config, function(hhs_name, best_buys) {
    slug <- gsub(" +", "-", tolower(hhs_name))
    stem <- paste0(slug, "-health-wellbeing-profile")
    html <- paste(
      readLines(
        file.path(root, "reports", "HTML", paste0(stem, ".html")),
        warn = FALSE
      ),
      collapse = "\n"
    )
    pdf <- file.path(root, "reports", "PDF", paste0(stem, ".pdf"))
    check_profile_pdf(pdf, hhs_name)
    pages <- pdftools::pdf_text(pdf)
    domain_titles <- vapply(
      focus_definitions[best_buys],
      `[[`,
      character(1),
      "title"
    )
    trailing <- if (any(best_buys == "cancer")) "diagnosis cohort" else NULL
    stops <- c(domain_titles, trailing)
    stopifnot(
      grepl(paste(hhs_name, "Hospital and Health Service"), html, fixed = TRUE),
      grepl('id="TOC"', html, fixed = TRUE),
      grepl("95% CI:", html, fixed = TRUE),
      !grepl('profile.html.pdf"', html, fixed = TRUE),
      length(regmatches(
        html,
        gregexpr('class="plotly html-widget', html, fixed = TRUE)
      )[[1]]) >=
        10L,
      all(vapply(stops, grepl, logical(1), x = pages[3], fixed = TRUE)),
      all(vapply(domain_titles, grepl, logical(1), x = html, fixed = TRUE))
    )
  })
  invisible(TRUE)
}
