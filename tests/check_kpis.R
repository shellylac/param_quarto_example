check_profile_kpis <- function(root = ".") {
  library(ggplot2)
  source(file.path(root, "R", "02_helpers.R"), local = TRUE, encoding = "UTF-8")
  data <- load_profile_data(file.path(root, "data"))
  keys <- c(
    "population",
    "first_nations",
    "aged_65_plus",
    "seifa_q1_q2",
    "ed_presentations"
  )

  for (year in range(data$demographics$year)) {
    state_demo <- dplyr::filter(
      data$demographics,
      hhs_name == profile_state,
      .data$year == .env$year
    )
    state_hosp <- dplyr::filter(
      data$hospitalisations,
      hhs_name == profile_state,
      .data$year == .env$year,
      sex == "Persons",
      age_group == "All ages"
    )
    estimates <- state_demo$estimate[match(keys, state_demo$indicator_category)]
    expected_state <- c(
      fmt_n(estimates[1]),
      fmt_pct(estimates[2:4]),
      fmt_n(state_hosp$count),
      fmt_n(estimates[5])
    )
    for (hhs in profile_hhs) {
      cards <- build_acute(data, hhs, year)$kpis
      local_demo <- dplyr::filter(
        data$demographics,
        hhs_name == hhs,
        .data$year == .env$year
      )
      local_hosp <- dplyr::filter(
        data$hospitalisations,
        hhs_name == hhs,
        .data$year == .env$year,
        sex == "Persons",
        age_group == "All ages"
      )
      estimates <- local_demo$estimate[match(
        keys,
        local_demo$indicator_category
      )]
      expected_local <- c(
        fmt_n(estimates[1]),
        fmt_pct(estimates[2:4]),
        fmt_n(local_hosp$count),
        fmt_n(estimates[5])
      )
      stopifnot(
        nrow(cards) == 6L,
        !anyNA(cards),
        all(nzchar(cards$label)),
        identical(cards$value, expected_local),
        identical(cards$qld_value, expected_state),
        all(cards$date == as.character(year))
      )
      html <- as.character(kpi_cards(cards))
      stopifnot(
        !grepl("Year:", html, fixed = TRUE),
        length(regmatches(
          html,
          gregexpr(
            paste0('<span class="kpi-date">(', year, ')</span>'),
            html,
            fixed = TRUE
          )
        )[[1]]) ==
          6L
      )
      for (class in c(
        "kpi-card",
        "kpi-value",
        "kpi-label",
        "kpi-date",
        "kpi-benchmark"
      )) {
        stopifnot(
          length(regmatches(
            html,
            gregexpr(paste0('class="', class, '"'), html, fixed = TRUE)
          )[[1]]) ==
            6L
        )
      }
      stopifnot(all(vapply(
        paste("Queensland:", expected_state),
        grepl,
        logical(1),
        x = html,
        fixed = TRUE
      )))
    }
  }
  invisible(TRUE)
}
