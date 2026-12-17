check_best_buy_kpis <- function(root = ".") {
  library(ggplot2)
  source(file.path(root, "R", "02_helpers.R"), local = TRUE, encoding = "UTF-8")
  source(
    file.path(root, "R", "03_best_buy_modules.R"),
    local = TRUE,
    encoding = "UTF-8"
  )
  data <- load_profile_data(file.path(root, "data"))

  for (domain in profile_domains) {
    rows <- data[[paste0("best_buys_", domain)]]
    for (year in range(rows$year)) {
      for (hhs in profile_hhs) {
        cards <- focus_kpis(domain, rows, hhs, year)
        stopifnot(
          nrow(cards) == 3L,
          !anyNA(cards),
          all(nzchar(as.matrix(cards)))
        )
        for (region in c(hhs, profile_state)) {
          current <- dplyr::filter(
            rows,
            hhs_name == region,
            .data$year == .env$year
          )
          primary <- dplyr::filter(
            current,
            indicator_category == focus_definitions[[domain]]$primary
          )
          overall <- dplyr::filter(primary, equity_dimension == "None")
          if (domain %in% c("smoking", "alcohol")) {
            quintiles <- dplyr::filter(
              primary,
              equity_dimension == "seifa_quintile"
            )
            expected <- fmt_pct(c(
              overall$estimate,
              quintiles$estimate[match(c("Q1", "Q5"), quintiles$seifa_quintile)]
            ))
          } else {
            secondary <- dplyr::filter(
              current,
              equity_dimension == "None",
              indicator_category == focus_definitions[[domain]]$secondary
            )
            expected <- if (domain == "cancer") {
              c(
                fmt_n(overall$count),
                fmt_n(overall$estimate),
                fmt_pct(secondary$estimate)
              )
            } else {
              c(
                fmt_pct(overall$estimate),
                fmt_pct(secondary$estimate),
                fmt_n(overall$denominator - overall$count)
              )
            }
          }
          stopifnot(identical(
            cards[[if (region == hhs) "value" else "qld_value"]],
            expected
          ))
        }
        expected_dates <- rep(as.character(year), 3)
        if (domain == "cancer") {
          expected_dates[3] <- paste(year - 5L, "cohort")
        }
        stopifnot(
          identical(cards$date, expected_dates),
          length(kpi_tuples(cards)) == 3L
        )
        html <- as.character(kpi_cards(cards))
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
              3L
          )
        }
      }
    }
    module <- focus_module(domain, data, profile_hhs[1], max(rows$year))
    html <- build_focus_html(list(module))
    children <- html[[1]][[1]]$children
    stopifnot(identical(children[[length(children)]]$attribs$class, "kpi-grid"))
  }

  rows <- data$best_buys_cancer
  expect_error <- function(rows, pattern) {
    error <- tryCatch(
      focus_kpis("cancer", rows, profile_hhs[1], max(rows$year)),
      error = identity
    )
    stopifnot(
      inherits(error, "error"),
      grepl(pattern, conditionMessage(error), fixed = TRUE)
    )
  }
  expect_error(
    dplyr::filter(rows, hhs_name != profile_state),
    "Expected one local"
  )
  expect_error(dplyr::bind_rows(rows, rows), "Expected one local")
  rows$count[rows$hhs_name == profile_state] <- NA_integer_
  expect_error(rows, "Missing or mismatched")
  rows <- data$best_buys_cancer
  rows$cohort_year[rows$hhs_name == profile_state] <- rows$cohort_year[
    rows$hhs_name == profile_state
  ] -
    1L
  expect_error(rows, "Missing or mismatched")
  invisible(TRUE)
}
