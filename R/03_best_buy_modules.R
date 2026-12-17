focus_definitions <- list(
  smoking = list(
    title = "Tobacco smoking",
    primary = "Daily smoking (20+)",
    context = "Daily smoking among adults aged 20 and over."
  ),
  alcohol = list(
    title = "Risky alcohol use",
    primary = "Risky alcohol use (20+)",
    context = "Adults 20+ exceeding 10 standard drinks per week or 4 on any day in the simulated measure."
  ),
  cancer = list(
    title = "Cancer incidence and survival",
    primary = "All-cancer incidence",
    secondary = "Five-year relative survival",
    context = "Incidence includes all simulated malignant cancers combined."
  ),
  immunisation = list(
    title = "Immunisation coverage",
    primary = "Fully immunised at age 2",
    secondary = "Influenza vaccination (65+)",
    context = "Proportion of the simulated cohort fully immunised by the age-two assessment."
  )
)

equity_chart <- function(data, y_title, overall) {
  equity_order <- c(
    paste("SEIFA", paste0("Q", 1:5)),
    "Major cities",
    "Inner regional",
    "Outer regional",
    "Remote",
    "Very remote",
    "First Nations",
    "Non-First Nations"
  )
  data <- data |>
    dplyr::mutate(
      group = dplyr::case_when(
        equity_dimension == "seifa_quintile" ~ paste("SEIFA", seifa_quintile),
        equity_dimension == "aria_category" ~ aria_category,
        TRUE ~ first_nations_status
      ),
      group = factor(group, rev(equity_order)),
      tip = metric_hover(dplyr::pick(dplyr::everything()), as.character(group))
    )
  ggplot(data, aes(estimate, group, colour = equity_dimension, text = tip)) +
    geom_vline(
      xintercept = overall,
      colour = palette_qh$grey,
      linewidth = .36,
      linetype = "22"
    ) +
    geom_segment(
      aes(x = lower_ci, xend = upper_ci, yend = group),
      linewidth = .63
    ) +
    geom_point(size = 1.85) +
    scale_colour_manual(
      values = c(
        aria_category = palette_qh$blue,
        seifa_quintile = palette_qh$teal,
        first_nations_status = palette_qh$purple
      )
    ) +
    scale_x_continuous(
      labels = scales::label_number(),
      expand = expansion(mult = .09)
    ) +
    labs(x = y_title, y = NULL) +
    chart_theme() +
    theme(legend.position = "none")
}

focus_kpis <- function(domain, rows, hhs, latest) {
  definition <- focus_definitions[[domain]]
  current <- dplyr::filter(rows, year == latest)
  card <- function(
    label,
    indicator = definition$primary,
    equity = "None",
    quintile = NULL,
    field = "estimate",
    format = fmt_pct,
    cohort = FALSE
  ) {
    selected <- dplyr::filter(
      current,
      indicator_category == indicator,
      equity_dimension == equity
    )
    if (!is.null(quintile)) {
      selected <- dplyr::filter(selected, seifa_quintile == quintile)
    }
    regions <- c(hhs, profile_state)
    if (
      any(
        vapply(
          regions,
          function(region) sum(selected$hhs_name == region),
          integer(1)
        ) !=
          1L
      )
    ) {
      stop(
        "Expected one local and one Queensland row for KPI: ",
        label,
        call. = FALSE
      )
    }
    selected <- selected[match(regions, selected$hhs_name), ]
    values <- if (field == "not_immunised") {
      selected$denominator - selected$count
    } else {
      selected[[field]]
    }
    dates <- if (cohort) selected$cohort_year else selected$year
    if (
      anyNA(values) ||
        any(!is.finite(values)) ||
        anyNA(dates) ||
        dates[1] != dates[2]
    ) {
      stop("Missing or mismatched values/dates for KPI: ", label, call. = FALSE)
    }
    tibble::tibble(
      label = label,
      value = format(values[1]),
      date = paste0(dates[1], if (cohort) " cohort" else ""),
      qld_value = format(values[2])
    )
  }
  switch(
    domain,
    smoking = dplyr::bind_rows(
      card("Daily smoking (20+)"),
      card(
        "Daily smoking (20+), SEIFA Q1",
        equity = "seifa_quintile",
        quintile = "Q1"
      ),
      card(
        "Daily smoking (20+), SEIFA Q5",
        equity = "seifa_quintile",
        quintile = "Q5"
      )
    ),
    alcohol = dplyr::bind_rows(
      card("Risky alcohol use (20+)"),
      card(
        "Risky alcohol use (20+), SEIFA Q1",
        equity = "seifa_quintile",
        quintile = "Q1"
      ),
      card(
        "Risky alcohol use (20+), SEIFA Q5",
        equity = "seifa_quintile",
        quintile = "Q5"
      )
    ),
    cancer = dplyr::bind_rows(
      card("New cancer cases", field = "count", format = fmt_n),
      card("Cancer incidence ASR per 100,000", format = fmt_n),
      card(
        "5-year relative survival",
        indicator = definition$secondary,
        cohort = TRUE
      )
    ),
    immunisation = dplyr::bind_rows(
      card("Fully immunised at age 2"),
      card("Influenza vaccination (65+)", indicator = definition$secondary),
      card(
        "Age 2: not fully immunised",
        field = "not_immunised",
        format = fmt_n
      )
    ),
    stop("Unknown Best Buys domain: ", domain, call. = FALSE)
  )
}

focus_module <- function(domain, datasets, hhs, latest) {
  definition <- focus_definitions[[domain]]
  rows <- datasets[[paste0("best_buys_", domain)]] |>
    dplyr::filter(hhs_name %in% c(hhs, profile_state))
  overall <- dplyr::filter(rows, equity_dimension == "None")
  primary <- dplyr::filter(overall, indicator_category == definition$primary)
  local <- dplyr::filter(primary, hhs_name == hhs)
  now <- dplyr::filter(local, year == latest)
  qld <- dplyr::filter(primary, hhs_name == profile_state, year == latest)
  equity <- dplyr::filter(
    rows,
    hhs_name == hhs,
    year == latest,
    indicator_category == definition$primary,
    equity_dimension != "None"
  )
  unit_title <- function(x) if (x == "%") "Percent" else "ASR per 100,000"
  series <- function(data, unit) {
    trend_chart(
      data,
      "hhs_name",
      c(hhs, profile_state),
      unit_title(unit),
      style = TRUE
    )
  }
  paired <- function(local_row, state_row) {
    paste0(
      fmt_metric(local_row$estimate, local_row$unit),
      " (Queensland: ",
      fmt_metric(state_row$estimate, state_row$unit),
      ")"
    )
  }
  quintiles <- dplyr::filter(equity, equity_dimension == "seifa_quintile")
  q1 <- quintiles$estimate[match("Q1", quintiles$seifa_quintile)]
  q5 <- quintiles$estimate[match("Q5", quintiles$seifa_quintile)]
  insight <- paste0(
    "The HHS estimate ",
    change_text(local),
    ". In ",
    latest,
    ", SEIFA Q1 was ",
    fmt_metric(q1, now$unit),
    " versus ",
    fmt_metric(q5, now$unit),
    " in Q5."
  )
  companion <- NULL
  secondary_panel <- NULL
  if (!is.null(definition$secondary)) {
    secondary <- dplyr::filter(
      overall,
      indicator_category == definition$secondary
    )
    latest_secondary <- dplyr::filter(secondary, year == latest)
    hhs_secondary <- dplyr::filter(latest_secondary, hhs_name == hhs)
    state_secondary <- dplyr::filter(
      latest_secondary,
      hhs_name == profile_state
    )
    year_label <- if (domain == "cancer") {
      paste0(hhs_secondary$cohort_year, " diagnosis cohort")
    } else {
      latest
    }
    companion <- paste0(
      definition$secondary,
      " · ",
      year_label,
      ": ",
      paired(hhs_secondary, state_secondary),
      "."
    )
    if (domain == "cancer") {
      secondary$year <- secondary$cohort_year
    }
    secondary_panel <- chart_panel(
      paste0(
        definition$secondary,
        if (domain == "cancer") " · diagnosis year" else " · trend"
      ),
      paste(definition$secondary, "for the HHS and Queensland."),
      series(secondary, hhs_secondary$unit)
    )
  }
  list(
    domain = domain,
    title = definition$title,
    headline = paste0(
      definition$primary,
      " · ",
      latest,
      ": ",
      paired(now, qld)
    ),
    insight = insight,
    context = definition$context,
    companion = companion,
    secondary = secondary_panel,
    kpis = focus_kpis(domain, rows, hhs, latest),
    trend = chart_panel(
      "HHS trend and Queensland benchmark",
      "Annual estimates for the HHS and Queensland.",
      series(primary, now$unit)
    ),
    equity = chart_panel(
      paste("Equity profile ·", latest),
      "HHS estimates and 95% intervals by SEIFA, remoteness and First Nations status. The dashed line is the overall HHS estimate.",
      equity_chart(equity, unit_title(now$unit), now$estimate)
    )
  )
}

build_focus_html <- function(modules) {
  tag <- htmltools::tags
  htmltools::tagList(purrr::imap(modules, function(module, i) {
    htmltools::div(
      class = paste("focus-section", c("sage", "sand")[i]),
      tag$h3(module$title),
      tag$p(class = "narrative", tag$strong(module$headline)),
      tag$p(module$context, module$insight, sep = " "),
      htmltools::div(
        class = "chart-grid",
        chart_output(module$trend, 330),
        chart_output(module$equity, 330)
      ),
      tag$p(
        class = "equity-key",
        "Dashed line: overall HHS estimate. Only simulated groups with data are shown."
      ),
      if (!is.null(module$secondary)) {
        htmltools::div(
          class = "companion",
          tag$p(module$companion),
          chart_output(module$secondary, 290)
        )
      },
      kpi_cards(module$kpis)
    )
  }))
}

focus_tuples <- function(modules, prefix = "focus") {
  purrr::imap_chr(modules, function(module, i) {
    typ_tuple(
      typ_str(module$title),
      typ_str(module$headline),
      typ_str(module$insight),
      typ_str(
        if (is.null(module$companion)) module$context else module$companion
      ),
      print_chart(module$trend, paste0(prefix, "-", i, "-trend"), 98, 43),
      print_chart(module$equity, paste0(prefix, "-", i, "-equity"), 74, 43),
      typ_tuple(kpi_tuples(module$kpis))
    )
  })
}

build_focus_print <- function(modules) {
  sections <- focus_tuples(modules)
  # The # focus-page refers the output/content of this function to be
  # styled by the focus-page function defined in the `print_a4.typ` file
  typ_block(paste0("#focus-page(", typ_tuple(sections), ")"))
}
