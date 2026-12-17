# Profile constants ----
profile_hhs <- c("Metro North", "Metro South", "Gold Coast", "Sunshine Coast")
profile_state <- "Queensland"
profile_years <- 2006:2025
profile_domains <- c("smoking", "alcohol", "cancer", "immunisation")
profile_files <- c(
  "demographics",
  "hospitalisations",
  "hosp_causes",
  "pph",
  paste0("best_buys_", profile_domains)
)
profile_age_groups <- c("0–14", "15–29", "30–44", "45–59", "60–74", "75+")
profile_pph <- c("Total", "Acute", "Chronic", "Vaccine-preventable")

# CSS colours
palette_qh <- list(
  navy = "#18354D",
  teal = "#00746F",
  blue = "#286B9D",
  purple = "#804B88",
  amber = "#9D4B13",
  grey = "#586B77",
  slate = "#EAF1F7",
  sage = "#E6F2EB",
  sand = "#FAF0DE"
)

series_colours <- unlist(
  palette_qh[c("navy", "teal", "purple", "amber", "blue", "grey")],
  use.names = FALSE
)

# Function to read in the data ----
load_profile_data <- function(data_dir = "data") {
  paths <- stats::setNames(
    file.path(data_dir, paste0(profile_files, ".rds")),
    profile_files
  )
  if (!all(file.exists(paths))) {
    stop(
      "Missing profile datasets. Source steering.R and run prepare_profiles() to generate them.",
      call. = FALSE
    )
  }
  purrr::map(paths, readRDS)
}

# Utility functions ----
fmt_n <- function(x, accuracy = 1) {
  scales::number(x, accuracy = accuracy, big.mark = ",")
}

fmt_pct <- function(x) paste0(fmt_n(x, .1), "%")

fmt_metric <- function(value, unit) {
  if (unit == "%") {
    fmt_pct(value)
  } else if (unit == "count") {
    fmt_n(value)
  } else {
    paste(fmt_n(value), unit)
  }
}

# Raw Typst receives escaped strings, not executable parameter values.
# Plots are rendered by the same wrapper as HTML,
# but at their physical print dimensions.
typ_str <- function(x) {
  as.character(jsonlite::toJSON(unname(x), auto_unbox = TRUE))
}
typ_tuple <- function(...) paste0("(", paste(c(...), collapse = ", "), ",)")
typ_block <- function(code) {
  knitr::asis_output(paste0("\n\n```{=typst}\n", code, "\n```\n\n"))
}

change_text <- function(data) {
  data <- dplyr::arrange(data, year)
  first <- dplyr::first(data$estimate)
  last <- dplyr::last(data$estimate)
  years <- paste(range(data$year), collapse = "–")
  delta <- if (data$unit[1] == "%") last - first else 100 * (last / first - 1)
  if (abs(delta) < .05) {
    return(paste("was broadly unchanged in", years))
  }
  paste(
    if (delta > 0) "rose" else "fell",
    "by",
    if (data$unit[1] == "%") {
      paste(fmt_n(abs(delta), .1), "percentage points")
    } else {
      fmt_pct(abs(delta))
    },
    "in",
    years
  )
}

benchmark_text <- function(hhs, state) {
  delta <- hhs$estimate - state$estimate
  spread <- stats::qnorm(.975) * hhs$contrast_se
  if (delta - spread > 0) {
    "significantly above Queensland"
  } else if (delta + spread < 0) {
    "significantly below Queensland"
  } else {
    "not statistically distinguishable from Queensland"
  }
}

metric_hover <- function(data, detail = rep("", nrow(data))) {
  val <- mapply(fmt_metric, data$estimate, data$unit, USE.NAMES = FALSE)
  ci <- ifelse(
    is.na(data$lower_ci),
    "Not estimated",
    paste0(
      fmt_n(data$lower_ci, .1),
      "–",
      fmt_n(data$upper_ci, .1),
      ifelse(data$unit == "%", "%", " per 100,000")
    )
  )
  measure <- ifelse(
    data$unit == "count",
    "Count",
    ifelse(data$unit == "%", "Estimate", "Rate")
  )
  paste0(
    "<b>",
    data$hhs_name,
    "</b><br>Year: ",
    data$year,
    ifelse(detail == "", "", paste0("<br>", detail)),
    "<br>",
    measure,
    ": ",
    val,
    "<br>95% CI: ",
    ci
  )
}

# Function to build the base data for the acute/hosp section ----
build_acute <- function(data, hhs, latest) {
  demo_latest <- dplyr::filter(
    data$demographics,
    hhs_name %in% c(hhs, profile_state),
    year == latest
  )
  local_hosp <- dplyr::filter(data$hospitalisations, hhs_name == hhs)
  all_persons <- dplyr::filter(
    data$hospitalisations,
    sex == "Persons",
    age_group == "All ages"
  )
  sex_series <- dplyr::filter(local_hosp, age_group == "All ages")
  age_series <- dplyr::filter(local_hosp, age_group != "All ages")
  hosp_latest <- dplyr::filter(
    all_persons,
    hhs_name %in% c(hhs, profile_state),
    year == latest
  )
  local_hosp_now <- dplyr::filter(hosp_latest, hhs_name == hhs)
  cause_latest <- data$hosp_causes |>
    dplyr::filter(hhs_name == hhs, year == latest, !is.na(chapter_code)) |>
    dplyr::slice_max(count, n = 5, with_ties = FALSE)
  pph_all <- dplyr::filter(data$pph, equity_dimension == "None")
  pph_latest <- dplyr::filter(
    pph_all,
    hhs_name %in% c(hhs, profile_state),
    year == latest,
    indicator_category == "Total"
  )
  pph_now <- dplyr::filter(pph_latest, hhs_name == hhs)
  compare <- function(rows) {
    benchmark_text(
      dplyr::filter(rows, hhs_name == hhs),
      dplyr::filter(rows, hhs_name == profile_state)
    )
  }
  kpi_values <- function(region) {
    demo <- dplyr::filter(demo_latest, hhs_name == region)
    hosp <- dplyr::filter(hosp_latest, hhs_name == region)
    pull_demo <- function(key) {
      demo$estimate[match(key, demo$indicator_category)]
    }
    c(
      "Estimated resident population" = fmt_n(pull_demo("population")),
      "First Nations peoples" = fmt_pct(pull_demo("first_nations")),
      "Aged 65 years and over" = fmt_pct(pull_demo("aged_65_plus")),
      "Living in SEIFA Q1–Q2" = fmt_pct(pull_demo("seifa_q1_q2")),
      "Hospital episodes" = fmt_n(hosp$count),
      "Emergency department presentations" = fmt_n(pull_demo(
        "ed_presentations"
      ))
    )
  }
  local_values <- kpi_values(hhs)
  kpis <- tibble::tibble(
    label = names(local_values),
    value = unname(local_values),
    date = as.character(latest),
    qld_value = unname(kpi_values(profile_state))
  )

  # List of items to return
  list(
    kpis = kpis,
    hosp_text = paste0(
      "The persons rate ",
      change_text(dplyr::filter(sex_series, sex == "Persons")),
      ". In ",
      latest,
      " it was ",
      fmt_metric(local_hosp_now$estimate, "per 100,000"),
      ", ",
      compare(hosp_latest),
      "."
    ),
    pph_text = paste0(
      "Total PPH ",
      change_text(dplyr::filter(
        pph_all,
        hhs_name == hhs,
        indicator_category == "Total"
      )),
      ". In ",
      latest,
      " it was ",
      fmt_metric(pph_now$estimate, "per 100,000"),
      ", ",
      compare(pph_latest),
      ". PPH can signal barriers to timely primary care; not every admission is preventable."
    ),
    plots = list(
      sex_trend = chart_panel(
        "All-cause trend by sex",
        "Age-standardised hospital episode rates by sex, 2006–2025.",
        trend_chart(
          sex_series,
          "sex",
          c("Persons", "Males", "Females"),
          "ASR per 100,000"
        )
      ),
      hosp_benchmark = chart_panel(
        paste("Queensland benchmark ·", latest),
        "HHS and Queensland persons ASRs with 95% intervals.",
        benchmark_chart(hosp_latest, hhs, "ASR per 100,000")
      ),
      age_trend = chart_panel(
        "Trend by age group",
        "Within-age-band standardised rates; each line uses weights for its own age band.",
        trend_chart(
          age_series,
          "age_group",
          profile_age_groups,
          "ASR per 100,000",
          series_rows = 2
        )
      ),
      chapters = chart_panel(
        "Top five ICD-10-AM chapters",
        "The five most common simulated ICD-10-AM chapters, by hospital episodes.",
        chapter_chart(cause_latest)
      ),
      pph_trend = chart_panel(
        "PPH trend by category",
        "Age-standardised rates for total, acute, chronic and vaccine-preventable PPH.",
        trend_chart(
          dplyr::filter(pph_all, hhs_name == hhs),
          "indicator_category",
          profile_pph,
          "ASR per 100,000",
          series_rows = 2
        )
      ),
      pph_benchmark = chart_panel(
        paste("Queensland benchmark ·", latest),
        "HHS and Queensland total PPH ASRs with 95% intervals.",
        benchmark_chart(pph_latest, hhs, "ASR per 100,000")
      )
    )
  )
}

build_acute_html <- function(acute, latest) {
  tag <- htmltools::tags
  grid <- function(x) {
    htmltools::div(class = "chart-grid", lapply(x, chart_output))
  }
  htmltools::div(
    class = "acute-section",
    tag$p(class = "eyebrow", paste("Resident profile and activity ·", latest)),
    kpi_cards(acute$kpis),
    tag$h3("All-cause hospitalisations"),
    tag$p(class = "narrative", acute$hosp_text),
    grid(acute$plots[1:4]),
    tag$h3("Potentially preventable hospitalisations"),
    tag$p(class = "narrative", acute$pph_text),
    grid(acute$plots[5:6])
  )
}

build_acute_pdf <- function(acute, latest) {
  charts <- purrr::imap_chr(acute$plots, function(panel, key) {
    width <- if (key %in% c("sex_trend", "age_trend", "pph_trend")) 99 else 72
    print_chart(panel, key, width, if (key == "age_trend") 43 else 37)
  })
  cards <- purrr::pmap_chr(
    acute$kpis,
    function(label, value, date, qld_value) {
      typ_tuple(
        typ_str(label),
        typ_str(value),
        typ_str(date),
        typ_str(qld_value)
      )
    }
  )
  typ_block(paste0(
    "#acute-page(",
    latest,
    ", ",
    typ_tuple(cards),
    ", ",
    typ_str(acute$hosp_text),
    ", ",
    typ_str(acute$pph_text),
    ", ",
    typ_tuple(charts),
    ")"
  ))
}


# Function for the KPI value boxes ----
kpi_cards <- function(kpis) {
  htmltools::div(
    class = "kpi-grid",
    lapply(seq_len(nrow(kpis)), function(i) {
      htmltools::div(
        class = "kpi-card",
        htmltools::div(class = "kpi-value", kpis$value[i]),
        htmltools::div(
          class = "kpi-label",
          kpis$label[i],
          " ",
          htmltools::span(class = "kpi-date", paste0("(", kpis$date[i], ")"))
        ),
        htmltools::div(
          class = "kpi-benchmark",
          paste("Queensland:", kpis$qld_value[i])
        )
      )
    })
  )
}

# Chart helpers ----
chart_theme <- function() {
  theme_minimal(base_size = 8) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(colour = "#DBE4EB", linewidth = .24),
      axis.text = element_text(colour = palette_qh$navy),
      axis.title = element_text(colour = palette_qh$navy, size = 7.5),
      legend.position = "bottom",
      legend.title = element_blank(),
      legend.key.width = grid::unit(9, "pt"),
      legend.text = element_text(size = 7),
      legend.spacing.y = grid::unit(0, "pt"),
      legend.margin = margin(0, 0, 0, 0),
      legend.box.spacing = grid::unit(0, "pt"),
      plot.margin = margin(3, 7, 2, 4)
    )
}

trend_chart <- function(
  data,
  series,
  levels,
  y_title,
  colours = series_colours,
  series_rows = 1,
  style = FALSE,
  digits = 1,
  y_transform = "identity"
) {
  data$series <- factor(data[[series]], levels)
  data$tip <- metric_hover(data, as.character(data$series))
  yr <- range(data$year)
  year_breaks <- unique(c(yr[1], seq(ceiling(yr[1] / 5) * 5, yr[2], by = 5)))
  p <- ggplot(
    data,
    aes(year, estimate, colour = series, group = series, text = tip)
  ) +
    geom_line(linewidth = .72) +
    scale_colour_manual(values = colours[seq_along(levels)], breaks = levels) +
    scale_x_continuous(breaks = year_breaks) +
    scale_y_continuous(
      labels = scales::label_number(accuracy = digits),
      limits = c(0, NA),
      expand = expansion(mult = c(0, .05)),
      transform = y_transform
    ) +
    labs(x = NULL, y = y_title) +
    chart_theme()
  if (style) {
    p <- p +
      aes(linetype = series) +
      scale_linetype_manual(values = c("solid", "22"), breaks = levels)
  }
  p +
    guides(
      colour = guide_legend(nrow = series_rows, byrow = TRUE),
      linetype = guide_legend(nrow = series_rows, byrow = TRUE)
    )
}

benchmark_chart <- function(data, hhs_name, y_title) {
  data$region <- factor(data$hhs_name, c(profile_state, hhs_name))
  data$label_y <- ifelse(data$hhs_name == hhs_name, .38, -.38)
  data$tip <- metric_hover(data)
  ggplot(data, aes(estimate, 0, colour = region, text = tip)) +
    annotate(
      "segment",
      x = min(data$estimate),
      xend = max(data$estimate),
      y = 0,
      yend = 0,
      colour = "#B0BEC9",
      linewidth = .65
    ) +
    geom_segment(
      aes(x = lower_ci, xend = upper_ci),
      yend = 0,
      linewidth = .9
    ) +
    geom_point(size = 2.6) +
    geom_text(
      aes(y = label_y, label = hhs_name),
      size = 2.65,
      show.legend = FALSE
    ) +
    scale_colour_manual(values = c(palette_qh$grey, palette_qh$teal)) +
    scale_y_continuous(breaks = NULL, limits = c(-1, 1)) +
    scale_x_continuous(
      labels = scales::label_number(),
      expand = expansion(mult = .30)
    ) +
    labs(x = y_title, y = NULL) +
    chart_theme() +
    theme(legend.position = "none")
}

chapter_chart <- function(data) {
  short_label <- c(
    "Factors influencing health status" = "Factors influencing\nhealth status",
    "Mental and behavioural disorders" = "Mental and\nbehavioural disorders"
  )
  short <- unname(short_label[data$indicator_category])
  data$chapter <- paste0(
    ifelse(is.na(short), data$indicator_category, short),
    " (",
    data$chapter_code,
    ")"
  )
  data$chapter <- factor(data$chapter, levels = rev(data$chapter))
  data$tip <- metric_hover(
    data,
    paste(data$chapter_code, data$indicator_category)
  )
  ggplot(data, aes(estimate, chapter, text = tip)) +
    geom_col(fill = palette_qh$blue, width = .65) +
    scale_x_continuous(
      labels = scales::label_number(scale_cut = scales::cut_short_scale()),
      expand = expansion(mult = c(0, .10))
    ) +
    labs(x = "Hospital episodes", y = NULL) +
    chart_theme() +
    theme(panel.grid.major.y = element_blank())
}

chart_panel <- function(title, alt, gg) list(title = title, alt = alt, gg = gg)

chart_output <- function(panel, height = 300) {
  if (!knitr::is_html_output()) {
    return(panel$gg)
  }
  widget <- plotly::ggplotly(
    panel$gg,
    tooltip = "text",
    height = height,
    dynamicTicks = FALSE
  ) |>
    plotly::config(
      displaylogo = FALSE,
      modeBarButtonsToRemove = c("select2d", "lasso2d"),
      responsive = TRUE
    )
  htmltools::div(
    class = "chart-panel",
    role = "group",
    `aria-label` = panel$alt,
    htmltools::div(class = "chart-title", panel$title),
    widget
  )
}

print_chart <- function(panel, key, width, height) {
  prefix <- knitr::opts_chunk$get("fig.path")
  path <- gsub("\\\\", "/", paste0(prefix, "print-", key, ".png"))
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  grDevices::png(
    filename = path,
    width = width,
    height = height,
    units = "mm",
    res = 360,
    bg = "white",
    type = if (capabilities("cairo")) "cairo" else getOption("bitmapType")
  )
  device <- grDevices::dev.cur()
  on.exit(grDevices::dev.off(device), add = TRUE)
  print(chart_output(panel))
  typ_tuple(typ_str(panel$title), typ_str(path), typ_str(panel$alt))
}

# Move a rendered report into its output directory ----
move_rendered_report <- function(filename, output_dir) {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(output_dir)) {
    stop("Could not create output directory: ", output_dir, call. = FALSE)
  }
  output_dir <- normalizePath(output_dir, mustWork = TRUE)

  source_file <- normalizePath(filename, mustWork = TRUE)
  destination <- file.path(output_dir, basename(filename))
  if (source_file != destination) {
    if (!file.copy(source_file, destination, overwrite = TRUE)) {
      stop("Could not publish report: ", destination, call. = FALSE)
    }
    if (!file.remove(source_file)) {
      stop(
        "Report copied, but could not remove original: ",
        source_file,
        call. = FALSE
      )
    }
  }
  invisible(destination)
}
