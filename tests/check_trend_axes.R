check_profile_trend_axes <- function(root = ".") {
  library(ggplot2)
  source(file.path(root, "R", "02_helpers.R"), local = TRUE, encoding = "UTF-8")
  source(
    file.path(root, "R", "03_best_buy_modules.R"),
    local = TRUE,
    encoding = "UTF-8"
  )
  data <- load_profile_data(file.path(root, "data"))
  latest <- max(data$demographics$year)

  check_axis <- function(panel) {
    built <- ggplot_build(panel$gg)
    axis <- built$layout$panel_params[[1]]
    stopifnot(
      axis$y.range[1] == 0,
      0 %in% axis$y$get_breaks(),
      all(is.finite(built$data[[1]]$y)),
      nrow(built$data[[1]]) == nrow(panel$gg$data)
    )
    widget <- plotly::ggplotly(panel$gg, tooltip = "text")
    stopifnot(widget$x$layout$yaxis$range[1] == 0)
  }

  for (hhs in profile_hhs) {
    acute <- build_acute(data, hhs, latest)
    lapply(acute$plots[c("sex_trend", "age_trend", "pph_trend")], check_axis)
    for (domain in profile_domains) {
      module <- focus_module(domain, data, hhs, latest)
      check_axis(module$trend)
      if (!is.null(module$secondary)) check_axis(module$secondary)
    }
  }
  invisible(TRUE)
}
