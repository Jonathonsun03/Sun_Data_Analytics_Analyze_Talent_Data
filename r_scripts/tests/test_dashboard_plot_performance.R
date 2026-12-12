# Run from the repository root with Rscript. No database or browser required.
source("r_scripts/lib/dashboard/load.R")

marker <- function(x, size, panel = "x", legend = FALSE) {
  list(
    mode = "markers", xaxis = panel, yaxis = "y", legendgroup = "Short",
    x = x, y = 2 * x, text = paste("Video", x), showlegend = legend,
    marker = list(size = size, symbol = "triangle-up", opacity = 0.7)
  )
}
traces <- list(marker(1:2, 4, legend = TRUE), marker(3, 7), marker(4, 5, "x2"))
widget <- list(x = list(data = traces))
merged <- dashboard_compact_momentum(widget)$x$data
stopifnot(
  length(merged) == 2L,
  identical(merged[[1]]$marker$size, c(4, 4, 7)),
  identical(merged[[1]]$text, paste("Video", 1:3)),
  merged[[1]]$showlegend,
  identical(merged[[2]], traces[[3]])
)
widget$x$data[[2]]$marker$opacity <- 0.2
stopifnot(identical(dashboard_compact_momentum(widget), widget))

label <- "Title: Sample<br>Publish date: 2026-01-01"
curve <- list(
  mode = "lines", name = "Newest uploads", x = 12, y = 1234,
  text = paste0(
    label, "<br>Video age: 12 days<br>Cumulative views: 1,234",
    "<br>Comparison group: Newest uploads"
  )
)
compact <- dashboard_curve_hover(curve)
stopifnot(identical(compact$text, label), grepl("%{y:,.0f}", compact$hovertemplate, fixed = TRUE))
curve$text <- "Custom tooltip"
stopifnot(identical(curve, dashboard_curve_hover(curve)))

sample_data <- function(id) {
  list(source_data = list(analytics = tibble::tibble(
    `Video ID` = id, topic = id, canonical_tags = "Game, GAME, chat", views = 12
  )))
}
applied <- shiny::reactiveVal(sample_data("one"))
first <- dashboard_strategy_selections(applied)
second <- dashboard_strategy_selections(shiny::reactiveVal(sample_data("two")))
shiny::isolate({
  stopifnot(
    identical(first$topics()$Title, "Video ID: one"),
    identical(first$tags()$.classification_value, c("game", "chat")),
    identical(dashboard_classified_choices(first$tags()), dashboard_content_video_choices(applied(), "tag"))
  )
  applied(sample_data("three"))
  stopifnot(
    identical(first$topics()$Topic, "three"),
    all(first$tags()$Topic == "three"),
    identical(second$topics()$Topic, "two")
  )
  applied(list())
  stopifnot(is.null(first$topics()), is.null(first$tags()))
})
