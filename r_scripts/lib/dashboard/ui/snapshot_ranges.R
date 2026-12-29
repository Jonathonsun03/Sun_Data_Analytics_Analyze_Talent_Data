# Inclusive calendar ranges ending at the current selection's latest available date.
dashboard_snapshot_ranges <- c("1 week" = 7L, "30 days" = 30L, "90 days" = 90L, "All time" = NA_integer_)

dash_ui_snapshot_ranges <- function() {
  htmltools::div(
    class = "snapshot-ranges",
    role = "group",
    `aria-label` = "Quick ranges ending at the latest available date",
    lapply(seq_along(dashboard_snapshot_ranges), function(i) {
      shiny::actionButton(
        paste0("snapshot_range_", i),
        names(dashboard_snapshot_ranges)[i],
        class = "btn-sm btn-outline-primary"
      )
    })
  )
}

dashboard_bind_snapshot_ranges <- function(input, session, bounds, input_id = "snapshot_dates") {
  lapply(seq_along(dashboard_snapshot_ranges), function(i) {
    id <- paste0("snapshot_range_", i)
    days <- dashboard_snapshot_ranges[[i]]
    shiny::observeEvent(input[[id]], {
      limits <- shiny::req(bounds())
      shiny::req(is.finite(limits$min), is.finite(limits$max), limits$min <= limits$max)
      start <- if (is.na(days)) limits$min else max(limits$min, limits$max - (days - 1L))
      shiny::updateDateRangeInput(session, input_id, start = start, end = limits$max)
    })
  })
  invisible(NULL)
}
