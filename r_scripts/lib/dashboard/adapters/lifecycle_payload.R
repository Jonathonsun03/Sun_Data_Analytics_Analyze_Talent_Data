# Compact only the known Bundle E trace shapes. Keep unfamiliar outputs intact.
dashboard_merge_momentum_group <- function(traces) {
  if (length(traces) < 2L) {
    return(traces)
  }

  style <- function(trace) {
    trace[c("x", "y", "text", "showlegend")] <- NULL
    trace$marker$size <- NULL
    trace
  }
  merged <- traces[[1]]
  reference <- style(merged)
  compatible <- function(trace) {
    n <- length(trace$x)
    n > 0 && length(trace$y) == n && length(trace$text) == n &&
      length(trace$marker$size) %in% c(1L, n) &&
      identical(style(trace), reference)
  }
  if (!all(vapply(traces, compatible, logical(1)))) {
    return(traces)
  }

  for (field in c("x", "y", "text")) {
    merged[[field]] <- unlist(lapply(traces, "[[", field), use.names = FALSE)
  }
  # Equal view counts can already share a trace with a single marker size.
  sizes <- lapply(traces, function(trace) rep_len(trace$marker$size, length(trace$x)))
  merged$marker$size <- unlist(sizes, use.names = FALSE)
  merged$showlegend <- any(vapply(traces, function(trace) isTRUE(trace$showlegend), logical(1)))
  list(merged)
}

dashboard_compact_momentum <- function(widget) {
  traces <- widget$x$data
  if (!length(traces) || !all(vapply(traces, function(t) identical(t$mode, "markers"), logical(1)))) {
    return(widget)
  }
  keys <- vapply(traces, function(t) paste(t$xaxis, t$yaxis, t$legendgroup), character(1))
  groups <- split(traces, factor(keys, levels = unique(keys)))
  widget$x$data <- unname(do.call(c, lapply(groups, dashboard_merge_momentum_group)))
  widget
}

dashboard_curve_hover <- function(trace) {
  if (!identical(trace$mode, "lines") || !length(trace$text) ||
      length(trace$text) != length(trace$x) || !is.character(trace$name)) {
    return(trace)
  }

  # Plotly inserts missing coordinates between videos in a single line trace.
  valid <- is.finite(trace$x) & is.finite(trace$y)
  x <- trace$x[valid]
  y <- trace$y[valid]
  if (!length(x) || any(x != round(x) | y != round(y))) {
    return(trace)
  }
  suffix <- paste0(
    "<br>Video age: ", scales::comma(x, accuracy = 1), " days",
    "<br>Cumulative views: ", scales::comma(y, accuracy = 1),
    "<br>Comparison group: ", trace$name
  )
  labels <- trace$text[valid]
  if (!isTRUE(all(endsWith(labels, suffix)))) {
    return(trace)
  }
  trace$text[valid] <- substr(labels, 1L, nchar(labels) - nchar(suffix))
  trace$hovertemplate <- paste0(
    "%{text}<br>Video age: %{x:,.0f} days",
    "<br>Cumulative views: %{y:,.0f}",
    "<br>Comparison group: ", trace$name, "<extra></extra>"
  )
  trace
}
