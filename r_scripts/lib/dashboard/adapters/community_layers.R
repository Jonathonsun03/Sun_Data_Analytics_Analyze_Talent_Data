# Plotly adapter for aggregate community-layer attendance.

dashboard_layer_colors <- function() {
  c(
    "Drop-in" = "#94a3b8", "Returning" = "#38bdf8",
    "Regular" = "#6366f1", "Core" = "#8b5cf6"
  )
}

dashboard_layer_links <- function(flow, ids, colors, stage) {
  layer_links <- flow %>%
    dplyr::group_by(.data$layer, .data$flow_topic) %>%
    dplyr::summarise(value = sum(.data$attendance), .groups = "drop") %>%
    dplyr::transmute(
      source = match(paste0("layer:", .data$layer), ids) - 1L,
      target = match(paste0("topic:", .data$flow_topic), ids) - 1L,
      value = .data$value, color = unname(colors[.data$layer])
    )
  topic_links <- flow %>%
    dplyr::group_by(.data$flow_topic, .data$flow_tag) %>%
    dplyr::summarise(value = sum(.data$attendance), .groups = "drop") %>%
    dplyr::transmute(
      source = match(paste0("topic:", .data$flow_topic), ids) - 1L,
      target = match(paste0("tag:", .data$flow_topic, "|", .data$flow_tag), ids) - 1L,
      value = .data$value, color = "#8bb4df"
    )
  tag_links <- flow %>%
    dplyr::group_by(.data$flow_topic, .data$flow_tag, .data$flow_stream) %>%
    dplyr::summarise(value = sum(.data$attendance), .groups = "drop") %>%
    dplyr::transmute(
      source = match(paste0("tag:", .data$flow_topic, "|", .data$flow_tag), ids) - 1L,
      target = match(paste0("stream:", .data$flow_stream), ids) - 1L,
      value = .data$value, color = "#b7cde4"
    )
  switch(
    stage,
    full = dplyr::bind_rows(layer_links, topic_links, tag_links),
    layers = layer_links,
    topics = topic_links,
    tags = tag_links,
    stop("Unknown community flow stage.")
  )
}

dashboard_layer_graph <- function(flow, stage) {
  if (nrow(flow) == 0L) return(NULL)
  layers <- intersect(c("Drop-in", "Returning", "Regular", "Core"), unique(flow$layer))
  topics <- unique(flow$flow_topic)
  tag_keys <- flow %>%
    dplyr::distinct(.data$flow_topic, .data$flow_tag) %>%
    dplyr::mutate(id = paste(.data$flow_topic, .data$flow_tag, sep = "|"))
  streams <- unique(flow$flow_stream)
  ids <- c(paste0("layer:", layers), paste0("topic:", topics),
           paste0("tag:", tag_keys$id), paste0("stream:", streams))
  labels <- c(layers, topics, tag_keys$flow_tag, streams)
  colors <- dashboard_layer_colors()
  node_colors <- c(
    unname(colors[layers]), rep("#3478c7", length(topics)),
    rep("#80a8d2", nrow(tag_keys)), rep("#cbd5e1", length(streams))
  )
  links <- dashboard_layer_links(flow, ids, colors, stage)
  used <- sort(unique(c(links$source, links$target)))
  links$source <- match(links$source, used) - 1L
  links$target <- match(links$target, used) - 1L
  labels <- labels[used + 1L]
  node_colors <- node_colors[used + 1L]

  sizes <- c(length(layers), length(topics), nrow(tag_keys), length(streams))
  columns <- switch(stage, full = 1:4, layers = 1:2, topics = 2:3, tags = 3:4)
  list(labels = labels, colors = node_colors, links = links, rows = max(sizes[columns]))
}

dashboard_community_layer_sankey <- function(flow, stage = "full") {
  graph <- dashboard_layer_graph(flow, stage)
  if (is.null(graph)) return(NULL)
  links <- graph$links
  widget <- plotly::plot_ly(
    type = "sankey", arrangement = "snap",
    height = max(640L, 24L * graph$rows),
    node = list(label = graph$labels, color = graph$colors, pad = 10, thickness = 12,
                hovertemplate = "%{label}<extra></extra>"),
    link = list(source = links$source, target = links$target,
                value = links$value, color = links$color,
                hovertemplate = "%{source.label} → %{target.label}<br>%{value:,.1f} attendance units<extra></extra>")
  ) %>%
    plotly::layout(
      margin = list(l = 10, r = 20, t = 20, b = 20),
      font = list(family = "Aptos, Inter, Montserrat, Avenir Next, Helvetica Neue, Arial, sans-serif", size = 12, color = "#101f39")
    )
  # Modern browsers provide typed arrays; the legacy polyfill expects GLOBAL.
  widget$dependencies <- Filter(
    function(dependency) dependency$name != "typedarray", widget$dependencies
  )
  widget
}
