# Both the nightly builder and the custom-window reader use the same metrics.
dashboard_audience_summary <- function(files, data) {
  if (!nrow(files$video_demographics)) return(NULL)
  files$video_analytics <- data$source_data$latest_analytics
  demo <- video_demographic_prep(files, talent = data$selection$name)
  audience_age_gender_trends_prep(demo_df = demo, freq = "month")
}

dashboard_creator_audience <- function(data) {
  files <- dashboard_creator_files(data$selection, "audience")
  data$audience_summary <- dashboard_audience_summary(files, data)
  data$audience_geography <- dashboard_build_audience_geography(files$video_geography)
  data
}

dashboard_audience_valid <- function(audience) {
  is.list(audience) && all(c("summary", "geography", "charts") %in% names(audience)) &&
    (is.null(audience$summary) || is.data.frame(audience$summary)) &&
    (is.null(audience$geography) || is.data.frame(audience$geography)) &&
    is.list(audience$charts)
}

dashboard_audience_chart <- function(data, chart) {
  payload <- data$audience_charts[[chart]]
  if (!is.null(payload)) {
    widget <- dashboard_creator_widget(payload)
    if (chart == "map" && !is.null(data$geography_note)) {
      return(htmltools::tagList(widget, data$geography_note))
    }
    return(widget)
  }
  label <- data$overview$value[data$overview$metric == "Talent"][[1]]
  if (chart == "map") return(dashboard_audience_geography_map(data, label))
  dashboard_audience_plot(data, label)
}

dashboard_audience_build <- function(overview) {
  data <- dashboard_creator_audience(overview)
  charts <- list()
  note <- NULL
  for (chart in c("trends", "map")) {
    charts[[chart]] <- tryCatch({
      widget <- dashboard_audience_chart(data, chart)
      # The map adapter appends an unmatched-country message when necessary.
      if (chart == "map" && inherits(widget, "shiny.tag.list") &&
          inherits(widget[[1]], "plotly")) {
        note <- widget[[2]]
        widget <- widget[[1]]
      }
      dashboard_creator_chart_payload(widget)
    }, error = function(e) {
      message(overview$selection$talent, " ", chart, " uses live rendering: ", conditionMessage(e))
      NULL
    })
  }
  list(summary = data$audience_summary, geography = data$audience_geography,
       charts = charts, note = note)
}

dashboard_audience_reactives <- function(applied_data, prepared) {
  demographics <- shiny::reactive({
    data <- applied_data()
    cached <- prepared()$audience
    if (!is.null(cached)) {
      data$audience_summary <- cached$summary
      data$audience_charts <- cached$charts
    } else {
      files <- dashboard_creator_files(data$selection, "demographics")
      data$audience_summary <- dashboard_try(dashboard_audience_summary(files, data))
    }
    data
  })
  geography <- shiny::reactive({
    data <- applied_data()
    cached <- prepared()$audience
    if (!is.null(cached)) {
      data$audience_geography <- cached$geography
      data$audience_charts <- cached$charts
      data$geography_note <- cached$note
    } else {
      shiny::withProgress(message = "Preparing audience geography", {
        files <- dashboard_creator_files(data$selection, "geography")
        data$audience_geography <- dashboard_build_audience_geography(files$video_geography)
      })
    }
    data
  })
  # Send the age chart and table before starting a potentially long map read.
  # Recommendations needs only the metrics and can open independently.
  ready <- shiny::reactive({
    applied_data()
    flag <- shiny::reactiveVal(FALSE)
    shiny::getDefaultReactiveDomain()$onFlushed(function() flag(TRUE), once = TRUE)
    flag
  })
  map <- shiny::reactive({
    shiny::req(ready()())
    geography()
  })
  list(demographics = demographics, geography = geography, map = map)
}
