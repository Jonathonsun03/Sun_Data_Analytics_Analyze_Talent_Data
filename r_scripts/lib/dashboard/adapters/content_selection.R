# Data shared by the topic and tag selectors and their video tables.
# Construct these reactives inside the authorized Shiny session only.
dashboard_strategy_selections <- function(applied_data) {
  videos <- shiny::reactive({
    rows <- dashboard_content_video_data(applied_data())
    if (is.null(rows)) {
      return(NULL)
    }
    rows[c("Video ID", "Title", "Content Type", "Publish Date", "Topic", "Tags",
           "Views", "Estimated Revenue", "Average View %")]
  })

  list(
    topics = shiny::reactive(dashboard_classify_videos(videos(), "topic")),
    tags = shiny::reactive(dashboard_classify_videos(videos(), "tag"))
  )
}

dashboard_content_video_classifications <- function(dashboard_data, classification = c("topic", "tag")) {
  dashboard_classify_videos(dashboard_content_video_data(dashboard_data), match.arg(classification))
}

dashboard_classify_videos <- function(video_data, classification = c("topic", "tag")) {
  classification <- match.arg(classification)
  if (is.null(video_data) || nrow(video_data) == 0) {
    return(NULL)
  }

  if (identical(classification, "topic")) {
    return(video_data %>%
      dplyr::mutate(.classification_value = trimws(as.character(.data$Topic))) %>%
      dplyr::filter(!is.na(.data$.classification_value), nzchar(.data$.classification_value)) %>%
      dplyr::distinct(.data$.classification_value, .data$`Video ID`, .keep_all = TRUE))
  }

  video_data %>%
    dplyr::mutate(.classification_value = dplyr::coalesce(as.character(.data$Tags), "")) %>%
    tidyr::separate_rows(".classification_value", sep = ",") %>%
    dplyr::mutate(.classification_value = tolower(trimws(.data$.classification_value))) %>%
    dplyr::filter(nzchar(.data$.classification_value)) %>%
    dplyr::distinct(.data$.classification_value, .data$`Video ID`, .keep_all = TRUE)
}

dashboard_content_video_choices <- function(dashboard_data, classification = c("topic", "tag")) {
  classified <- dashboard_content_video_classifications(dashboard_data, match.arg(classification))
  dashboard_classified_choices(classified)
}

dashboard_classified_choices <- function(classified) {
  if (is.null(classified) || nrow(classified) == 0) {
    return(character())
  }

  counts <- classified %>%
    dplyr::count(.data$.classification_value, name = "video_count") %>%
    dplyr::arrange(dplyr::desc(.data$video_count), .data$.classification_value) %>%
    dplyr::mutate(
      choice_label = paste0(
        .data$.classification_value,
        " (",
        scales::comma(.data$video_count),
        ifelse(.data$video_count == 1, " video)", " videos)")
      )
    )

  stats::setNames(counts$.classification_value, counts$choice_label)
}

dashboard_content_video_table <- function(
  dashboard_data,
  classification = c("topic", "tag"),
  selection,
  page_length = 10
) {
  classification <- match.arg(classification)
  dashboard_classified_table(
    dashboard_content_video_classifications(dashboard_data, classification),
    classification,
    selection,
    page_length
  )
}

dashboard_classified_table <- function(classified, classification, selection, page_length = 10) {
  if (is.null(selection) || length(selection) == 0 || !nzchar(selection[[1]])) {
    return(NULL)
  }

  if (is.null(classified) || nrow(classified) == 0) {
    return(NULL)
  }

  selection <- as.character(selection[[1]])
  table_data <- classified %>%
    dplyr::filter(.data$.classification_value == selection) %>%
    dplyr::arrange(dplyr::desc(.data$Views), .data$Title) %>%
    dplyr::select(
      "Title",
      "Content Type",
      "Publish Date",
      "Views",
      "Estimated Revenue",
      "Average View %"
    )
  if (nrow(table_data) == 0) {
    return(NULL)
  }

  classification_label <- if (identical(classification, "topic")) "topic" else "tag"
  htmltools::tagList(
    htmltools::div(
      style = "font-size:0.82rem; color:#555; padding:0 0 0.4rem;",
      paste0(
        scales::comma(nrow(table_data)),
        ifelse(nrow(table_data) == 1, " video matches ", " videos match "),
        classification_label,
        " “",
        selection,
        "”. Metrics use the latest snapshot in the selected date range."
      )
    ),
    DTSettings(
      table_data,
      class = "display compact stripe hover",
      scroll_x = FALSE,
      filter = "none",
      options = list(
        pageLength = page_length,
        dom = "Brtip",
        autoWidth = FALSE,
        columnDefs = list(
          list(width = "42%", targets = 0),
          list(width = "11%", targets = 1:5)
        )
      ),
      rownames = FALSE
    )
  )
}
