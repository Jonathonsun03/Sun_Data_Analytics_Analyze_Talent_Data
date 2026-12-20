pipeline_card <- function(title, ...) {
  bslib::card(fill = FALSE, bslib::card_header(title), bslib::card_body(...))
}

pipeline_badge <- function(state) {
  tone <- if (state %in% c("Complete", "Completed")) "ok" else if (
    state %in% c("Running", "Retrying")
  ) "live" else if (state %in% c("Blocked", "Failed", "Interrupted")) "bad" else if (
    state %in% c("Cached", "Deferred", "Partial", "With warnings", "Status stale")
  ) "warn" else "quiet"
  tags$span(class = paste("pl-state", tone), state)
}

pipeline_table <- function(headers, rows) {
  tags$div(class = "pl-scroll", tags$table(
    tags$thead(tags$tr(lapply(headers, tags$th))), tags$tbody(rows)
  ))
}

pipeline_overview <- function(x) {
  host <- x$host
  run <- host$stages$nightly
  rows <- x$rows
  metric <- function(label, value) tags$div(tags$small(label), tags$strong(value))
  counts <- function(stage) {
    values <- rows$count[rows$stage == stage]
    if (all(is.na(values))) "—" else format(sum(values, na.rm = TRUE), big.mark = ",")
  }
  complete <- if (nrow(rows)) {
    done <- tapply(rows$state == "Complete", rows$id, all)
    paste(sum(done), "of", length(done))
  } else "—"
  tags$div(
    class = "pl-overview",
    tags$div(class = "pl-heading", tags$h3("Nightly pipeline"), pipeline_badge(x$state)),
    tags$p("Started ", pipeline_time(run$start), " · Next run ", pipeline_time(host[["next"]]),
           " · Monitor updated ", pipeline_time(host$updated)),
    if (x$stale) tags$p("Live status unavailable. Check the pipeline status timer on the analytics host."),
    if (!is.null(host) && !identical(host$timer, "active")) tags$p("The nightly timer is inactive."),
    if (isTRUE(x$malformed > 0)) tags$p(x$malformed, " incomplete credential records need review."),
    tags$div(
      class = "pl-metrics",
      metric("Runtime", x$elapsed), metric("Fully successful", complete),
      metric("New videos", counts("catalog")), metric("Subtitle files", counts("subtitles")),
      metric("Chat files", counts("chat")),
      metric("Deferred stages", if (nrow(rows)) sum(rows$state == "Deferred") else "—")
    ),
    tags$div(class = "pl-services", lapply(names(pipeline_services), function(key) {
      state <- host$stages[[key]]$state
      if (is.null(state) || (x$stale && state == "Running")) state <- "Unknown"
      tags$div(tags$small(pipeline_services[[key]]), pipeline_badge(state))
    })),
    if (identical(run$state, "Failed")) {
      tags$p("Inspect the failed service before retrying. Downstream publication may be incomplete.")
    },
    if (identical(host$stages$handoff$state, "Failed")) {
      tags$p("GPU handoff failed. Review Transcript Processes for the latest attempted tracks.")
    }
  )
}

pipeline_matrix <- function(x, selected) {
  rows <- x$rows
  if (!nrow(rows)) return(tags$p(
    "No talent stage reports for this run. Service results are shown above. ",
    "Per-talent reporting starts with the next monitored collection."
  ))
  running <- rows[rows$state %in% c("Running", "Retrying"), ]
  tags$div(
    if (nrow(running)) tags$div(class = "pl-services", lapply(seq_len(nrow(running)), function(i) {
      r <- running[i, ]
      label <- if (is.na(r$worker)) "Discovery" else paste("Worker", r$worker)
      tags$div(tags$small(label), tags$strong(r$talent), pipeline_steps[[r$stage]], " · ", r$elapsed)
    })),
    pipeline_table(c("Talent", pipeline_steps), lapply(unique(rows$id), function(cid) {
      r <- rows[rows$id == cid, ]
      tags$tr(
        class = if (identical(cid, selected)) "pl-selected",
        tags$td(tags$button(
          class = "btn btn-link p-0 text-start", type = "button", value = cid,
          onclick = "Shiny.setInputValue('pipeline_pick',this.value,{priority:'event'})",
          r$talent[1]
        )),
        lapply(r$state, function(s) tags$td(pipeline_badge(s)))
      )
    }))
  )
}

pipeline_details <- function(x, selected) {
  rows <- x$rows
  if (!nrow(rows)) return(NULL)
  if (!selected %in% rows$id) selected <- rows$id[1]
  r <- rows[rows$id == selected, ]
  units <- c(catalog = "new videos", analytics = "metric rows", subtitles = "files", chat = "files")
  pipeline_card(
    paste("Collection details ·", r$talent[1]),
    pipeline_table(c("Stage", "Status", "Elapsed", "Output", "Failed videos", "Last success"),
      lapply(seq_len(nrow(r)), function(i) {
        item <- r[i, ]
        quantity <- if (is.na(item$count)) "—" else paste(item$count, units[[item$stage]])
        tags$tr(
          tags$td(pipeline_steps[[item$stage]]), tags$td(pipeline_badge(item$state)),
          tags$td(item$elapsed), tags$td(quantity),
          tags$td(if (item$stage %in% c("chat", "subtitles") && !is.na(item$count)) item$failed else "—"),
          tags$td(item$success)
        )
      })),
    tags$small("Success records a completed collection check, including checks with no new files.")
  )
}

pipeline_issues <- function(x) {
  issues <- x$warnings
  if (!nrow(issues)) return(NULL)
  pipeline_card("Failures and recovery", pipeline_table(
    c("Talent", "Stage", "Result", "Reason", "Recovery"),
    lapply(seq_len(nrow(issues)), function(i) {
      r <- issues[i, ]
      action <- if (r$state == "No report") "Check earlier stages." else r$action
      tags$tr(tags$td(r$talent), tags$td(pipeline_steps[[r$stage]]),
              tags$td(pipeline_badge(r$state)), tags$td(r$reason), tags$td(action))
    })
  ))
}

pipeline_monitor_ui <- function() {
  tags$div(
    class = "pl-monitor",
    uiOutput("pipeline_top"),
    pipeline_card("Talent progress", uiOutput("pipeline_matrix")),
    uiOutput("pipeline_detail"), uiOutput("pipeline_issues"),
    pipeline_card("Latest data in the lakehouse", tags$p(class = "admin-note",
      "Use Refresh dashboard to update these dates. Browse chat and raw subtitles under Data → ",
      "Explore Relations, or open Transcript Lookup for cleaned subtitles."),
      uiOutput("pipeline_dates"))
  )
}

pipeline_monitor_server <- function(input, output, session, coverage) {
  folder <- file.path(dirname(get_datalake_root()), "Processed", "Logs")
  status <- reactive({
    input$refresh_dashboard
    invalidateLater(15000, session)
    pipeline_snapshot(folder)
  })
  selected <- reactive({
    ids <- status()$rows$id
    if (isTRUE(input$pipeline_pick %in% ids)) input$pipeline_pick else ids[1]
  })
  output$pipeline_top <- renderUI(pipeline_overview(status()))
  output$pipeline_matrix <- renderUI(pipeline_matrix(status(), selected()))
  output$pipeline_detail <- renderUI(pipeline_details(status(), selected()))
  output$pipeline_issues <- renderUI(pipeline_issues(status()))
  output$pipeline_dates <- renderUI({
    data <- coverage()
    data <- data[data$active %in% TRUE, ]
    if (!nrow(data)) return(tags$p("No active talent coverage recorded."))
    pipeline_table(c("Talent", "Analytics date", "Subtitles collected", "Chat collected"),
      lapply(seq_len(nrow(data)), function(i) {
        r <- data[i, ]
        tags$tr(
          tags$td(r$talent_name), tags$td(if (is.na(r$latest_analytics_date)) "—" else as.character(r$latest_analytics_date)),
          tags$td(pipeline_time(as.numeric(r$latest_subtitle_collection))),
          tags$td(pipeline_time(as.numeric(r$latest_chat_collection)))
        )
      }))
  })
}
