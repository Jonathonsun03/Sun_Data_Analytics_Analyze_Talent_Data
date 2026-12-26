# Only the destination's session grants authorize a selection. A link is a hint.
dashboard_destinations <- c(
  creator = "https://yt-dashboard.sun-dataanalytics.com/",
  video = "https://video-dashboard.sun-dataanalytics.com/",
  community = "https://comm-dashboard.sun-dataanalytics.com/"
)

dashboard_link <- function(product, talent, label, video = NULL, dates = NULL) {
  stopifnot(product %in% names(dashboard_destinations))
  args <- list(sda_talent = talent, sda_video = video, sda_from = "results")
  if (length(dates) == 2L && !anyNA(dates)) {
    args$sda_start <- as.character(dates[1])
    args$sda_end <- as.character(dates[2])
  }
  args <- Filter(Negate(is.null), args)
  query <- paste(names(args), vapply(args, utils::URLencode, "", reserved = TRUE),
                 sep = "=", collapse = "&")
  htmltools::tags$a(
    href = paste0(dashboard_destinations[[product]], "?", query),
    class = "sda-context", target = "_blank", rel = "noopener noreferrer",
    `data-product` = product, `data-talent` = talent,
    title = "Open in a new tab", as.character(label)
  )
}

dashboard_parse_entry <- function(search, product, access) {
  if (!isTRUE(access$authorized)) return(NULL)
  if (!nzchar(search)) return(list())
  params <- shiny::parseQueryString(search)
  keys <- grep("^sda_", names(params), value = TRUE)
  if (!length(keys)) return(list())
  if (anyDuplicated(keys) || !all(keys %in% c(
    "sda_talent", "sda_video", "sda_start", "sda_end", "sda_from"
  ))) return(NULL)
  code <- params[["sda_talent"]]
  if (!dashboard_talent_is_authorized(code, access)) return(NULL)
  video <- params[["sda_video"]]
  if (!is.null(video) && (product == "creator" ||
      !grepl("^[A-Za-z0-9_-]{1,80}$", video))) return(NULL)
  dates <- c(params[["sda_start"]], params[["sda_end"]])
  if (length(dates)) {
    if (product == "community" || length(dates) != 2L ||
        !all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", dates))) return(NULL)
    dates <- as.Date(dates, format = "%Y-%m-%d")
    if (anyNA(dates) || dates[1] > dates[2]) return(NULL)
  }
  list(code = code, video = video, dates = dates)
}

dashboard_entry_dates <- function(dates, bounds) {
  if (is.null(dates) || anyNA(bounds)) return(bounds)
  # A reversed intersection tells the caller to show the unavailable state.
  c(max(dates[1], bounds[1]), min(dates[2], bounds[2]))
}

dashboard_block <- function(session, reason = "access") {
  session$sendCustomMessage("sda-block", reason)
  invisible(NULL)
}

dashboard_navigation <- function(session, access, product, choices, input_id = "talent",
                                 prepare = identity) {
  entry <- shiny::reactiveVal(NULL)
  session$onFlushed(function() {
    search <- shiny::isolate(session$clientData$url_search)
    if (is.null(search)) search <- ""
    selection <- tryCatch(dashboard_parse_entry(search, product, access),
                          error = function(e) NULL)
    if (is.null(selection) || !length(choices)) return(dashboard_block(session))
    if (is.null(selection$code)) selection$code <- unname(choices[[1]])
    selection <- tryCatch(prepare(selection), error = function(e) {
      dashboard_block(session, "retry")
      FALSE
    })
    if (identical(selection, FALSE)) return()
    if (is.null(selection)) return(dashboard_block(session, "missing"))
    entry(selection)
    shiny::updateSelectInput(session, input_id, choices = choices, selected = selection$code)
  }, once = TRUE)
  entry
}

dashboard_creator_cells <- function(codes, labels, dates) {
  vapply(seq_along(codes), function(i) {
    as.character(dashboard_link("creator", codes[[i]], labels[[i]], dates = dates))
  }, "")
}

dashboard_video_table <- function(data, page_length = 10L) {
  rows <- data$top_videos
  if (is.null(rows) || !nrow(rows) || !all(c("Video ID", "Title") %in% names(rows))) {
    return(dashboard_datatable(rows, page_length = page_length))
  }
  sel <- data$selection
  rows$Title <- vapply(seq_len(nrow(rows)), function(i) {
    title <- rows$Title[[i]]
    id <- rows[["Video ID"]][[i]]
    if (is.na(title) || !nzchar(title)) title <- id
    as.character(dashboard_link("video", sel$talent, title, id, c(sel$start_date, sel$end_date)))
  }, "")
  DTSettings(rows, class = "display stripe hover", scroll_x = TRUE, filter = "none",
             rownames = FALSE, escape = -match("Title", names(rows)),
             options = list(pageLength = page_length))
}

dashboard_session_grants <- function(request, codes) {
  grants <- tryCatch(dashboard_access_context(request, codes), error = function(e) NULL)
  if (isTRUE(grants$authorized)) return(grants)
  list(authorized = FALSE, allowed_talent_codes = character(), verified_email = "")
}

dashboard_stream_entry <- function(selection, database, backend) {
  if (is.null(selection$video)) return(selection)
  con <- dash_data_community_reader(database, backend)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  read <- if (inherits(con, "PqConnection")) lakehouse_bound_query else DBI::dbGetQuery
  row <- read(
    con,
    paste(
      "SELECT v.title, CAST(COALESCE(v.actual_start_at, v.published_at) AS DATE) AS day",
      "FROM catalog.videos v WHERE v.talent_code = ? AND v.video_id = ?",
      "AND v.is_available AND v.content_type = 'live'"
    ),
    params = list(selection$code, selection$video)
  )
  if (nrow(row) != 1L || is.na(row$day[[1]])) return(NULL)
  selection$dates <- rep(as.Date(row$day[[1]]), 2)
  selection$title <- row$title[[1]]
  selection
}

dashboard_stream_links <- function(data, scope) {
  rows <- data$available_videos
  if (!nrow(rows)) return(NULL)
  if (nrow(rows) == 1L) {
    return(dashboard_link("video", scope$talent_code, "Open stream in Video Analytics",
                          rows$video_id[[1]]))
  }
  labels <- paste(as.Date(rows$stream_at), rows$video_title, sep = " · ")
  htmltools::tags$details(
    class = "sda-creators", htmltools::tags$summary("Open in Video Analytics"),
    shiny::selectizeInput("stream_destination_id", "Stream", stats::setNames(rows$video_id, labels),
                          options = list(placeholder = "Search stream titles")),
    shiny::uiOutput("stream_destination")
  )
}
