source("r_scripts/lib/dashboard/load.R")
source("r_scripts/lib/dashboard/data/creator_publish.R")

test_creator_precomputed <- function() {
  directory <- tempfile()
  dir.create(directory, mode = "0700")
  on.exit(unlink(directory, recursive = TRUE))
  plan <- list(
    backend = "postgres", talent = "TES1",
    start_date = as.Date("2026-01-01"), end_date = as.Date("2026-12-25"),
    revision = data.frame(source_name = "publication", revision = "123")
  )
  chart <- plotly::plot_ly(x = 1:2, y = 3:4, type = "scatter", mode = "lines")
  bundle <- list(
    key = dashboard_creator_key(plan),
    lifecycle = list(
      video_summary = data.frame(views = 10),
      type_curves = list(live = NULL, video = NULL, short = NULL)
    ),
    content = list(
      content_strategy = list(), weekday_summary = NULL,
      weekend_weekday_distribution = NULL, topic_weekday_summary = list()
    ),
    charts = list(age = dashboard_creator_chart_payload(chart)),
    plotly_version = as.character(utils::packageVersion("plotly"))
  )
  stopifnot(!is.null(bundle$charts$age))
  read <- function(selection = plan) dashboard_creator_read(selection, directory)
  stopifnot(is.null(read()))
  path <- dashboard_creator_publish(bundle, directory, function() TRUE)
  stopifnot(identical(read(), bundle))
  cached <- dashboard_creator_lifecycle(list(selection = plan), read())
  rebuilt <- plotly::plotly_build(dashboard_creator_chart(cached, "age"))
  stopifnot(identical(rebuilt$x$data, plotly::plotly_build(chart)$x$data))

  for (change in list(
    list(backend = "duckdb"), list(talent = "TES2"), list(talent = "../TES1"),
    list(start_date = plan$start_date + 1L), list(end_date = plan$end_date - 1L),
    list(revision = NULL), list(revision = transform(plan$revision, revision = "124")),
    list(revision = rbind(plan$revision, data.frame(source_name = "paused:TES1", revision = "123")))
  )) {
    changed <- plan
    changed[names(change)] <- change
    stopifnot(is.null(read(changed)))
  }

  altered <- bundle
  altered$lifecycle$video_summary$views <- 20
  failed <- try(dashboard_creator_publish(altered, directory, function() stop("changed")), silent = TRUE)
  stopifnot(inherits(failed, "try-error"), identical(read(), bundle))
  stopifnot(length(list.files(directory, all.files = TRUE, no.. = TRUE)) == 1L)
  altered$plotly_version <- "old"
  dashboard_creator_publish(altered, directory, function() TRUE)
  stopifnot(!length(read()$charts), identical(read()$lifecycle, altered$lifecycle))
  saveRDS(list(key = bundle$key), path)
  stopifnot(is.null(read()))
  writeLines("truncated", path)
  stopifnot(is.null(read()))

  tracked <- plan
  tracked$revision <- rbind(plan$revision, data.frame(source_name = "audience:tracking", revision = "1"))
  bundle$key <- dashboard_creator_key(tracked)
  stopifnot(bundle$key$version == 2L, !dashboard_creator_valid(bundle, bundle$key))
  geography <- dashboard_build_audience_geography(data.frame(
    date = rep(plan$start_date + 0:1, each = 2), Country = rep(c("US", "CA"), 2),
    "Est Views (calc)" = 1:4, check.names = FALSE
  ))
  animated <- dashboard_audience_geography_map(list(audience_geography = geography), "TES1")
  bundle$audience <- list(
    summary = data.frame(age = 25), geography = geography,
    charts = list(map = dashboard_creator_chart_payload(animated))
  )
  stopifnot(!is.null(bundle$audience$charts$map))
  dashboard_creator_publish(bundle, directory, function() TRUE)
  stopifnot(is.null(read()), identical(read(tracked), bundle))
  for (source in c("clean.video_demographics", "clean.video_geography")) {
    changed <- tracked
    changed$revision <- rbind(tracked$revision, data.frame(source_name = source, revision = "125"))
    stopifnot(is.null(read(changed)))
  }
  shiny::testServer(function(input, output, session) {
    audience <- dashboard_audience_reactives(function() list(), function() read(tracked))
  }, {
    stopifnot(identical(audience$demographics()$audience_summary, bundle$audience$summary))
    stopifnot(identical(audience$geography()$audience_geography, bundle$audience$geography))
    stopifnot(inherits(try(audience$map(), silent = TRUE), "try-error"))
    session$flushReact()
    map <- dashboard_audience_chart(audience$map(), "map")
    frames <- plotly::plotly_build(map)$x$frames
    stopifnot(length(frames) == 2L, identical(frames, plotly::plotly_build(animated)$x$frames))
  })
  bundle$plotly_version <- "old"
  dashboard_creator_publish(bundle, directory, function() TRUE)
  stopifnot(!length(read(tracked)$audience$charts),
            identical(read(tracked)$audience$geography, bundle$audience$geography))
}

test_creator_precomputed()
message("Creator precomputation tests passed")
