source("r_scripts/lib/dashboard/load.R")

Sys.setenv(DASHBOARD_AUTH_MODE = "production")
request <- list(HTTP_X_SDA_VERIFIED_EMAIL = "fixture@example.com",
                HTTP_X_SDA_ALLOWED_TALENT_CODES = "S1,S2")
grant <- dashboard_session_grants(request, c("S1", "S2", "S3"))
entry <- function(query, product = "video") dashboard_parse_entry(query, product, grant)
stopifnot(identical(entry(""), list()), identical(entry("?unrelated=1"), list()))
stopifnot(is.null(entry("?sda_talent=S3")), is.null(entry("?sda_video=abc")),
          is.null(entry("?sda_talent=S2&sda_talent=S1")),
          is.null(entry("?sda_talent=S2&sda_video=bad%26id")),
          is.null(entry("?sda_talent=S2&sda_start=2026-01-02")),
          is.null(entry("?sda_talent=S2&sda_video=test", "creator")))
query <- "?sda_talent=S2&sda_video=-abc_1&sda_start=2026-01-02&sda_end=2026-01-10"
selection <- entry(query)
dates <- as.Date(c("2026-01-02", "2026-01-10"))
stopifnot(selection$code == "S2", selection$video == "-abc_1",
          identical(selection$dates, dates), is.null(entry(query, "community")),
          is.null(entry(sub("01-02", "01-31", query))),
          is.null(entry(sub("01-02", "02-31", query))))
stopifnot(identical(dashboard_entry_dates(dates, dates + 3), c(dates[1]+3, dates[2])),
          diff(dashboard_entry_dates(dates, dates + 30)) < 0)
request$HTTP_X_SDA_ALLOWED_TALENT_CODES <- "bad code"
stopifnot(!dashboard_session_grants(request, "S1")$authorized)
request$HTTP_X_SDA_ALLOWED_TALENT_CODES <- "S1"
request$HTTP_X_SDA_VERIFIED_EMAIL <- ""
denied <- dashboard_session_grants(request, "S1")
stopifnot(!length(denied$allowed_talent_codes), is.null(dashboard_parse_entry("", "video", denied)))

link <- as.character(dashboard_link("video", "S2", "<em>test</em>", "-abc_1", dates))
stopifnot(grepl("&lt;em&gt;", link, fixed = TRUE), grepl("noopener noreferrer", link),
          grepl("sda_end=2026-01-10", link), !grepl("<em>", link, fixed = TRUE))
rows <- data.frame("Video ID" = "-abc_1", Title = "<em>test</em>", views = 4L, check.names = FALSE)
table <- dashboard_video_table(list(top_videos = rows, selection = list(talent = "S2")))
stopifnot(grepl("&lt;em&gt;", table$x$data$Title, fixed = TRUE))

# Users with identical display names must still link to different creators.
summary <- dashboard_company_talent_summary(data.frame(
  talent_code = c("S1", "S2"), talent_name = "Same", "Video ID" = c("a", "b"),
  duration_seconds = 60, views = 2, subscribersGained = 0, snapshot_date = dates,
  check.names = FALSE
))
stopifnot(nrow(summary) == 2L, length(unique(dashboard_creator_cells(
  summary$talent_code, summary$talent_name, dates
))) == 2L)
message("Navigation checks passed")
