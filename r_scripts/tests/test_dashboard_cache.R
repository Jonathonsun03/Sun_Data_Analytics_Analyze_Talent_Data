source("r_scripts/lib/dashboard/auth/access.R")
source("r_scripts/lib/dashboard/data/cache.R")

version <- 1L
access <- list(authorized = TRUE, allowed_talent_codes = "A")
cache <- dashboard_session_cache(NULL, function(db) version)
stopifnot(cache(access, "A", 7, 1) == 1, cache(access, "A", 7, stop("miss")) == 1)
stopifnot(inherits(try(cache(access, "B", 7, 0), silent = TRUE), "try-error"))
denied <- modifyList(access, list(authorized = FALSE))
stopifnot(inherits(try(cache(denied, "A", 7, 0), silent = TRUE), "try-error"))
version <- 2L
stopifnot(cache(access, "A", 7, 2) == 2, cache(access, "A", 30, 3) == 3)
other <- dashboard_session_cache(NULL, function(db) version)
stopifnot(other(access, "A", 30, 4) == 4)
version <- NULL
stopifnot(cache(access, "A", 30, 5) == 5, cache(access, "A", 30, 6) == 6)

shiny::testServer(function(input, output, session) {
  catalog <- dashboard_catalog_refresh(1, function() 2)
}, {
  stopifnot(catalog() == 1)
  session$elapse(60001)
  stopifnot(catalog() == 2)
})

# An error must leave the last successful result intact.
version <- 3L
stopifnot(cache(access, "A", 30, 7) == 7)
stopifnot(inherits(try(cache(access, "A", 90, stop("failed")), silent = TRUE), "try-error"))
stopifnot(cache(access, "A", 30, stop("miss")) == 7)
message("Session cache, permissions, failure and catalog refresh passed")

db <- structure("PostgreSQL", class = "dashboard_postgres")
version <- data.frame(source_name = "publication", revision = "123")
worker <- dashboard_worker_cache(capacity = 2L)
session_cache <- function(op = "creator") {
  dashboard_session_cache(db, function(db) version, op, worker)
}
Sys.setenv(SDA_DASHBOARD_SHARED_CACHE = "1")
first <- session_cache()
second <- session_cache()
stopifnot(first(access, "A", 7, 1) == 1)
stopifnot(second(access, "A", 7, stop("miss")) == 1)
stopifnot(inherits(try(second(denied, "A", 7, 0), silent = TRUE), "try-error"))
other_access <- list(authorized = TRUE, allowed_talent_codes = "B")
stopifnot(inherits(try(second(other_access, "A", 7, 0), silent = TRUE), "try-error"))
broader <- list(authorized = TRUE, allowed_talent_codes = c("A", "B"))
stopifnot(session_cache()(broader, "A", 7, 2) == 2)
stopifnot(session_cache("community")(access, "A", 7, 3) == 3)
stopifnot(session_cache()(access, "A", 7, 4) == 4) # evicted
stopifnot(session_cache()(access, "A", 30, 5) == 5)
version <- rbind(version, data.frame(source_name = "catalog.videos", revision = "124"))
stopifnot(first(access, "A", 7, 6) == 6)
stopifnot(second(access, "A", 7, stop("miss")) == 6)
version <- NULL
stopifnot(first(access, "A", 7, 7) == 7)
version <- data.frame(source_name = "catalog.videos", revision = "125")
stopifnot(first(access, "A", 7, 8) == 8, first(access, "A", 7, 9) == 9)

version <- data.frame(source_name = "publication", revision = "126")
stopifnot(first(access, "A", 7, {
  version$revision <- "127"
  10
}) == 10)
stopifnot(second(access, "A", 7, 11) == 11)
Sys.setenv(SDA_DASHBOARD_SHARED_CACHE = "0")
stopifnot(session_cache()(access, "A", 7, 12) == 12)
stopifnot(session_cache()(access, "A", 7, stop("live"), function(v) {
  stopifnot(identical(v, version))
  13
}) == 13)
tiny <- dashboard_worker_cache(limit = 10)
tiny(list(version = version), 1:100)
stopifnot(is.null(tiny(list(version = version))))

shiny::testServer(function(input, output, session) {
  gate <- dashboard_after_flush(session)
  record <- new.env()
  record$calls <- character()
  shiny::observe({
    gate()
    record$calls <- c(record$calls, "secondary")
  })
  session$onFlushed(function() record$calls <- c(record$calls, "flushed"), once = TRUE)
}, {
  session$flushReact()
  session$flushReact()
  stopifnot(identical(record$calls, c("flushed", "secondary")))
})
message("Shared cache, revision changes, isolation, eviction and deferred output passed")
