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
