rems <- asNamespace("Rems")

http_response <- function(body = "", status = 200L) {
  structure(list(status_code = status, content = charToRaw(body),
                 headers = list(`Content-Type` = "application/json")),
            class = "response")
}

json_response <- function(...) {
  http_response(jsonlite::toJSON(list(...), auto_unbox = TRUE, null = "null"))
}

header <- lapply(c("Flight Record", "Tail", "Time", "Valid", "Phase"),
                 function(name) list(name = name))
rows <- list(
  list(1, "A", "2026-10-01T12:00:00", TRUE, 100000),
  list(2, NULL, NULL, 0, NULL),
  list(3, "C", "2026-10-01T14:00:00", "TRUE", 2),
  list(4, "D", "2026-10-01T15:00:00", NULL, 99),
  list(5, "E", "2026-10-01T16:00:00", "0", 2)
)

fixture <- function(fetch) {
  log <- new.env()
  log$opened <- 0L
  log$closed <- integer()
  log$reads <- matrix(integer(), ncol = 3L)
  log$pools <- list()

  mock <- new.env(parent = rems)
  for (name in c("async_run.FltQuery", "simple_run.FltQuery", "to_dataframe")) {
    fun <- get(name, rems)
    environment(fun) <- mock
    mock[[name]] <- fun
  }
  mock$list_allvalues <- function(...) c(`100000` = "Takeoff", `2` = "Climb")
  read <- function(args, parallel) {
    bounds <- as.integer(args[3:5])
    log$reads <- rbind(log$reads, bounds)
    fetch(bounds[1], bounds[2], bounds[3], parallel)
  }
  mock$request <- function(conn, rtype, uri_keys, uri_args, ...) {
    switch(uri_keys[2],
      query = json_response(header = header, rows = rows),
      open_asyncq = {
        log$opened <- log$opened + 1L
        json_response(id = log$opened, header = header)
      },
      get_asyncq = read(uri_args, FALSE),
      close_asyncq = {
        log$closed <- c(log$closed, as.integer(uri_args[3]))
        http_response(status = 204L)
      }
    )
  }
  mock$request_parallel <- function(conn, reqs, max_concurrent, pool) {
    log$pools[[length(log$pools) + 1L]] <- pool
    lapply(reqs, function(spec) {
      r <- read(spec$uri_args, TRUE)
      list(status = r$status_code, text = rawToChar(r$content))
    })
  }
  qry <- list(connection = list(), ems_id = 1L, flight = list(db_id = 2L),
              queryset = list(format = "none"),
              columns = lapply(c("number", "string", "dateTime", "boolean", "discrete"),
                               function(type) list(type = type, id = type)))
  list(mock = mock, qry = qry, log = log)
}

page <- function(start, end) {
  indices <- seq.int(start + 1L, end + 1L)
  json_response(rows = rows[indices[indices <= length(rows)]])
}

expected <- data.frame(
  "Flight Record" = as.double(1:5),
  Tail = c("A", NA, "C", "D", "E"),
  Time = as.POSIXct(c("2026-10-01 12:00:00", NA, "2026-10-01 14:00:00",
                      "2026-10-01 15:00:00", "2026-10-01 16:00:00"), tz = "GMT"),
  Valid = c(TRUE, FALSE, TRUE, NA, FALSE),
  Phase = c("Takeoff", NA, "Climb", NA, "Climb"),
  check.names = FALSE, stringsAsFactors = FALSE
)

f <- fixture(function(id, start, end, parallel) page(start, end))
stopifnot(identical(f$mock$simple_run.FltQuery(f$qry), expected))
f$qry$queryset$top <- 4L
stopifnot(identical(f$mock$async_run.FltQuery(f$qry, n_row = 1, max_concurrent = 2), expected[1:4, ]),
          identical(unname(f$log$reads[, 2]), 0:3), length(f$log$pools) == 2L,
          identical(f$log$pools[[1]], f$log$pools[[2]]), identical(f$log$closed, 1L))

f <- fixture(function(id, start, end, parallel) page(start, end))
f$qry$queryset$top <- 5L
stopifnot(identical(f$mock$async_run.FltQuery(f$qry, n_row = 2, max_concurrent = 2), expected),
          identical(unname(f$log$reads[, 3]), c(1L, 3L, 4L)))

f <- fixture(function(id, start, end, parallel) {
  if (start >= 4) json_response(rows = list()) else page(start, end)
})
stopifnot(identical(f$mock$async_run.FltQuery(f$qry, n_row = 2), expected[1:4, ]),
          identical(unname(f$log$reads[, 2]), c(0L, 2L, 4L)), f$log$opened == 1L)

# A short page ends the query even if a later speculative read has failed.
f <- fixture(function(id, start, end, parallel) {
  if (start >= 6) http_response("<html>Unavailable</html>", 503L) else page(start, end)
})
stopifnot(identical(f$mock$async_run.FltQuery(f$qry, n_row = 2, max_concurrent = 4), expected),
          identical(unname(f$log$reads[, 2]), c(0L, 2L, 4L, 6L)), f$log$opened == 1L)

# Retrying one failed page should keep the other successful reads from that batch.
f <- fixture(function(id, start, end, parallel) {
  if (start == 2 && parallel) http_response("", 503L) else page(start, end)
})
stopifnot(identical(f$mock$async_run.FltQuery(f$qry, n_row = 2, max_concurrent = 3), expected),
          identical(unname(f$log$reads[, 2]), c(0L, 2L, 4L, 2L)), f$log$opened == 1L)

# A new query ID invalidates the unconsumed responses, and both IDs get cleaned up.
f <- fixture(function(id, start, end, parallel) {
  if (id == 1 && start == 2) return(http_response("", 410L))
  page(start, end)
})
stopifnot(identical(f$mock$async_run.FltQuery(f$qry, n_row = 2, max_concurrent = 3), expected),
          identical(unname(f$log$reads[1:5, 2]), c(0L, 2L, 4L, 2L, 4L)),
          identical(unname(f$log$reads[1:5, 1]), c(1L, 1L, 1L, 2L, 2L)),
          identical(f$log$closed, 1:2))

# Once a required page fails permanently, return only the valid prefix and warn.
f <- fixture(function(id, start, end, parallel) {
  if (start == 2) json_response(message = "Query unavailable") else page(start, end)
})
warnings <- character()
result <- withCallingHandlers(f$mock$async_run.FltQuery(f$qry, n_row = 2),
  warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
stopifnot(identical(result, expected[1:2, ]), length(warnings) == 1L,
          grepl("only has the 2 rows", warnings, fixed = TRUE),
          identical(unname(f$log$reads[, 2]), c(0L, 2L, 2L, 2L)),
          identical(f$log$closed, 1:3))

# Display mode keeps the server's formatted values and existing column names.
f <- fixture(function(id, start, end, parallel) page(start, end))
f$qry$queryset$format <- "display"
display <- f$mock$simple_run.FltQuery(f$qry)
stopifnot(identical(f$mock$async_run.FltQuery(f$qry, n_row = 2), display),
          identical(display[["Phase"]], c("100000", NA, "2", "99", "2")))
