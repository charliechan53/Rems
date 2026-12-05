#' @export
run <- function(qry, ...) UseMethod("run", qry)

#' @export
run.FltQuery <-
  function(qry, n_row = 25000, max_concurrent = 1)
  {
    if (is.null(qry$queryset$top)) {
      Nout <- NULL
    } else {
      Nout <- qry$queryset$top
    }
    if ((!is.null(Nout)) && (Nout <= 25000)) {
      return(simple_run(qry, output = "dataframe"))
    }
    return(async_run(qry, n_row = n_row, max_concurrent = max_concurrent))
  }

#' @export
simple_run <- function(qry, ...) UseMethod("simple_run", qry)

#' @export
simple_run.FltQuery <-
  function(qry, output = c("dataframe", "raw"))
  {

    output <- match.arg(output)
    cat("Sending a regular query to EMS ...")
    r <- request(qry$connection, rtype = "POST",
                 uri_keys = c('database', 'query'),
                 uri_args = c(qry$ems_id, qry$flight$db_id),
                 jsondata = qry$queryset)
    cat("Done.\n")
    if ( output == "raw" ) {
      return(httr::content(r))
    }
    httr::stop_for_status(r)
    res <- parse_json(r, simplify = identical(qry$queryset$format, "display"))
    columns <- flight_page_columns(res$rows, length(res$header))
    to_dataframe(qry, res$header, columns)
  }

#' @export
async_run <- function(qry, ...) UseMethod("async_run", qry)

# max_concurrent > 1 reads that many pages of the async query at once. Leave it at 1
# unless your EMS server is known to accept concurrent reads of the same query.
#' @export
async_run.FltQuery <-
  function(qry, n_row = 25000, max_concurrent = 1)
  {
    stopifnot(is.numeric(n_row), length(n_row) == 1L, is.finite(n_row),
              n_row > 0, n_row == floor(n_row),
              is.numeric(max_concurrent), length(max_concurrent) == 1L, is.finite(max_concurrent),
              max_concurrent > 0, max_concurrent == floor(max_concurrent))

    top <- qry$queryset$top
    limit <- if (is.numeric(top) && length(top) == 1L && is.finite(top) && top > 0 &&
                 top == floor(top)) top else Inf
    display <- identical(qry$queryset$format, "display")
    pool <- if (max_concurrent > 1L) {
      curl::new_pool(total_con = max_concurrent, host_con = max_concurrent)
    }

    open_async_query <- function() {
      cat('Sending and opening an async-query to EMS ...\n')
      r <- request(qry$connection, rtype = "POST",
                   uri_keys = c('database', 'open_asyncq'),
                   uri_args = c(qry$ems_id, qry$flight$db_id),
                   jsondata = qry$queryset)
      res <- parse_json(r)
      if (is.null(res$id)) {
        print(httr::headers(r))
        print(res)
        stop("Opening Async query did not return the query Id.")
      }
      cat('Done.\n')
      res
    }

    page_size <- function(offset) min(n_row, limit - offset)

    page_request <- function(offset) {
      list(rtype    = "GET",
           uri_keys = c('database', 'get_asyncq'),
           uri_args = c(qry$ems_id,
                        qry$flight$db_id,
                        async_q$id,
                        sprintf("%.0f", offset),
                        sprintf("%.0f", offset + page_size(offset) - 1)))
    }

    read_page <- function(offset) {
      rq <- page_request(offset)
      tryCatch({
        r <- request(qry$connection, rtype = rq$rtype, uri_keys = rq$uri_keys, uri_args = rq$uri_args)
        list(status = httr::status_code(r), text = httr::content(r, as = "text", encoding = "UTF-8"))
      }, error = function(e) list(status = NA_integer_, text = conditionMessage(e)))
    }

    decode_page <- function(response) {
      tryCatch({
        status <- response$status
        if (is.na(status)) stop(response$text)
        if (status %in% c(404L, 410L)) return(NULL)
        if (status < 200L || status >= 300L) {
          stop(sprintf("EMS page read returned HTTP %d.", status))
        }
        res <- parse_json(response$text, simplify = display)
        rows <- res[["rows"]]
        # EMS can also signal an expired query with a reply missing the rows field.
        if (is.null(rows)) return(NULL)
        list(n_rows = NROW(rows), columns = flight_page_columns(rows, length(header)))
      }, error = identity)
    }

    async_q <- open_async_query()
    header <- async_q$header
    query_ids <- async_q$id
    on.exit({
      for (id in unique(query_ids)) {
        tryCatch({
          r <- request(qry$connection, rtype = "DELETE",
                       uri_keys = c('database', 'close_asyncq'),
                       uri_args = c(qry$ems_id, qry$flight$db_id, id))
          httr::stop_for_status(r)
          cat(sprintf("Async query connection (query ID: %s) deleted.\n", id))
        }, error = function(e) {
          cat(sprintf("Couldn't delete the async query (query ID: %s). %s\n", id, conditionMessage(e)))
        })
      }
    }, add = TRUE)

    pages <- list()
    n_received <- 0
    tryCatch({
      while (n_received < limit) {
        batch_size <- min(max_concurrent, ceiling((limit - n_received) / n_row))
        offsets <- n_received + n_row * (seq_len(batch_size) - 1)
        page_numbers <- offsets / n_row + 1
        cat(sprintf("=== Async call: %s === \n", paste(unique(base::range(page_numbers)), collapse = "-")))
        if (is.null(pool)) {
          responses <- list(read_page(offsets[1L]))
        } else {
          responses <- request_parallel(qry$connection, lapply(offsets, page_request),
                                        max_concurrent, pool = pool)
        }

        finished <- FALSE
        for (i in seq_along(offsets)) {
          offset <- offsets[i]
          response <- responses[[i]]
          page <- decode_page(response)
          # A single-page retry uses the normal GET backoff for transient failures.
          if (!is.null(pool) && inherits(page, "error") &&
              (is.na(response$status) || response$status == 429L || response$status >= 500L ||
               (response$status >= 200L && response$status < 300L))) {
            page <- decode_page(read_page(offset))
          }
          reopened <- is.null(page)
          for (attempt in 1:2) {
            if (!is.null(page)) break
            async_q <- open_async_query()
            query_ids <- c(query_ids, async_q$id)
            if (!identical(async_q$header, header)) stop("The reopened EMS query returned a different header.")
            page <- decode_page(read_page(offset))
          }
          if (is.null(page)) stop(sprintf("EMS did not return rows for offset %.0f.", offset))
          if (inherits(page, "error")) stop(sprintf("Offset %.0f: %s", offset, conditionMessage(page)))
          if (page$n_rows > page_size(offset)) stop("EMS returned more rows than requested in a page.")
          if (page$n_rows > 0L) {
            pages[[length(pages) + 1L]] <- page$columns
            n_received <- n_received + page$n_rows
          }
          finished <- page$n_rows < page_size(offset)
          # Later responses in this batch belong to the previous query ID.
          if (finished || reopened) break
        }
        cat(sprintf("Received up to  %d rows.\n", n_received))
        if (finished) break
      }
    }, error = function(e) {
      warning(sprintf("Async query stopped early (%s). The result only has the %d rows received so far.",
                      conditionMessage(e), n_received), call. = FALSE)
    })
    if (length(pages) == 0) {
      cat("Done.\n")
      return(data.frame(stringsAsFactors = F))
    }
    columns <- lapply(seq_along(header), function(i) {
      unlist(lapply(pages, `[[`, i), use.names = FALSE)
    })
    df <- to_dataframe(qry, header, columns)
    cat("Done.\n")
    df
  }
