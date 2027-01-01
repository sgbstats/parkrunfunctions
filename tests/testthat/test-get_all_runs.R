all_runs_response <- function(status = 200L, html = "<html></html>") {
  structure(
    list(
      status_code = status,
      headers = list(`content-type` = "text/html; charset=UTF-8"),
      content = charToRaw(html),
      url = "https://www.parkrun.org.uk/parkrunner/493595/all/"
    ),
    class = "response"
  )
}

test_that("get_all_runs preserves results and ID precedence", {
  html <- paste0(
    "<html><h2>Example RUNNER (A493595)</h2>",
    "<table id='results'></table><table id='results'></table>",
    "<table id='results'><thead><tr>",
    "<th>Event</th><th>Run Date</th><th>Run Number</th>",
    "<th>Time</th><th>PB</th></tr></thead><tbody><tr>",
    "<td><a href='/nonsuch/'>Nonsuch</a></td>",
    "<td><a href='/nonsuch/results/86/'>01/01/2027</a></td>",
    "<td><a href='https://www.parkrun.org.uk/nonsuch/results/86/'>86</a></td>",
    "<td>25:00</td><td></td></tr></tbody></table></html>"
  )
  requested_url <- NULL
  local_mocked_bindings(
    GET = function(url, ...) {
      requested_url <<- as.character(url)
      all_runs_response(html = html)
    },
    .package = "httr"
  )

  for (args in list(
    list(id = "493595"),
    list(id = "A493595"),
    list(url = "https://www.parkrun.org.uk/parkrunner/493595/"),
    list(id = 493595, url = "https://www.parkrun.org.uk/parkrunner/4087050/")
  )) {
    res <- do.call(get_all_runs, args)
    expect_equal(requested_url, "https://www.parkrun.org.uk/parkrunner/493595/all/")
    expect_s3_class(res, "parkrun_results")
    expect_equal(res$name, "Example RUNNER")
    expect_equal(res$id, 493595)
    expect_equal(res$results$event_no, 86)
    expect_equal(res$results$short, "nonsuch")
    expect_type(res$results$time, "character")
    expect_type(res$results$event_date, "character")
    expect_false("pb" %in% names(res$results))
    expect_equal(res$metadata$retrieval_method, "http")
  }

  res <- get_all_runs("A493595", as_hms = TRUE, as_Date = TRUE)
  expect_s3_class(res$results$time, "hms")
  expect_equal(as.numeric(res$results$time), 1500)
  expect_equal(res$results$event_date, as.Date("2027-01-01"))
})

test_that("HTTP failures reach the caller with the status and requested URL", {
  status <- 405L
  local_mocked_bindings(
    GET = function(...) all_runs_response(status = status),
    .package = "httr"
  )

  for (value in c(405L, 403L, 500L)) {
    status <- value
    failure <- tryCatch(
      get_all_runs("A493595", browser_fallback = FALSE), error = identity
    )
    expect_s3_class(failure, "error")
    expect_equal(
      conditionMessage(failure),
      sprintf(
        "Request failed [%d] for https://www.parkrun.org.uk/parkrunner/493595/all/",
        value
      )
    )
  }

  expect_error(
    get_all_runs(
      id = 493595, url = "https://www.parkrun.org.uk/parkrunner/4087050/",
      browser_fallback = FALSE
    ),
    "493595/all/", fixed = TRUE
  )
  expect_error(
    get_all_runs(
      url = "https://www.parkrun.org.uk/parkrunner/493595/",
      browser_fallback = FALSE
    ),
    "493595/all/", fixed = TRUE
  )
})

test_that("network and parsing errors reach the caller", {
  local_mocked_bindings(
    GET = function(...) stop("Connection failed"),
    .package = "httr"
  )
  expect_error(get_all_runs("493595"), "Connection failed", fixed = TRUE)

  local_mocked_bindings(
    GET = function(...) all_runs_response(),
    .package = "httr"
  )
  expect_error(get_all_runs("493595"), "subscript out of bounds", fixed = TRUE)
})
