browser_fixture <- function(page) {
  switch(page,
    runs = paste0(
      "<h2>Example RUNNER (A493595)</h2>",
      "<table id='results'></table><table id='results'></table>",
      "<table id='results'><tr><th>Event</th><th>Run Date</th>",
      "<th>Run Number</th><th>Time</th><th>PB</th></tr><tr>",
      "<td><a href='/nonsuch/'>Nonsuch</a></td>",
      "<td><a href='/nonsuch/results/86/'>01/01/2027</a></td>",
      "<td><a href='https://www.parkrun.org.uk/nonsuch/results/86/'>86</a></td>",
      "<td>25:00</td><td></td></tr></table>"
    ),
    history = paste0(
      "<table class='Results-table'><tr><th>Event</th><th>Date</th>",
      "<th>Finishers</th><th>Volunteers</th></tr>",
      "<tr><td>1000</td><td>2024-08-31</td>",
      "<td>62046204 finishers</td><td>136136 volunteers</td></tr></table>"
    ),
    result = paste0(
      "<span class='format-date'>2027-01-01</span>",
      "<div class='Results Results'><table><tr><th>Position</th>",
      "<th>Name</th><th>Age</th><th>Grade</th><th>Gender</th><th>Time</th>",
      "</tr><tr><td>1</td><td><a href='/parkrunner/493595/'>",
      "Example RUNNER 262</a></td><td>SM30-34</td><td>59.69%</td>",
      "<td>M</td><td>25:00</td></tr></table></div>",
      "<div class='Volunteers Volunteers'><table><tr><th>Name</th>",
      "<th>Role</th></tr><tr><td><a href='/parkrunner/493595/'>",
      "Example RUNNER</a></td><td>Marshal</td></tr></table></div>"
    )
  )
}

mock_parkrun_browser <- function(
  html, navigation_error = NULL, evaluation_error = FALSE,
  .env = parent.frame()
) {
  skip_if_not_installed("chromote")
  state <- new.env(parent = emptyenv())
  state$closed <- 0L
  state$reads <- 0L
  state$views <- 0L
  state$url <- NULL
  session <- list(
    Page = list(
      enable = function() NULL,
      loadEventFired = function(...) NULL,
      navigate = function(url, ...) {
        state$url <- url
        list(errorText = navigation_error)
      }
    ),
    wait_for = function(...) NULL,
    view = function() state$views <- state$views + 1L,
    Runtime = list(evaluate = function(...) {
      state$reads <- state$reads + 1L
      if (evaluation_error) {
        return(list(exceptionDetails = list(text = "Failed")))
      }
      list(result = list(value = html[[min(state$reads, length(html))]]))
    })
  )
  local_mocked_bindings(
    Chromote = list(new = function() list(
      new_session = function() session,
      close = function() state$closed <- state$closed + 1L
    )),
    .package = "chromote", .env = .env
  )
  state
}

test_that("all scrapers parse browser results after HTTP 403 and 405", {
  status <- 403L
  local_mocked_bindings(
    GET = function(...) structure(list(status_code = status), class = "response"),
    .package = "httr"
  )
  for (value in c(403L, 405L)) {
    status <- value
    state <- mock_parkrun_browser(browser_fixture("runs"))
    expect_message(
      runs <- get_all_runs(
        "A493595", as_hms = TRUE, as_Date = TRUE, browser_fallback = TRUE
      ),
      "trying browser-assisted"
    )
    expect_equal(runs$id, 493595)
    expect_equal(runs$results$short, "nonsuch")
    expect_equal(as.numeric(runs$results$time), 1500)
    expect_equal(runs$results$event_date, as.Date("2027-01-01"))
    expect_equal(state$url, "https://www.parkrun.org.uk/parkrunner/493595/all/")
    expect_equal(state$closed, 1L)

    state <- mock_parkrun_browser(browser_fixture("history"))
    expect_message(
      history <- get_event_history(
        event = "bushy", browser_fallback = TRUE
      ),
      "trying browser-assisted"
    )
    expect_equal(history$history$event_no, 1000L)
    expect_equal(history$history$finishers, 6204L)
    expect_equal(history$history$volunteers, 136L)
    expect_equal(history$history$date, as.Date("2024-08-31"))
    expect_equal(state$url, "https://parkrun.org.uk/bushy/results/eventhistory/")
    expect_equal(state$closed, 1L)

    state <- mock_parkrun_browser(browser_fixture("result"))
    expect_message(
      result <- get_result(
        event = "bushy", event_no = 1000, as_hms = TRUE, as_Date = TRUE,
        browser_fallback = TRUE
      ),
      "trying browser-assisted"
    )
    expect_equal(result$results$id, "493595")
    expect_equal(result$results$parkrunner, "Example RUNNER")
    expect_equal(as.numeric(result$results$time), 1500)
    expect_equal(result$volunteers$role, "Marshal")
    expect_equal(result$date, as.Date("2027-01-01"))
    expect_equal(state$url, "https://parkrun.org.uk/bushy/results/1000/")
    expect_equal(state$closed, 1L)
  }
})

test_that("fallback is not used on successful or unrelated HTTP responses", {
  status <- 200L
  local_mocked_bindings(
    GET = function(...) structure(list(
      status_code = status,
      headers = list(`content-type` = "text/html"),
      content = charToRaw(browser_fixture("history"))
    ), class = "response"),
    .package = "httr"
  )
  local_mocked_bindings(
    read_parkrun_browser = function(...) stop("Unexpected browser call")
  )
  expect_equal(
    get_event_history(event = "bushy", browser_fallback = TRUE)$history$event_no,
    1000L
  )
  for (value in c(404L, 429L, 500L)) {
    status <- value
    expect_error(
      get_result(event = "bushy", browser_fallback = TRUE),
      paste0("Request failed [", value, "]"), fixed = TRUE
    )
  }
  status <- 405L
  for (call in list(
    function() get_all_runs(493595, browser_fallback = FALSE),
    function() get_event_history(event = "bushy", browser_fallback = FALSE),
    function() get_result(event = "bushy", browser_fallback = FALSE)
  )) {
    expect_error(call(), "Request failed [405]", fixed = TRUE)
  }
})

test_that("browser waits for the requested results and closes on failure", {
  wrong_id <- sub("A493595", "A4087050", browser_fixture("runs"), fixed = TRUE)
  state <- mock_parkrun_browser(c("<html>CAPTCHA</html>", wrong_id, browser_fixture("runs")))
  local_mocked_bindings(
    GET = function(...) structure(list(status_code = 405L), class = "response"),
    .package = "httr"
  )
  expect_message(
    runs <- get_all_runs(493595, browser_fallback = TRUE, browser_timeout = 5),
    "trying browser-assisted"
  )
  expect_equal(runs$id, 493595)
  expect_equal(state$reads, 3L)
  expect_equal(state$closed, 1L)

  state <- mock_parkrun_browser("<html>CAPTCHA</html>")
  expect_message(expect_error(
    get_all_runs(493595, browser_fallback = TRUE, browser_timeout = 0.01),
    "Request failed \\[405\\].*browser fallback failed: Timed out"
  ), "trying browser-assisted")
  expect_equal(state$closed, 1L)

  state <- mock_parkrun_browser("", navigation_error = "net::ERR_CONNECTION_REFUSED")
  expect_message(expect_error(
    get_event_history(event = "bushy", browser_fallback = TRUE),
    "Request failed \\[405\\].*net::ERR_CONNECTION_REFUSED"
  ), "trying browser-assisted")
  expect_equal(state$closed, 1L)

  state <- mock_parkrun_browser("", evaluation_error = TRUE)
  expect_message(expect_error(
    get_result(event = "bushy", browser_fallback = TRUE),
    "Request failed \\[405\\].*Could not read the browser page"
  ), "trying browser-assisted")
  expect_equal(state$closed, 1L)
})

test_that("fallback settings are validated before sending a request", {
  local_mocked_bindings(
    GET = function(...) stop("Unexpected request"),
    .package = "httr"
  )
  for (value in list(NA, NULL, "yes", c(TRUE, FALSE))) {
    expect_error(get_all_runs(493595, browser_fallback = value), "'browser_fallback'")
  }
  for (value in list(0, -1, Inf, NA_real_, NULL, "120", c(1, 2))) {
    expect_error(
      get_event_history(event = "bushy", browser_timeout = value),
      "'browser_timeout'"
    )
  }
})

test_that("missing optional dependency retains the original HTTP failure", {
  local_mocked_bindings(
    GET = function(...) structure(list(status_code = 405L), class = "response"),
    .package = "httr"
  )
  original_require <- base::requireNamespace
  failure <- (function() {
    local_mocked_bindings(
      requireNamespace = function(package, ...) {
        if (package == "chromote") FALSE else original_require(package, ...)
      },
      .package = "base"
    )
    tryCatch(
      get_all_runs(493595, browser_fallback = TRUE), error = identity
    )
  })()
  expect_s3_class(failure, "error")
  expect_match(conditionMessage(failure), "Request failed [405]", fixed = TRUE)
  expect_match(conditionMessage(failure), "optional 'chromote' package", fixed = TRUE)
})

test_that("shared retrieval preserves existing HTTP timeout settings", {
  configs <- NULL
  html <- browser_fixture("result")
  local_mocked_bindings(
    GET = function(url, ...) {
      configs <<- list(...)
      structure(list(
        status_code = 200L,
        headers = list(`content-type` = "text/html"),
        content = charToRaw(html)
      ), class = "response")
    },
    .package = "httr"
  )
  get_result(event = "bushy", timeout = NULL)
  expect_length(configs, 1L)
  get_result(event = "bushy", timeout = 1.25)
  expect_equal(configs[[2]]$options$timeout_ms, 1250)

  html <- browser_fixture("history")
  get_event_history(event = "bushy")
  expect_equal(configs[[2]]$options$timeout_ms, 15000)

  html <- browser_fixture("runs")
  get_all_runs(493595)
  expect_length(configs, 1L)
})
