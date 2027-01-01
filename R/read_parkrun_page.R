read_parkrun_page <- function(
  url, headers, browser_fallback, browser_timeout, browser_ready,
  http_timeout = NULL
) {
  if (!is.logical(browser_fallback) || length(browser_fallback) != 1L ||
      is.na(browser_fallback)) {
    stop("'browser_fallback' must be TRUE or FALSE.")
  }
  if (!is.numeric(browser_timeout) || length(browser_timeout) != 1L ||
      !is.finite(browser_timeout) || browser_timeout <= 0) {
    stop("'browser_timeout' must be a positive finite number of seconds.")
  }

  config <- httr::add_headers(.headers = headers)
  if (is.null(http_timeout)) {
    response <- httr::GET(url, config)
  } else {
    response <- httr::GET(url, config, httr::timeout(http_timeout))
  }
  status <- httr::status_code(response)
  if (status == 200) {
    return(list(
      html = httr::content(response, as = "text", encoding = "UTF-8") |>
        rvest::read_html(),
      metadata = list(retrieval_method = "http")
    ))
  }

  request_error <- sprintf("Request failed [%d] for %s", status, url)
  if (!browser_fallback || !status %in% c(403L, 405L)) {
    stop(request_error)
  }
  message(request_error, "; trying browser-assisted retrieval.")
  html <- tryCatch(
    read_parkrun_browser(url, browser_timeout, browser_ready),
    error = function(e) {
      stop(sprintf(
        "%s; browser fallback failed: %s", request_error, conditionMessage(e)
      ), call. = FALSE)
    }
  )
  list(html = html, metadata = list(retrieval_method = "browser"))
}

read_parkrun_browser <- function(url, timeout, ready) {
  connection <- new_parkrun_browser(timeout)
  on.exit(connection$close(), add = TRUE)
  session <- connection$session
  message("Visible Chrome window opened. Complete any CAPTCHA manually.")
  session$Page$enable()
  loaded <- session$Page$loadEventFired(wait_ = FALSE, timeout_ = timeout)
  navigation <- session$Page$navigate(as.character(url), timeout_ = timeout)
  if (!is.null(navigation$errorText)) {
    stop(navigation$errorText)
  }
  session$wait_for(loaded)

  deadline <- Sys.time() + timeout
  repeat {
    remaining <- as.numeric(difftime(deadline, Sys.time(), units = "secs"))
    if (remaining <= 0) {
      stop(sprintf(
        "Timed out after %s seconds waiting for results at %s. Any CAPTCHA must be completed manually.",
        timeout, url
      ))
    }
    document <- session$Runtime$evaluate(
      "document.documentElement.outerHTML",
      returnByValue = TRUE,
      timeout_ = remaining
    )
    if (!is.null(document$exceptionDetails)) {
      stop("Could not read the browser page.")
    }
    html <- rvest::read_html(document$result$value)
    if (ready(html)) {
      return(html)
    }
    Sys.sleep(min(0.5, remaining))
  }
}

new_parkrun_browser <- function(timeout) {
  if (!requireNamespace("chromote", quietly = TRUE)) {
    stop("Browser retrieval requires the optional 'chromote' package.")
  }
  if (!requireNamespace("processx", quietly = TRUE)) {
    stop("Browser retrieval requires the optional 'processx' package.")
  }

  profile <- tempfile("parkrun-visible-profile-")
  if (!dir.create(profile)) {
    stop("Could not create a temporary Chrome profile.")
  }
  process <- NULL
  browser <- NULL
  close <- function() {
    on.exit(unlink(profile, recursive = TRUE), add = TRUE)
    on.exit({
      if (!is.null(process) && process$is_alive()) process$kill_tree()
    }, add = TRUE, after = FALSE)
    if (!is.null(browser)) browser$close()
  }
  owned <- TRUE
  on.exit(if (owned) close(), add = TRUE)

  # chromote's local launcher always adds --headless, so launch Chrome directly.
  process <- processx::process$new(
    chromote::find_chrome(),
    c(
      "--remote-debugging-port=0",
      paste0("--user-data-dir=", profile),
      "--no-first-run", "--no-default-browser-check", "about:blank"
    ),
    supervise = TRUE, stdout = "|", stderr = "|"
  )
  port_file <- file.path(profile, "DevToolsActivePort")
  deadline <- Sys.time() + timeout
  repeat {
    if (!process$is_alive()) {
      stop("Visible Chrome exited before its debugging connection was ready.")
    }
    if (file.exists(port_file)) {
      port <- suppressWarnings(as.integer(readLines(port_file, warn = FALSE)[1]))
      if (!is.na(port) && port > 0L && port <= 65535L) break
    }
    if (Sys.time() >= deadline) {
      stop("Timed out waiting for the visible Chrome debugging connection.")
    }
    Sys.sleep(0.1)
  }

  browser <- chromote::Chromote$new(
    browser = chromote::ChromeRemote$new(host = "127.0.0.1", port = port)
  )
  session <- browser$new_session()
  owned <- FALSE
  list(session = session, close = close)
}
