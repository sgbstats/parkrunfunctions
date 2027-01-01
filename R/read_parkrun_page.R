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
    return(httr::content(response, as = "text", encoding = "UTF-8") |>
      rvest::read_html())
  }

  request_error <- sprintf("Request failed [%d] for %s", status, url)
  if (!browser_fallback || !status %in% c(403L, 405L)) {
    stop(request_error)
  }
  message(request_error, "; trying browser-assisted retrieval.")
  tryCatch(
    read_parkrun_browser(url, browser_timeout, browser_ready),
    error = function(e) {
      stop(sprintf(
        "%s; browser fallback failed: %s", request_error, conditionMessage(e)
      ), call. = FALSE)
    }
  )
}

read_parkrun_browser <- function(url, timeout, ready) {
  if (!requireNamespace("chromote", quietly = TRUE)) {
    stop("Browser retrieval requires the optional 'chromote' package.")
  }

  browser <- chromote::Chromote$new()
  on.exit(browser$close(), add = TRUE)
  session <- browser$new_session()
  session$Page$enable()
  loaded <- session$Page$loadEventFired(wait_ = FALSE, timeout_ = timeout)
  navigation <- session$Page$navigate(as.character(url), timeout_ = timeout)
  if (!is.null(navigation$errorText)) {
    stop(navigation$errorText)
  }
  session$wait_for(loaded)

  if (interactive()) {
    message("Browser viewer opened. Complete any CAPTCHA manually.")
    session$view()
  }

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
