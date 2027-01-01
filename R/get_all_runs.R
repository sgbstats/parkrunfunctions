#' Get All Runs for a parkrunner
#'
#' Scrapes the "All Runs" page for a given parkrunner ID.
#'
#' @param id The parkrun ID (numeric or string).
#' @param url The full URL to the parkrunner's "All Runs" page. If provided, this will not override the `id` parameter.
#' @param headers A named character vector of HTTP headers.
#' @param as_hms Return times as hms
#' @param as_Date Return dates as Date
#' @param browser_fallback Use a Chrome browser when HTTP 403 or 405 blocks the
#'   request. Defaults to `interactive()`. Requires the optional `chromote`
#'   and `processx` packages and an installed Chrome or Chromium browser.
#' @param browser_timeout Maximum seconds to wait for browser results after
#'   navigation. Defaults to 120.
#'
#' @return A list of class `parkrun_results` containing the runner's name, ID,
#'   a data frame of results, and retrieval metadata.
#' @details HTTP, network, and parsing errors are raised to the caller. Non-200
#'   responses include the HTTP status code and requested URL in the error.
#'   The browser fallback opens a visible Chrome window with a temporary profile
#'   where any CAPTCHA must be completed manually. It does not use headless
#'   Chrome, solve CAPTCHAs, or copy cookies from another browser. It requires
#'   a graphical desktop. Non-interactive sessions do not enable the fallback
#'   by default. Browser failures retain the original HTTP error.
#'   The returned `metadata$retrieval_method` is `"http"` for a direct HTTP
#'   response or `"browser"` for the visible Chrome fallback.
#' @export
#' @importFrom stringr str_remove_all str_extract str_trim str_sub
#' @importFrom httr GET add_headers status_code content
#' @importFrom rvest read_html html_element html_elements html_table html_nodes html_attr html_text2
#' @importFrom janitor clean_names
#' @importFrom stringi stri_trans_general
#' @importFrom dplyr mutate rename select
#' @importFrom glue glue
#' @importFrom lubridate as_date
#' @importFrom hms as_hms
#' @importFrom stats time
get_all_runs = function(
  id = NULL,
  url = NULL,
  headers = c(
    `User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/140.0.0.0 Safari/537.36",
    `Accept` = "text/html,application/xhtml+xml,application/xml;q=0.9,image/webp,*/*;q=0.8",
    `Accept-Language` = "en-US,en;q=0.9",
    `Connection` = "keep-alive"
  ),
  as_hms = FALSE,
  as_Date = FALSE,
  browser_fallback = interactive(),
  browser_timeout = 120
) {
  if (is.null(id)) {
    id = stringr::str_remove_all(as.character(url), "\\D")
  }
  id = stringr::str_remove_all(as.character(id), "\\D")

  url = glue::glue("https://www.parkrun.org.uk/parkrunner/{id}/all/")
  page <- read_parkrun_page(
    url, headers, browser_fallback, browser_timeout,
    browser_ready = function(html) {
      heading <- rvest::html_elements(html, "h2") |> rvest::html_text2()
      length(rvest::html_elements(html, "table#results")) >= 3L &&
        any(grepl(paste0("(A", id, ")"), heading, fixed = TRUE))
    }
  )
  html <- page$html
  tables <- html |> html_elements("table#results")
  results = tables[[3]] |> html_table()
  href = tables[[3]] |>
    html_elements(xpath = ".//tr[td]") |>
    html_element("td:nth-child(3) a") |>
    html_attr("href")

  results$url <- href

  results$short <- stringr::str_extract(results$url, "(?<=org.uk/)[^/]+")

  results = results |>
    janitor::clean_names() |>
    mutate(event = stri_trans_general(event, "Latin-ASCII")) |>
    dplyr::rename("event_date" = "run_date", "event_no" = "run_number")

  if (as_hms) {
    results = results |>
      mutate(
        time = as_hms(dplyr::if_else(
          stringr::str_length(time) == 5,
          paste0("00:", time),
          time
        ))
      )
  }

  if (as_Date) {
    results = results |>
      mutate(
        event_date = lubridate::as_date(event_date, format = "%d/%m/%Y")
      )
  }

  h2_nodes <- html |> html_elements("h2")

  # Extract plain text
  h2_text <- h2_nodes |> html_text2()

  name <- str_extract(h2_text, "^[^(]+") |> str_trim() # everything before "("
  id <- str_extract(h2_text, "\\(([^)]+)\\)") |>
    str_remove_all("[()]") |>
    str_sub(2) |>
    as.numeric()

  out = list(
    name = name, id = id, results = results |> dplyr::select(-pb),
    metadata = page$metadata
  )

  structure(out, class = "parkrun_results")
}
