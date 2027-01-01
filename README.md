
# parkrunfunctions

<!-- badges: start -->

<!-- badges: end -->

The goal of parkrunfunctions is to …

## Installation

You can install the development version of parkrunfunctions from
[GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("sgbstats/parkrunfunctions")
```

## Usage

After each function call, if using a loop, add a break of 20-25 secs to
not overload the website.

### 1. Get all runs for a specific parkrunner

To get the complete history of a parkrunner, you need their unique
parkrun ID. You can find this ID in the URL of their results page (e.g.,
`https://www.parkrun.org.uk/parkrunner/1674/`).

The `get_all_runs()` function takes a parkrunner ID and returns a list
containing the runner’s name, ID, and a data frame of all their results.

HTTP, network, and parsing failures raise errors to the caller instead of
returning `NULL`. HTTP errors include the status code and requested URL.
An outer `tryCatch()` can capture these failures.

``` r
parkrunner_id <- 1674
runner_history <- get_all_runs(id = parkrunner_id)

# View the structure of the returned object
print(runner_history$name)
print(head(runner_history$results))
```

### 2. Get the results for a specific event

You can retrieve the results for a single parkrun event using the
`get_result()` function. You can either provide the full URL of the
results page or specify the `event` name and `event_no`.

``` r
# Option 1: Using the URL
event_url <- "https://www.parkrun.org.uk/bushy/results/1/"
event_results <- get_result(url = event_url)

# Option 2: Using event name and number
event_results_alt <- get_result(event = "bushy", event_no = 1)


# The function returns a list with two data frames: results and volunteers
print(head(event_results$results))
print(head(event_results$volunteers))
```

### Browser-assisted fallback

All three scrapers (`get_all_runs()`, `get_result()`, and `get_event_history()`)
support `browser_fallback` and `browser_timeout`. When enabled, HTTP 403 or 405
starts a visible Chrome window and passes the loaded HTML to the existing
parser. Other HTTP errors and network failures do not trigger the fallback.

The fallback requires the optional `chromote` and `processx` packages, an
installed Chrome or Chromium browser, and a graphical desktop. It is enabled
by default only in interactive R sessions. Chrome uses a new temporary profile,
not headless mode or the user's existing browser profile. Any CAPTCHA must be
completed manually in that window. Browser access can still be refused.

``` r
runner_history <- get_all_runs(
  id = 493595,
  browser_fallback = TRUE,
  browser_timeout = 120
)
```

`browser_timeout` limits browser startup, navigation, and the wait for results
after navigation separately, in seconds. The browser process and temporary
profile are cleaned up on success, error, or interruption. Unattended jobs
default to HTTP-only retrieval; an explicit `browser_fallback = TRUE` requires
a graphical desktop and can work only if no manual challenge is needed.
`browser_fallback = FALSE` preserves HTTP-only behavior. Browser failures
include the original HTTP status and URL.

All three scrapers return `metadata$retrieval_method`: `"http"` for a direct
HTTP response or `"browser"` for the visible Chrome fallback.

The results contain name, id, time and age grade. \## License

This project is licensed under the MIT License. See the
[LICENSE](LICENSE) file for details.
