source("R/config.R")
source("R/fetch.R")
source("R/slides.R")

output_file <- "site/data/display.json"
slide_order <- c(
  "comparison", "output", "unemployment", "inflation", "claims", "map",
  "permits", "mbta", "peers", "research", "calendar"
)

run_update <- function(output = output_file, failure_file = "failures.txt", today = eastern_today()) {
  previous <- list()
  if (file.exists(output)) {
    saved <- jsonlite::fromJSON(output, simplifyVector = FALSE)$slides
    for (item in saved) previous[[item$id]] <- item
  }
  failures <- character()
  attempt <- function(label, code) {
    tryCatch(code, error = function(e) {
      message <- conditionMessage(e)
      key <- Sys.getenv("FRED_API_KEY")
      if (nzchar(key)) message <- gsub(key, "[key]", message, fixed = TRUE)
      failures[[length(failures) + 1]] <<- paste0(label, ": ", message)
      NULL
    })
  }

  series <- lapply(fred_ids, function(id) attempt(id, fetch_series(id)))
  counties <- lapply(county_ids, function(id) attempt(id, fetch_series(id)))
  first_month <- as.Date(format(today, "%Y-%m-01"))
  mbta <- attempt("MassDOT", fetch_mbta(shift_months(first_month, -20)))
  peers <- attempt("National Transit Database", fetch_peers(shift_months(first_month, -24)))
  growth <- if (!is.null(peers)) attempt("Transit peers", peer_growth(peers))
  dates <- attempt("Release calendar", lapply(release_calendar$release_id, fetch_release_dates))
  publications <- attempt("UMass publications", fetch_publications())

  need <- function(...) if (any(vapply(list(...), is.null, logical(1)))) stop("a source is missing", call. = FALSE)
  with_series <- function(names, build) {
    do.call(need, unname(series[names]))
    build(series)
  }
  builders <- list(
    comparison = function() with_series(setdiff(names(fred_ids), c("ma_claims", "ma_permits")), build_comparison),
    output = function() with_series(c("ma_gdp", "us_gdp"), build_output),
    unemployment = function() with_series(c("ma_unemployment", "us_unemployment"), build_unemployment),
    inflation = function() with_series(c("boston_prices", "us_prices"), build_inflation),
    claims = function() with_series("ma_claims", build_claims),
    map = function() {
      do.call(need, unname(counties))
      build_map(counties)
    },
    permits = function() with_series("ma_permits", build_permits),
    mbta = function() {
      need(mbta)
      build_mbta(mbta, growth)
    },
    peers = function() {
      need(growth)
      build_peers(growth)
    },
    research = function() {
      need(publications)
      build_research(publications, previous$research, today)
    },
    calendar = function() {
      need(dates)
      build_calendar(dates, today)
    }
  )

  slides <- lapply(slide_order, function(id) {
    fresh <- attempt(paste("Slide", id), builders[[id]]())
    old <- previous[[id]]
    if (!is.null(fresh) && !is.null(old) && !isTRUE(old$sample) && fresh$period < old$period) {
      failures[[length(failures) + 1]] <<- paste0("Slide ", id, ": the source went back to an earlier period")
      fresh <- NULL
    }
    if (is.null(fresh)) old else fresh
  })
  slides <- Filter(Negate(is.null), slides)
  if (!length(slides)) stop("there are no slides to show")

  result <- list(checked = format(today), slides = slides)
  jsonlite::write_json(result, output, auto_unbox = TRUE, null = "null", na = "null", pretty = TRUE, digits = 6)
  writeLines(failures, failure_file)
  if (length(failures)) message("Problems:\n", paste0("- ", failures, collapse = "\n"))
  message(length(slides), " slides written; ", length(failures), " problems.")
  invisible(result)
}

if (sys.nframe() == 0) run_update()
