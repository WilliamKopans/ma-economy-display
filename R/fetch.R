http_text <- function(url, query = list()) {
  request <- httr2::request(url) |>
    httr2::req_user_agent("ma-economy-display (GitHub Actions)") |>
    httr2::req_timeout(60) |>
    httr2::req_error(is_error = function(resp) FALSE)
  if (length(query)) request <- httr2::req_url_query(request, !!!query)
  place <- sub("^https?://([^/]+).*$", "\\1", url)
  problem <- "no response"
  for (attempt in 1:4) {
    response <- tryCatch(httr2::req_perform(request), error = function(e) NULL)
    if (!is.null(response)) {
      status <- httr2::resp_status(response)
      if (status < 300) return(httr2::resp_body_string(response))
      problem <- paste("HTTP status", status)
      if (status < 500 && status != 429) break
    }
    if (attempt < 4) Sys.sleep(getOption("retry_wait", 3) * 2^(attempt - 1))
  }
  stop(place, ": ", problem, call. = FALSE)
}

http_json <- function(url, query = list()) {
  jsonlite::fromJSON(http_text(url, query))
}

fred <- function(path, query) {
  key <- Sys.getenv("FRED_API_KEY")
  if (!nzchar(key)) stop("the FRED_API_KEY secret is missing", call. = FALSE)
  http_json(paste0(urls$fred, path), c(query, api_key = key, file_type = "json"))
}

fetch_series <- function(id, start = Sys.Date() - 1900) {
  observations <- fred("/series/observations", list(
    series_id = id, observation_start = format(start)
  ))$observations
  info <- fred("/series", list(series_id = id))$seriess
  if (is.null(observations) || !NROW(observations)) stop(id, ": no observations", call. = FALSE)
  value <- suppressWarnings(as.numeric(observations$value))
  data <- data.frame(date = as.Date(observations$date), value = value)
  data <- data[!is.na(data$value), ]
  if (!nrow(data)) stop(id, ": no usable values", call. = FALSE)
  data <- data[order(data$date), ]
  rownames(data) <- NULL
  list(id = id, data = data, updated = as.Date(substr(info$last_updated[1], 1, 10)))
}

fetch_release_dates <- function(release_id) {
  result <- fred("/release/dates", list(
    release_id = release_id, sort_order = "desc", limit = 40,
    include_release_dates_with_no_data = "true"
  ))$release_dates
  as.Date(result$date)
}

fetch_mbta <- function(start) {
  pages <- list()
  offset <- 0
  repeat {
    page <- http_json(paste0(urls$massdot, "/query"), list(
      where = sprintf("month_of_service >= DATE '%s'", format(start)),
      outFields = "month_of_service,daytype,daycount,route_or_line,ridership_total,ridership_average",
      orderByFields = "ObjectId", resultOffset = offset, returnGeometry = "false", f = "json"
    ))
    if (!is.null(page$error)) stop("MassDOT rejected the query", call. = FALSE)
    rows <- page$features$attributes
    if (is.null(rows) || !NROW(rows)) break
    pages[[length(pages) + 1]] <- rows
    offset <- offset + nrow(rows)
    if (!isTRUE(page$exceededTransferLimit)) break
  }
  if (!length(pages)) stop("MassDOT returned no rows", call. = FALSE)
  data <- do.call(rbind, pages)
  local <- as.POSIXct(data$month_of_service / 1000, origin = "1970-01-01", tz = "America/New_York")
  data$month <- as.Date(format(local, "%Y-%m-01"))
  info <- http_json(urls$massdot, list(f = "json"))
  edited <- info$editingInfo$dataLastEditDate
  if (is.null(edited)) edited <- info$editingInfo$lastEditDate
  edited <- as.POSIXct(edited / 1000, origin = "1970-01-01", tz = "America/New_York")
  list(data = data, updated = as.Date(format(edited, "%Y-%m-%d")))
}

fetch_peers <- function(start) {
  ids <- paste0("'", peer_agencies$ntd_id, "'", collapse = ",")
  data <- http_json(urls$ntd_data, list(
    `$select` = "ntd_id,mode,date,sum(upt) AS trips",
    `$where` = sprintf("date >= '%sT00:00:00.000' AND ntd_id in(%s)", format(start), ids),
    `$group` = "ntd_id,mode,date", `$limit` = 5000
  ))
  if (!NROW(data)) stop("the National Transit Database returned no rows", call. = FALSE)
  data$date <- as.Date(substr(data$date, 1, 10))
  data$trips <- as.numeric(data$trips)
  data <- data[!is.na(data$trips), ]
  edited <- http_json(urls$ntd_info)$rowsUpdatedAt
  edited <- as.POSIXct(edited, origin = "1970-01-01", tz = "America/New_York")
  list(data = data, updated = as.Date(format(edited, "%Y-%m-%d")))
}

fetch_publications <- function() {
  parse_publications(http_text(urls$umass))
}

parse_publications <- function(html) {
  pattern <- "\\b(JAN|FEB|MAR|APR|MAY|JUN|JUL|AUG|SEP|OCT|NOV|DEC)[A-Z]*\\.?\\s+(20[0-9]{2})\\b"
  page <- xml2::read_html(html)
  links <- xml2::xml_find_all(page, "//a[contains(@href, '/donahue/publications/')]")
  href <- sub("[?#].*$", "", xml2::xml_attr(links, "href"))
  text <- trimws(gsub("\\s+", " ", xml2::xml_text(links)))
  keep <- nzchar(text) & grepl("/donahue/publications/[^/]+/?$", href)
  links <- links[keep]
  href <- href[keep]
  text <- text[keep]
  find_date <- function(node, address) {
    current <- node
    for (level in 1:6) {
      current <- xml2::xml_parent(current)
      if (inherits(current, "xml_missing") || !length(current)) break
      inside <- xml2::xml_attr(xml2::xml_find_all(current, ".//a[contains(@href, '/donahue/publications/')]"), "href")
      if (length(unique(sub("[?#].*$", "", inside))) > 1) break
      found <- regmatches(xml2::xml_text(current), regexpr(pattern, xml2::xml_text(current), ignore.case = TRUE))
      if (length(found)) return(found)
    }
    before <- xml2::xml_text(xml2::xml_find_all(node, "preceding::text()[normalize-space()]"))
    before <- before[grepl(pattern, before, ignore.case = TRUE)]
    if (!length(before)) return(NA_character_)
    regmatches(tail(before, 1), regexpr(pattern, tail(before, 1), ignore.case = TRUE))
  }
  addresses <- unique(href)
  items <- lapply(addresses, function(address) {
    index <- which(href == address)
    best <- index[which.max(nchar(text[index]))]
    found <- find_date(links[[best]], address)
    parts <- regmatches(found, regexec(pattern, found, ignore.case = TRUE))[[1]]
    month <- if (length(parts) == 3) match(toupper(parts[2]), toupper(month.abb)) else NA
    data.frame(
      title = text[best],
      url = if (startsWith(address, "/")) paste0("https://www.umass.edu", address) else address,
      month = if (is.na(month)) as.Date(NA) else as.Date(sprintf("%s-%02d-01", parts[3], month))
    )
  })
  items <- do.call(rbind, items)
  items <- items[!is.na(items$month), ]
  if (is.null(items) || nrow(items) < 3) stop("the UMass page layout may have changed", call. = FALSE)
  items
}
