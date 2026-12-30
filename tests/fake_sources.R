fixture <- function(name) jsonlite::fromJSON(file.path("tests/fixtures", name))
fred_fixture <- fixture("fred.json")
dates_fixture <- fixture("release_dates.json")
mbta_fixture <- fixture("mbta.json")
peers_fixture <- fixture("peers.json")
html_fixture <- paste(readLines("tests/fixtures/publications.html"), collapse = "\n")
test_day <- as.Date("2026-12-30")
broken <- character()

http_text <- function(url, query = list()) {
  if ("umass" %in% broken) stop("umass: HTTP status 503", call. = FALSE)
  html_fixture
}

http_json <- function(url, query = list()) {
  if (startsWith(url, urls$fred)) {
    if ("fred" %in% broken) stop("fred: bad key ", query$api_key, call. = FALSE)
    if (endsWith(url, "/release/dates")) return(list(release_dates = dates_fixture[[as.character(query$release_id)]]))
    if (query$series_id %in% broken) stop("fred: HTTP status 500", call. = FALSE)
    entry <- fred_fixture[[query$series_id]]
    if (endsWith(url, "/observations")) return(list(observations = entry$observations))
    return(list(seriess = data.frame(id = query$series_id, last_updated = entry$last_updated)))
  }
  if (url == paste0(urls$massdot, "/query")) {
    from <- query$resultOffset + 1
    to <- min(from + 49, nrow(mbta_fixture))
    if (from > nrow(mbta_fixture)) return(list(features = list()))
    return(list(
      features = list(attributes = mbta_fixture[from:to, ]),
      exceededTransferLimit = to < nrow(mbta_fixture)
    ))
  }
  if (url == urls$massdot) return(list(editingInfo = list(dataLastEditDate = 1794858410199)))
  if (url == urls$ntd_data) return(peers_fixture)
  if (url == urls$ntd_info) return(list(rowsUpdatedAt = 1796131430))
  stop("unexpected address: ", url)
}
