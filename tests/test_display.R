update_once <- function(output = tempfile(fileext = ".json")) {
  problems <- tempfile()
  suppressMessages(run_update(output, problems, test_day))
  slides <- jsonlite::fromJSON(output, simplifyVector = FALSE)$slides
  names(slides) <- vapply(slides, `[[`, "", "id")
  list(slides = slides, problems = readLines(problems), output = output)
}

test_that("every slide is built with the expected figures", {
  result <- update_once()
  s <- result$slides
  expect_length(result$problems, 0)
  expect_identical(names(s), slide_order)
  expect_identical(vapply(s$comparison$rows, `[[`, "", "ma"), c("4.1%", "+0.4%", "+2.1%", "+4.2%", "+7.1%"))
  expect_identical(vapply(s$comparison$rows, `[[`, "", "us"), c("4.0%", "+0.5%", "+2.3%", "+3.7%", "\u22126.2%"))
  expect_identical(s$output$big, "+2.1%")
  expect_match(s$unemployment$text, "Down from 4.7% a year earlier. The U.S. rate is 4.0%", fixed = TRUE)
  expect_match(s$unemployment$note, "October 2025 not published")
  expect_identical(s$inflation$big, "4.2%")
  expect_identical(s$claims$big, "7,583")
  expect_match(s$claims$text, "Down 11% from 8,517", fixed = TRUE)
  expect_identical(s$permits$big, "4,059")
  expect_match(s$permits$text, "Up 15% from 3,544", fixed = TRUE)
  expect_identical(s$map$title, "Unemployment is highest in Hampden County")
  expect_identical(s$mbta$title, "The MBTA carried 25.5 million trips in September")
  expect_match(s$mbta$text, "Up 8.7% from a year earlier in MassDOT data. Federal data show a 3.0% rise.", fixed = TRUE)
  expect_match(s$mbta$note, "October is incomplete")
  expect_identical(s$mbta$updated, "2026-11-16")
  expect_match(s$peers$title, "fifth among six")
  expect_identical(s$peers$updated, "2026-12-01")
  expect_identical(s$research$items[[1]]$month, "December 2026")
  expect_match(s$research$items[[1]]$title, "R&D in Massachusetts")
  expect_identical(s$calendar$rows[[1]]$about, "November data")
  expect_match(s$calendar$note, "not endorsed or certified")
})

test_that("a failed source keeps the last good slide", {
  good <- update_once()
  broken <<- c("umass", "MAICLAIMS", "MASUFF5URN")
  on.exit(broken <<- character())
  after <- update_once(good$output)
  expect_length(after$slides, 11)
  expect_identical(after$slides$claims, good$slides$claims)
  expect_identical(after$slides$map, good$slides$map)
  expect_identical(after$slides$research, good$slides$research)
  expect_true(any(grepl("MAICLAIMS", after$problems)))
})

test_that("the key never appears in the problem list", {
  broken <<- "fred"
  on.exit(broken <<- character())
  result <- update_once()
  expect_gt(length(result$problems), 0)
  expect_false(any(grepl("test-key-value", result$problems)))
})

test_that("older data never replaces newer data", {
  good <- update_once()
  saved <- fred_fixture
  on.exit(fred_fixture <<- saved)
  rows <- fred_fixture$MAICLAIMS$observations
  fred_fixture$MAICLAIMS$observations <<- head(rows, -1)
  after <- update_once(good$output)
  expect_identical(after$slides$claims, good$slides$claims)
  expect_true(any(grepl("earlier period", after$problems)))
})

test_that("headlines follow the numbers", {
  make <- function(...) {
    data <- data.frame(date = seq(as.Date("2025-01-01"), by = "month", length.out = 24), value = c(...))
    list(id = "x", data = data, updated = test_day)
  }
  title <- function(ma, us) build_unemployment(list(
    ma_unemployment = make(rep(ma, 24)), us_unemployment = make(rep(us, 24))
  ))$title
  expect_match(title(4, 4), "is in line")
  expect_match(title(5, 4), "above")
  expect_match(title(3, 4), "below")
  expect_match(build_permits(list(ma_permits = make(rep(1000, 12), rep(700, 12))))$title, "fewer")
  expect_match(build_permits(list(ma_permits = make(rep(1000, 24))))$title, "about as many")
  expect_identical(signed(-0.04), "0.0%")
})

test_that("a changed UMass page is reported", {
  expect_error(parse_publications("<html><body><p>Moved</p></body></html>"), "layout")
  flat <- gsub("</?(article|div)>", "", html_fixture)
  expect_identical(format(parse_publications(flat)$month[1:2]), c("2026-12-01", "2026-11-01"))
})

test_that("a new UMass item is dated when first seen", {
  old <- build_research(parse_publications(html_fixture), NULL, test_day)
  items <- parse_publications(html_fixture)
  fresh <- rbind(data.frame(title = "New paper", url = "https://x/new", month = as.Date("2027-01-01")), items)
  expect_identical(build_research(fresh, old, as.Date("2027-01-20"))$updated, "2027-01-20")
})

test_that("the calendar falls back to the published schedule", {
  empty <- rep(list(as.Date(character())), nrow(release_calendar))
  backup <- build_calendar(empty, test_day)
  shown <- vapply(backup$rows[1:5], `[[`, "", "date")
  expect_identical(shown, c("2027-01-05", "2027-01-08", "2027-01-13", "2027-01-26", "2027-01-28"))
  expect_identical(backup$updated, "2026-12-30")
  expect_identical(build_calendar(NULL, test_day)$rows, backup$rows)
  march <- build_calendar(empty, as.Date("2027-03-14"))
  names <- vapply(march$rows, function(r) paste(r$date, r$about), "")
  expect_true(all(c("2027-03-15 January data", "2027-03-30 February data") %in% names))
})

test_that("a date moved by FRED replaces the published one", {
  dates <- rep(list(as.Date(character())), nrow(release_calendar))
  dates[[2]] <- as.Date("2027-01-15")
  rows <- build_calendar(dates, test_day)$rows
  jobs <- Filter(function(r) r$name == "National jobs report", rows)
  expect_identical(vapply(jobs[1:2], `[[`, "", "date"), c("2027-01-15", "2027-02-05"))
})
