eastern_today <- function() as.Date(format(Sys.time(), "%Y-%m-%d", tz = "America/New_York"))

shift_months <- function(date, months) {
  parts <- as.POSIXlt(date)
  parts$mon <- parts$mon + months
  as.Date(parts)
}

value_at <- function(series, date) {
  found <- series$data$value[match(date, series$data$date)]
  if (is.null(found)) NA_real_ else found
}

yearly_change <- function(series, date) {
  (value_at(series, date) / value_at(series, shift_months(date, -12)) - 1) * 100
}

latest_shared <- function(a, b, yearly = FALSE) {
  dates <- intersect(as.character(a$data$date), as.character(b$data$date))
  dates <- as.Date(dates)
  if (yearly) dates <- dates[!is.na(yearly_change(a, dates)) & !is.na(yearly_change(b, dates))]
  if (!length(dates)) stop("no shared period for ", a$id, " and ", b$id, call. = FALSE)
  max(dates)
}

month_name <- function(date) month.name[as.integer(format(date, "%m"))]
month_year <- function(date) paste(month_name(date), format(date, "%Y"))
short_month <- function(date) paste(month.abb[as.integer(format(date, "%m"))], format(date, "%Y"))
quarter_of <- function(date) (as.integer(format(date, "%m")) - 1) %/% 3 + 1
quarter_name <- function(date) paste(c("First", "Second", "Third", "Fourth")[quarter_of(date)], "quarter")
percent <- function(x) sprintf("%.1f%%", x)

signed <- function(x) {
  rounded <- round(x, 1)
  prefix <- if (rounded > 0) "+" else if (rounded < 0) "\u2212" else ""
  sprintf("%s%.1f%%", prefix, abs(rounded))
}

whole <- function(x) format(round(x), big.mark = ",", trim = TRUE, scientific = FALSE)

pace <- function(gap) {
  if (abs(gap) <= close_gap) "at close to" else if (gap > 0) "faster than" else "more slowly than"
}

in_range <- function(x, low, high, label) {
  if (!length(x) || any(is.na(x)) || any(x < low | x > high)) {
    stop(label, " is outside its expected range", call. = FALSE)
  }
  invisible(x)
}

line_series <- function(name, color, values) {
  list(name = name, color = color, values = as.list(ifelse(is.na(values), NA, round(values, 4))))
}

scale_for <- function(values, label, zero = FALSE, count = 3) {
  ticks <- pretty(if (zero) c(0, values) else values, n = count)
  list(min = min(ticks), max = max(ticks), ticks = lapply(ticks, function(t) list(at = t, text = label(t))))
}

three_labels <- function(dates, label) {
  middle <- (length(dates) + 1) %/% 2
  list(
    list(at = 0, text = label(dates[1]), align = "left"),
    list(at = (middle - 1) / (length(dates) - 1), text = label(dates[middle]), align = "center"),
    list(at = 1, text = label(dates[length(dates)]), align = "right")
  )
}

scale_note <- function(scale, unit = "") {
  if (scale$min == 0) "" else sprintf(" Scale starts at %s%s.", format(scale$min), unit)
}

slide <- function(id, type, title, source, updated, note, period, ..., updated_label = "Updated") {
  if (is.na(updated)) stop("no update date for ", id, call. = FALSE)
  list(
    id = id, type = type, title = title, source = source, updated = format(updated),
    updated_label = updated_label, note = note, period = format(period), sample = FALSE, ...
  )
}

build_comparison <- function(s) {
  unemployment <- latest_shared(s$ma_unemployment, s$us_unemployment)
  row <- function(label, a, b, period = month_name, suffix = "") {
    date <- latest_shared(a, b, yearly = TRUE)
    list(
      label = label, period = paste0(period(date), suffix),
      ma = signed(yearly_change(a, date)), us = signed(yearly_change(b, date))
    )
  }
  gdp <- latest_shared(s$ma_gdp, s$us_gdp, yearly = TRUE)
  growth <- yearly_change(s$ma_gdp, gdp)
  in_range(growth, -40, 40, "State GDP growth")
  title <- if (growth < 0) {
    "The Massachusetts economy is smaller than a year ago"
  } else {
    paste("Massachusetts is growing", pace(growth - yearly_change(s$us_gdp, gdp)), "the national pace")
  }
  used <- s[c(
    "ma_unemployment", "us_unemployment", "ma_jobs", "us_jobs", "ma_gdp", "us_gdp",
    "boston_prices", "us_prices", "ma_applications", "us_applications"
  )]
  slide(
    "comparison", "table", title, "BLS, BEA and Census Bureau, via FRED",
    min(do.call(c, lapply(unname(used), `[[`, "updated"))),
    "Latest figures are preliminary and may be revised. Each row uses the latest period available for both.",
    unemployment, updated_label = "Oldest source updated",
    rows = list(
      list(
        label = "Unemployment rate", period = month_name(unemployment),
        ma = percent(value_at(s$ma_unemployment, unemployment)),
        us = percent(value_at(s$us_unemployment, unemployment))
      ),
      row("Jobs, past 12 months", s$ma_jobs, s$us_jobs),
      row("Real GDP, past 12 months", s$ma_gdp, s$us_gdp, quarter_name),
      row("Consumer prices, past 12 months", s$boston_prices, s$us_prices, suffix = ", Boston area"),
      row("Business applications, past 12 months", s$ma_applications, s$us_applications)
    )
  )
}

build_output <- function(s) {
  latest <- latest_shared(s$ma_gdp, s$us_gdp, yearly = TRUE)
  dates <- do.call(c, lapply(5:0, function(q) shift_months(latest, -3 * q)))
  index <- function(series) value_at(series, dates) / value_at(series, dates[1]) * 100
  ma <- index(s$ma_gdp)
  us <- index(s$us_gdp)
  in_range(c(ma, us), 50, 150, "The GDP index")
  growth <- yearly_change(s$ma_gdp, latest)
  national <- yearly_change(s$us_gdp, latest)
  gap <- round(growth, 1) - round(national, 1)
  size <- if (abs(gap) <= close_gap) "a little " else ""
  title <- if (growth < 0) {
    "State output is lower than a year ago"
  } else if (gap == 0) {
    "State output is growing as fast as the nation\u2019s"
  } else {
    paste0(
      "State output is growing, ", size,
      if (gap > 0) "faster than the nation\u2019s" else "more slowly than the nation\u2019s"
    )
  }
  label <- function(d) paste0(format(d, "%Y"), " Q", quarter_of(d))
  scale <- scale_for(c(ma, us), function(t) format(t))
  verb <- if (national >= 0) "grew" else "shrank"
  slide(
    "output", "chart", title, "Bureau of Economic Analysis (BEA), via FRED", s$ma_gdp$updated,
    paste0("Inflation-adjusted, seasonally adjusted. ", label(dates[1]), " = 100.", scale_note(scale)),
    latest,
    big = signed(growth), label = "Massachusetts real GDP, past year",
    text = sprintf("The U.S. %s %s over the same four quarters.", verb, percent(abs(national))),
    chart = list(
      kind = "line", scale = scale, x = three_labels(dates, label),
      series = list(line_series("United States", "gray", us), line_series("Massachusetts", "blue", ma))
    )
  )
}

build_unemployment <- function(s) {
  latest <- latest_shared(s$ma_unemployment, s$us_unemployment)
  first <- as.Date(sprintf("%d-01-01", as.integer(format(latest, "%Y")) - 3))
  dates <- seq(first, latest, by = "month")
  ma <- value_at(s$ma_unemployment, dates)
  us <- value_at(s$us_unemployment, dates)
  now <- tail(ma, 1)
  national <- tail(us, 1)
  in_range(c(now, national), 0.5, 30, "The unemployment rate")
  gap <- round(now - national, 1)
  recent <- round(tail(ma - us, 13), 1)
  title <- if (abs(gap) <= rate_gap) {
    if (any(abs(recent) > rate_gap, na.rm = TRUE)) {
      "Massachusetts unemployment is back in line with the nation"
    } else {
      "Massachusetts unemployment is in line with the nation"
    }
  } else if (gap > 0) {
    "Massachusetts unemployment is above the national rate"
  } else {
    "Massachusetts unemployment is below the national rate"
  }
  before <- value_at(s$ma_unemployment, shift_months(latest, -12))
  history <- if (is.na(before)) {
    ""
  } else if (round(before, 1) == round(now, 1)) {
    "Unchanged from a year earlier. "
  } else {
    sprintf("%s from %s a year earlier. ", if (before > now) "Down" else "Up", percent(before))
  }
  missing <- dates[is.na(ma) | is.na(us)]
  gaps <- if (length(missing)) sprintf(" %s not published.", paste(month_year(missing), collapse = ", ")) else ""
  scale <- scale_for(c(ma, us)[!is.na(c(ma, us))], function(t) paste0(format(t), "%"), count = 2)
  januaries <- which(format(dates, "%m") == "01")
  slide(
    "unemployment", "chart", title, "Bureau of Labor Statistics (BLS), via FRED", s$ma_unemployment$updated,
    paste0("Seasonally adjusted, ", month_name(latest), " preliminary.", gaps, scale_note(scale, "%")),
    latest,
    big = percent(now), label = paste0("Massachusetts, ", month_name(latest)),
    text = paste0(history, "The U.S. rate is ", percent(national), "."),
    chart = list(
      kind = "line", scale = scale,
      x = lapply(januaries, function(i) list(
        at = (i - 1) / (length(dates) - 1), text = format(dates[i], "%Y"), align = "left"
      )),
      series = list(line_series("United States", "gray", us), line_series("Massachusetts", "blue", ma))
    )
  )
}

build_inflation <- function(s) {
  latest <- latest_shared(s$boston_prices, s$us_prices, yearly = TRUE)
  first <- as.Date(sprintf("%d-01-01", as.integer(format(latest, "%Y")) - 1))
  dates <- s$boston_prices$data$date
  dates <- dates[dates >= first & dates <= latest]
  boston <- yearly_change(s$boston_prices, dates)
  us <- yearly_change(s$us_prices, dates)
  now <- tail(boston, 1)
  national <- tail(us, 1)
  in_range(c(now, national), -10, 25, "Inflation")
  gap <- round(now, 1) - round(national, 1)
  title <- if (gap == 0) {
    "Boston-area inflation matches the national rate"
  } else {
    paste("Boston-area inflation is", if (gap > 0) "above" else "below", "the national rate")
  }
  scale <- scale_for(c(boston, us)[!is.na(c(boston, us))], function(t) paste0(format(t), "%"), zero = TRUE, count = 3)
  slide(
    "inflation", "chart", title, "Bureau of Labor Statistics (BLS), via FRED", s$boston_prices$updated,
    "Not seasonally adjusted. Boston figures come out every other month and vary more.", latest,
    big = sub("-", "\u2212", percent(now)), label = paste0("Boston area, ", month_name(latest)),
    text = sprintf("Consumer prices over the past 12 months. The U.S. rate was %s.", sub("-", "\u2212", percent(national))),
    chart = list(
      kind = "line", scale = scale, x = three_labels(dates, short_month),
      series = list(line_series("United States", "gray", us), line_series("Boston area", "blue", boston))
    )
  )
}

build_claims <- function(s) {
  data <- tail(s$ma_claims$data, 64)
  latest <- tail(data, 1)
  in_range(latest$value, 100, 500000, "Weekly claims")
  before <- s$ma_claims$data$value[s$ma_claims$data$date == latest$date - 364]
  if (!length(before)) stop("no claims figure for a year earlier", call. = FALSE)
  change <- (latest$value / before - 1) * 100
  title <- if (abs(change) < 3) {
    "New unemployment claims are close to last year\u2019s level"
  } else {
    paste("New unemployment claims are running", if (change < 0) "below" else "above", "last year\u2019s level")
  }
  slide(
    "claims", "chart", title, "U.S. Department of Labor, via FRED", s$ma_claims$updated,
    "Not seasonally adjusted: claims rise every winter. The latest week may be revised.", latest$date,
    big = whole(latest$value), label = paste("Week ending", format(latest$date, "%b"), as.integer(format(latest$date, "%d"))),
    text = sprintf(
      "%s %.0f%% from %s in the same week last year.",
      if (change < 0) "Down" else "Up", abs(change), whole(before)
    ),
    chart = list(
      kind = "line", scale = scale_for(data$value, whole, zero = TRUE, count = 2),
      x = three_labels(data$date, short_month),
      series = list(line_series("", "blue", data$value))
    )
  )
}

build_map <- function(counties) {
  common <- Reduce(intersect, lapply(counties, function(x) as.character(x$data$date)))
  latest <- max(as.Date(common))
  rates <- vapply(counties, value_at, numeric(1), date = latest)
  in_range(rates, 0.5, 40, "A county rate")
  rates <- round(rates, 1)
  top <- names(rates)[rates == max(rates)]
  low <- names(rates)[rates == min(rates)]
  where <- if (length(top) == 1) {
    paste("in", top, "County")
  } else if (length(top) == 2) {
    paste("in", top[1], "and", top[2], "counties")
  } else {
    sprintf("in %d counties, at %s", length(top), percent(max(rates)))
  }
  breaks <- unique(round(stats::quantile(rates, c(0.25, 0.5, 0.75), type = 1, names = FALSE), 1))
  breaks <- breaks[breaks < max(rates)]
  level <- vapply(rates, function(r) sum(r > breaks + 1e-9), numeric(1))
  count <- length(breaks) + 1
  shade <- if (count == 1) 3 else round((seq_len(count) - 1) * 3 / (count - 1)) + 1
  legend <- lapply(rev(seq_len(count)), function(k) {
    low_edge <- if (k == 1) NA else breaks[k - 1] + 0.1
    text <- if (count == 1) {
      percent(max(rates))
    } else if (k == 1) {
      paste(percent(breaks[1]), "or less")
    } else if (k == count) {
      paste("Above", percent(breaks[count - 1]))
    } else if (abs(low_edge - breaks[k]) < 0.05) {
      percent(breaks[k])
    } else {
      paste(percent(low_edge), "to", percent(breaks[k]))
    }
    list(shade = shade[k], text = text)
  })
  list_names <- function(x) if (length(x) > 2) paste(length(x), "counties") else paste(x, collapse = " and ")
  slide(
    "map", "map", paste("Unemployment is highest", where),
    "Bureau of Labor Statistics (BLS), via FRED",
    min(do.call(c, lapply(unname(counties), `[[`, "updated"))),
    paste0(month_year(latest), ", the latest by county. Not seasonally adjusted, so not comparable with the state rate."),
    latest,
    highest = list(name = list_names(top), value = percent(max(rates))),
    lowest = list(name = list_names(low), value = percent(min(rates))),
    counties = lapply(names(rates), function(n) list(
      name = n, value = sprintf("%.1f", rates[[n]]), shade = shade[level[[n]] + 1]
    )),
    legend = legend
  )
}

build_permits <- function(s) {
  latest <- max(s$ma_permits$data$date)
  first <- as.Date(sprintf("%d-01-01", as.integer(format(latest, "%Y")) - 1))
  dates <- seq(first, latest, by = "month")
  values <- value_at(s$ma_permits, dates)
  recent <- do.call(c, lapply(2:0, function(m) shift_months(latest, -m)))
  earlier <- shift_months(recent, -12)
  now <- sum(value_at(s$ma_permits, recent))
  before <- sum(value_at(s$ma_permits, earlier))
  in_range(c(now, before), 50, 50000, "Three-month permits")
  change <- (now / before - 1) * 100
  title <- if (abs(change) < 2) {
    "Massachusetts is permitting about as many homes as a year ago"
  } else {
    paste("Massachusetts is permitting", if (change > 0) "more" else "fewer", "homes than a year ago")
  }
  years <- which(format(dates, "%m") == "01")
  slide(
    "permits", "chart", title, "Census Bureau, via FRED", s$ma_permits$updated,
    "Seasonally adjusted. Monthly figures vary widely, so three-month totals are compared.", latest,
    big = whole(now), label = paste0("Homes permitted, ", month_name(recent[1]), " to ", month_name(latest)),
    text = sprintf(
      "%s %.0f%% from %s in the same months a year earlier.",
      if (change > 0) "Up" else "Down", abs(change), whole(before)
    ),
    chart = list(
      kind = "bar", scale = scale_for(values[!is.na(values)], whole, zero = TRUE, count = 2),
      x = lapply(years, function(i) list(at = (i - 1) / length(dates), text = format(dates[i], "%Y"), align = "left")),
      values = as.list(round(values)), highlight = as.list(dates %in% c(recent, earlier))
    )
  )
}

mbta_services <- c("Heavy Rail", "Light Rail", "All Bus", "Commuter Rail", "Ferry", "The RIDE")
mbta_core <- c("Heavy Rail", "Light Rail", "All Bus", "Commuter Rail")

build_mbta <- function(mbta, peers = NULL) {
  data <- mbta$data
  totals <- data[data$daytype == "Total" & data$route_or_line %in% mbta_services, ]
  complete <- function(month) {
    rows <- totals[totals$month == month, ]
    days <- as.integer(shift_months(month, 1) - month)
    all(mbta_core %in% rows$route_or_line) && all(rows$daycount[rows$route_or_line %in% mbta_core] >= days)
  }
  months <- sort(unique(totals$month))
  finished <- months[vapply(as.list(months), complete, logical(1))]
  if (!length(finished)) stop("MassDOT has no complete month", call. = FALSE)
  latest <- max(finished)
  before <- shift_months(latest, -12)
  if (!before %in% finished) stop("MassDOT has no complete month a year earlier", call. = FALSE)
  trips <- function(month) {
    rows <- totals[totals$month == month, ]
    if (anyDuplicated(rows$route_or_line)) stop("MassDOT has duplicate rows", call. = FALSE)
    sum(rows$ridership_total)
  }
  now <- trips(latest)
  in_range(now, 1e6, 1e8, "Monthly MBTA trips")
  change <- (now / trips(before) - 1) * 100
  dates <- seq(before, latest, by = "month")
  weekday <- function(service) {
    rows <- data[data$daytype == "Weekday" & data$route_or_line == service, ]
    rows$ridership_average[match(dates, rows$month)]
  }
  lines <- list(
    line_series("Commuter rail", "gray", weekday("Commuter Rail")),
    line_series("Light rail", "white", weekday("Light Rail")),
    line_series("Bus", "orange", weekday("All Bus")),
    line_series("Subway", "blue", weekday("Heavy Rail"))
  )
  values <- unlist(lapply(lines, `[[`, "values"))
  move <- function(x) if (round(x, 1) >= 0) "rise" else "fall"
  federal <- ""
  national_count <- if (is.null(peers)) NA_real_ else peers$boston(latest)
  if (!is.na(national_count)) {
    federal <- sprintf(" Federal data show a %s %s.", percent(abs(national_count)), move(national_count))
  }
  later <- months[months > latest]
  pending <- if (length(later)) sprintf(" %s is incomplete.", month_name(max(later))) else ""
  size <- sprintf("%.1f", now / 1e6)
  slide(
    "mbta", "chart", sprintf("The MBTA carried %s million trips in %s", size, month_name(latest)),
    "MassDOT open data", mbta$updated,
    paste0("Preliminary. Lines show average weekday boardings.", pending), latest,
    big = paste0(size, "M"), label = paste("Trips in", month_name(latest)),
    text = sprintf(
      "%s %s from a year earlier in MassDOT data.%s",
      if (change >= 0) "Up" else "Down", percent(abs(change)), federal
    ),
    chart = list(
      kind = "line",
      scale = scale_for(values[!is.na(values)], function(t) if (t == 0) "0" else paste0(t / 1000, "k"), zero = TRUE, count = 2),
      x = three_labels(dates, short_month), series = lines
    )
  )
}

peer_growth <- function(peers) {
  data <- peers$data
  trips <- function(id, month) {
    rows <- data[data$ntd_id == id & data$date == month, ]
    tapply(rows$trips, rows$mode, sum)
  }
  complete <- function(month) {
    all(vapply(peer_agencies$ntd_id, function(id) {
      now <- trips(id, month)
      before <- trips(id, shift_months(month, -12))
      reported <- names(now)[now > 0]
      length(before) > 0 && sum(before[names(before) %in% reported]) >= 0.95 * sum(before)
    }, logical(1)))
  }
  months <- rev(sort(unique(data$date)))
  latest <- NULL
  for (i in seq_along(months)) {
    if (complete(months[i])) {
      latest <- months[i]
      break
    }
  }
  if (is.null(latest)) stop("no month is complete for every transit agency", call. = FALSE)
  change <- vapply(peer_agencies$ntd_id, function(id) {
    (sum(trips(id, latest)) / sum(trips(id, shift_months(latest, -12))) - 1) * 100
  }, numeric(1))
  in_range(change, -95, 500, "Transit growth")
  boston <- function(month) {
    if (month > latest) return(NA_real_)
    before <- trips("10003", shift_months(month, -12))
    now <- trips("10003", month)
    if (!length(before) || !length(now)) return(NA_real_)
    (sum(now) / sum(before) - 1) * 100
  }
  list(latest = latest, change = unname(change), boston = boston, updated = peers$updated)
}

build_peers <- function(growth) {
  data <- cbind(peer_agencies, change = growth$change)
  data <- data[order(-data$change), ]
  shown <- round(data$change, 1)
  boston <- shown[data$city == "Boston"]
  rank <- sum(shown > boston) + 1
  words <- c("first", "second", "third", "fourth", "fifth", "last")
  tied <- if (sum(shown == boston) > 1) "is tied for " else "ranks "
  title <- sprintf(
    "Boston transit growth %s%s among %s large systems", tied, words[rank],
    c("one", "two", "three", "four", "five", "six")[nrow(data)]
  )
  month <- growth$latest
  slide(
    "peers", "bars", title, "National Transit Database (FTA)", growth$updated,
    sprintf(
      "Trips in %s against %s. One year of change; service levels also differ.",
      month_year(month), month_year(shift_months(month, -12))
    ),
    month,
    bars = lapply(seq_len(nrow(data)), function(i) list(
      city = data$city[i], agency = data$agency[i], value = round(data$change[i], 2),
      text = signed(data$change[i]), focus = data$city[i] == "Boston"
    ))
  )
}

shorten <- function(text, limit = 95) {
  if (nchar(text) <= limit) return(text)
  paste0(sub("[[:punct:]]*\\s+\\S*$", "", substr(text, 1, limit)), "\u2026")
}

build_research <- function(items, previous = NULL, today = eastern_today()) {
  items <- items[order(-as.numeric(items$month), seq_len(nrow(items))), ]
  items <- head(items, 3)
  known <- list()
  for (item in previous$items) known[[item$url]] <- item$first_seen
  first_seen <- vapply(seq_len(nrow(items)), function(i) {
    seen <- known[[items$url[i]]]
    if (!is.null(seen)) seen else if (length(known)) format(today) else format(items$month[i])
  }, character(1))
  slide(
    "research", "research", "New research from the UMass Donahue Institute",
    "UMass Donahue Institute website", as.Date(max(first_seen)), "umass.edu/donahue/publications",
    items$month[1], updated_label = "Newest item",
    updated_text = month_year(items$month[1]),
    items = lapply(seq_len(nrow(items)), function(i) list(
      title = shorten(items$title[i]), url = items$url[i],
      month = month_year(items$month[i]), first_seen = first_seen[i]
    ))
  )
}

read_schedule <- function(path = schedule_file) {
  schedule <- utils::read.csv(path, colClasses = c("character", "integer", "character"))
  schedule$date <- as.Date(schedule$date)
  schedule
}

build_calendar <- function(dates = NULL, today = eastern_today(), schedule = read_schedule()) {
  rows <- lapply(seq_len(nrow(release_calendar)), function(i) {
    entry <- release_calendar[i, ]
    planned <- schedule[schedule$release_id == entry$release_id, ]
    listed <- if (is.null(dates)) as.Date(character()) else dates[[i]]
    listed <- sort(unique(listed[listed >= today]))
    backup <- planned$date[planned$date >= today]
    if (length(listed)) backup <- backup[backup > max(listed)]
    upcoming <- c(listed, backup)
    if (!length(upcoming)) return(NULL)
    from_file <- rep(c(FALSE, TRUE), c(length(listed), length(backup)))
    about <- vapply(as.list(upcoming), function(d) {
      match <- which(planned$date == d)
      if (length(match)) return(planned$about[match[1]])
      month <- as.Date(format(d, "%Y-%m-01"))
      if (entry$period == "quarter") return(quarter_name(shift_months(month, -3)))
      paste(month_name(shift_months(month, -entry$lag)), "data")
    }, character(1))
    data.frame(date = upcoming, name = entry$name, about = about, from_file = from_file)
  })
  rows <- do.call(rbind, rows)
  if (is.null(rows) || nrow(rows) < 3) stop("R/schedule.csv needs new release dates", call. = FALSE)
  rows <- head(rows[order(rows$date), ], 12)
  checked <- if (any(head(rows$from_file, 5))) min(schedule_checked, today) else today
  slide(
    "calendar", "calendar", "Coming up", "BLS and BEA release schedules", checked,
    paste(
      "Dates can change. This product uses the FRED\u00ae API but is not endorsed or certified",
      "by the Federal Reserve Bank of St. Louis."
    ),
    today, updated_label = "Checked",
    rows = lapply(seq_len(nrow(rows)), function(i) list(
      date = format(rows$date[i]), name = rows$name[i], about = rows$about[i]
    ))
  )
}
