fred_ids <- list(
  ma_unemployment = "MAUR",
  us_unemployment = "UNRATE",
  ma_jobs = "MANA",
  us_jobs = "PAYEMS",
  ma_gdp = "MARQGSP",
  us_gdp = "GDPC1",
  boston_prices = "CUURA103SA0",
  us_prices = "CPIAUCNS",
  ma_applications = "BABATOTALSAMA",
  us_applications = "BABATOTALSAUS",
  ma_claims = "MAICLAIMS",
  ma_permits = "MABPPRIVSA"
)

county_ids <- c(
  Barnstable = "MABARN1URN",
  Berkshire = "MABERK2URN",
  Bristol = "MABRIS5URN",
  Dukes = "MADUKE7URN",
  Essex = "MAESSE9URN",
  Franklin = "MAFRAN1URN",
  Hampden = "MAHAMP0URN",
  Hampshire = "MAHAMP5URN",
  Middlesex = "MAMIDD7URN",
  Nantucket = "MANANT9URN",
  Norfolk = "MANORF1URN",
  Plymouth = "MAPLYM3URN",
  Suffolk = "MASUFF5URN",
  Worcester = "MAWORC7URN"
)

peer_agencies <- data.frame(
  ntd_id = c("10003", "20008", "30019", "30030", "50066", "90003"),
  city = c("Boston", "New York City", "Philadelphia", "Washington", "Chicago", "San Francisco Bay"),
  agency = c("MBTA", "NYC Transit", "SEPTA", "WMATA", "CTA", "BART")
)

release_calendar <- data.frame(
  release_id = c(192, 50, 10, 112, 53, 11),
  name = c(
    "Job openings", "National jobs report", "Consumer prices",
    "State jobs and unemployment", "Gross domestic product", "Employment costs"
  ),
  period = c("month", "month", "month", "month", "quarter", "quarter"),
  lag = c(2, 1, 1, 1, 1, 1)
)

schedule_file <- normalizePath("R/schedule.csv")
schedule_checked <- as.Date("2026-12-30")

urls <- list(
  fred = "https://api.stlouisfed.org/fred",
  massdot = "https://services1.arcgis.com/ceiitspzDAHrdGO1/arcgis/rest/services/NTD_Reporting/FeatureServer/0",
  ntd_data = "https://data.transportation.gov/resource/8bui-9xvu.json",
  ntd_info = "https://data.transportation.gov/api/views/8bui-9xvu.json",
  umass = "https://www.umass.edu/donahue/publications"
)

close_gap <- 0.5
rate_gap <- 0.2
