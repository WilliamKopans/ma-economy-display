source("R/config.R")
source("R/fetch.R")
source("R/slides.R")
source("R/update.R")
source("tests/fake_sources.R")
Sys.setenv(FRED_API_KEY = "test-key-value")

testthat::test_file("tests/test_display.R", env = globalenv(), stop_on_failure = TRUE)
