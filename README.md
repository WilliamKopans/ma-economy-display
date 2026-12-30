# Massachusetts economy display

A web page that rotates through 11 full-screen slides on the Massachusetts economy, with national figures for comparison. GitHub collects the data and hosts the page for free. A Raspberry Pi, or any computer with a browser, shows it on a TV.

## Setup in brief

1. Put these files in a public GitHub repository, including the `.github` folder.
2. Get a free [FRED API key](https://fredaccount.stlouisfed.org/apikeys) and save it as a repository secret named `FRED_API_KEY`.
3. In **Settings > Pages**, set the source to **GitHub Actions**.
4. In **Actions > Update display**, select **Run workflow**.
5. On the Raspberry Pi, run `bash setup.sh https://YOUR-NAME.github.io/YOUR-REPOSITORY/`.

The slides show a gray "Sample data" label until the first successful run replaces the starter figures.

## Files

| Path | Purpose |
|---|---|
| `R/config.R` | Data series, transit agencies, release calendar and headline thresholds |
| `R/fetch.R` | Downloads from FRED, MassDOT, the National Transit Database and UMass |
| `R/slides.R` | Calculations, headlines and notes for each slide |
| `R/update.R` | Runs everything and writes `site/data/display.json` |
| `site/` | The web page |
| `site/config.js` | Display name, seconds per slide and the 45-day limit |
| `pi/setup.sh` | Raspberry Pi setup |
| `tests/` | Tests that run before every update |

## Address options

Add these to the end of the page address:

- `?slide=map` stays on one slide. Names: `comparison`, `output`, `unemployment`, `inflation`, `claims`, `map`, `permits`, `mbta`, `peers`, `research`, `calendar`.
- `?seconds=20` changes the time per slide.
- `?tag=1` previews the 45-day tag on every slide.

With a keyboard, the arrow keys change slides and the space bar pauses.

## Rules built into the code

- Headlines come from fixed rules. A gap of 0.5 points or less in GDP growth counts as "close", and 0.2 points or less in unemployment counts as "in line". Change both in `R/config.R`.
- State and national figures always cover the same period.
- An MBTA month is used only when it covers every day and subway, light rail, bus and commuter rail have all reported.
- A transit comparison month is used only when every agency has reported services that made up at least 95% of its trips a year earlier.
- If a source fails, its slide keeps the last good data, the run is marked as failed and GitHub can email you.
- Data from an earlier period never replaces data from a later one.

## Run it on your own computer

```sh
Rscript -e 'install.packages(c("httr2", "jsonlite", "xml2", "testthat"))'
Rscript tests/run.R
FRED_API_KEY=your-key Rscript R/update.R
python3 -m http.server 8000 -d site
```

Then open `http://localhost:8000`.

## Notices

This product uses the FRED® API but is not endorsed or certified by the Federal Reserve Bank of St. Louis. See the [FRED® API Terms of Use](https://fred.stlouisfed.org/docs/api/terms_of_use.html).

The fonts, Familjen Grotesk and IBM Plex Sans, are included under the licenses in `site/fonts`.
