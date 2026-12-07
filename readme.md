# European Football Forecast

Twelve domestic leagues (including the Eredivisie, Belgian Pro League, Liga Portugal, Turkish Süper Lig, Danish Superliga, Greek Super League, and Norwegian Eliteserien) and the Champions League, Europa League, and Conference League. One pooled European model supplies match probabilities and season simulations. Its only match-performance input is net xG on target (home xGOT minus away xGOT) from completed matches; FotMob ratings are not used. The Shiny app is still `app.R`.

## How it's updated

The data collection and forecasting run in a separate working copy. After each forecast, the app and the files it reads are copied here and pushed, and the Posit Connect app redeploys from this repository. This repository holds only what the app needs to run. To view it locally, open this folder in RStudio and run `shiny::runApp(".")`. The app never re-runs the forecast. `forecast.R` is included because the app loads its competition list and helper functions.

## Open

| File in `data/` | What it contains |
| --- | --- |
| `latest_match_probabilities.csv` | One row per forecastable fixture with the competition, teams, UTC and Eastern kickoff, three probabilities on a 0–100 scale, and generation time. The app shows the next matchday subset. |
| `season_projections.csv` | One row per team and competition. League and UEFA fields differ, so some columns are blank. |
| `europe_match_data.csv` | The combined source of truth for fixture identities, match status, results, and training features. |
| `match_status_overrides.csv` | Reviewed exceptions, including the suspended Rayo Vallecano–Athletic Club match. Not an ordinary output. |

`data/internal/forecast_state.rds` holds the verified fit, ratings, model diagnostics, and app metadata from the same run as the CSVs. The app checks that the CSVs match it and shows nothing until they do.

The Eredivisie uses FotMob league 57 and its 18-team, 306-fixture regular season. Dutch match statistics enter the same pooled model used by the UEFA forecasts. The Dutch table shows top-four finish (not UEFA qualification), direct relegation (17th–18th), and relegation-playoff entry (16th). It does not simulate either Dutch playoff. Points ties use goal difference, then goals scored, then random order rather than modeling head-to-head or a deciding match.

The Belgian Pro League uses FotMob league 40 and its 2026–27 18-team, 306-fixture schedule without playoffs. Current-season Belgian match statistics enter the pooled model. The table shows top-four finish, not European qualification, and direct relegation for the bottom two. Points ties use wins, goal difference and goals scored, followed by those criteria in away matches. An unresolved tie is randomized rather than simulating a deciding match.

The Danish Superliga uses FotMob league 46. Its 12-club, 132-fixture regular season contributes current-season xGOT to the pooled model. Danish projections show regular-season points and ratings only; no split-stage, title, or relegation odds are inferred.

Liga Portugal uses its 18-club, 306-fixture regular season. The table shows top-four finish, direct relegation (17th–18th), and relegation-playoff entry (16th). Points ties use goal difference, then goals scored, then random order; the official first tiebreak, head-to-head, is not modeled.

The Turkish Süper Lig uses FotMob league 71 and its 18-club, 306-fixture regular season. The table shows top-four finish and relegation for the bottom three (16th–18th). Points ties use goal difference, then goals scored, then random order; the official first tiebreak, head-to-head, is not modeled.

Match odds are model estimates, not market odds. Supported suspended matches use a remaining-time Poisson estimate from the recorded score and elapsed time. UEFA scenarios use approximate late tie-breaks when exact metadata is absent. Use the timestamp in the forecast CSV to tell which run produced a probability.

The app uses R with `shiny`, `DT`, `plotly`, and `base64enc`. `manifest.json` lists the packages Posit Connect installs.

The Greek Super League uses FotMob league 135. Its 14-club, 182-fixture regular season contributes current-season xGOT to the pooled model. Greek projections show regular-season points and ratings only. The 2026/27 Volos three-point deduction applies to the standings and season projections, not the model fit or match odds. For Greece, the split stage, title, and relegation are not simulated.

Norwegian Eliteserien uses FotMob league 59 and the 2026 calendar-year season (16 clubs, 240 fixtures) only. The app displays projected points, not title/relegation odds. All other competitions retain the 2026/27 season.
