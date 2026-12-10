# NHL analytics

**Live site:** https://joel-nhl-analytics.pages.dev

A team analyst's toolkit, rebuilt on public NHL data by Joel Janssen.

It downloads the NHL's public play-by-play, turns it into shot, game and ice-time tables,
trains an expected-goals model on them, and builds a website from the results.

Data comes from public NHL endpoints. This project is not affiliated with or endorsed by the NHL or any team.

## Run it

Needs R 4.3 or newer and the packages in `DESCRIPTION`. From the project folder:

```
Rscript scripts/01_download.R       # every finished game since 2023-24, about 30 minutes the first time
Rscript scripts/02_build_tables.R   # shots, events and ice time, checked against NHL totals
Rscript scripts/03_train_xg.R       # train, test and apply the expected-goals model
Rscript scripts/04_analyses.R       # ratings, luck vs skill, pre-scouts, goalies, shot value and the two studies
Rscript scripts/05_build_site.R     # the website, in site/
python scripts/preview.py           # look at it on http://localhost:8771
Rscript tests/testthat.R
```

`Rscript scripts/update.R` runs all five steps for new games only, using the saved model.

## Weekly updates

`.github/workflows/update.yml` runs that update every Monday on GitHub's servers, with every package pinned to one date.
It commits the new results and publishes the site. If the NHL feed is down or a check fails, it stops and the last good
version stays up.

- GitHub turns scheduled workflows off after 60 days without activity in the repo. If that happens over a summer,
  turn it back on from the Actions tab before the season starts.
- Each new season, move the finished one into `FULL` and set `CURRENT` in `R/tables.R`, add it to `SEASONS` in
  `R/nhl_api.R`, and change the season in `.gitignore` and in `SEASON_FILES` in the workflow. Move `CHECK_SEASON` in step 2
  and `TEST` in step 3 to the season that just finished, then run step 3 in full to retrain the model.

## How good is the expected-goals model?

Trained on 2023-24 and 2024-25, then tested on 2025-26, a season it had never seen
(111,042 unblocked shots with a goalie in net):

| Model | Log loss (lower is better) | AUC | xG / actual goals |
|---|---|---|---|
| Same chance for every shot | 0.2484 | 0.500 | 0.98 |
| Logistic regression | 0.2245 | 0.744 | 1.06 |
| **Gradient-boosted trees (used)** | **0.2221** | **0.750** | **1.05** |

It expects about 5% too many goals in 2025-26. The NHL logged more shots from in tight that season and
has labeled more shots as "snap" each year, so the analyses scale xG to league goals within each season.

Each past season is scored by a model trained on the other two, so no shot is graded by a model that saw it.

The same season's totals for all 32 teams were compared with the NHL's own reports: goals match exactly,
shots on goal are within 0.2%, misses and 5v5 time within 0.6%, and power play and penalty kill time within 4%.

## What each analysis does

Results are written to `data/results/` as JSON, one file per page.

| File | Question |
|---|---|
| `ratings` | How good is each team at 5v5 once opponents are accounted for? |
| `luck` | How much of goals minus expected goals is likely to last? |
| `prescout` | What should Chicago know about each opponent? |
| `goalies` | How are Chicago's goalies doing at even strength, on the penalty kill and on the power play? |
| `shot_value` | What is a saved shot still worth, compared with a miss or a block? |
| `xg_report`, `official_checks` | How good is the model, and do our totals match the NHL's? |
| `wins` | Which parts of a game go with winning it? |
| `trust` | Which team stats are real traits, and which are noise or rink scoring habits? |
