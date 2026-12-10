# NHL analytics

A team analyst's toolkit, rebuilt on public NHL data by Joel Janssen.

It downloads the NHL's public play-by-play, turns it into shot, game and ice-time tables,
and trains an expected-goals model on them.

Data comes from public NHL endpoints. This project is not affiliated with or endorsed by the NHL or any team.

## Run it

Needs R 4.3 or newer and the packages in `DESCRIPTION`. From the project folder:

```
Rscript scripts/01_download.R       # every finished game since 2023-24, about 30 minutes the first time
Rscript scripts/02_build_tables.R   # shots, events and ice time, checked against NHL totals
Rscript scripts/03_train_xg.R       # train, test and apply the expected-goals model
Rscript tests/testthat.R
```

## How good is the expected-goals model?

Trained on 2023-24 and 2024-25, then tested on 2025-26, a season it had never seen
(111,042 unblocked shots with a goalie in net):

| Model | Log loss (lower is better) | AUC | xG / actual goals |
|---|---|---|---|
| Same chance for every shot | 0.2484 | 0.500 | 0.98 |
| Logistic regression | 0.2245 | 0.744 | 1.06 |
| **Gradient-boosted trees (used)** | **0.2221** | **0.750** | **1.05** |

It expects about 5% too many goals in 2025-26. The NHL logged more shots from in tight that season and
has labeled more shots as "snap" each year, so later steps will scale xG to league goals within each season.

Each past season is scored by a model trained on the other two, so no shot is graded by a model that saw it.

The same season's totals for all 32 teams were compared with the NHL's own reports: goals match exactly,
shots on goal are within 0.2%, misses and 5v5 time within 0.6%, and power play and penalty kill time within 4%.
