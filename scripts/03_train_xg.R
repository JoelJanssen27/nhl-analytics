# Step 3: train and test the expected-goals model, then score every shot.
# With --score-only, the saved model scores this season's shots and nothing is retrained.
library(data.table)
for (f in list.files("R", "\\.R$", full.names = TRUE)) source(f)

TEST <- "20252026"
MIN_GAIN <- 0.0005 # log loss xgboost must beat logistic by to be worth the complexity

load_table <- function(name, s) readRDS(file.path("data/processed", paste0(name, "_", s, ".rds")))
make_features <- function(s) add_features(load_table("shots", s), load_table("events", s))
score <- function(s, model, features) {
  f <- copy(features) # the original is still needed as training data
  f[, xg := predict_xg(model, f)]
  saveRDS(f, file.path("data/processed", paste0("shots_xg_", s, ".rds")), compress = "xz")
  cat(sprintf("%s: %d shots scored, %d without xG, xG/goals %.3f\n", s, f[, sum(!is.na(xg))], f[, sum(is.na(xg))],
              f[usable == TRUE, sum(xg) / sum(outcome == "goal")]))
}

if ("--score-only" %in% commandArgs(trailingOnly = TRUE)) {
  score(CURRENT, readRDS("data/models/xg_current.rds"), make_features(CURRENT))
  quit(save = "no")
}

feats <- sapply(SEASONS, make_features, simplify = FALSE)

# 1. Held-out test: train on the two earlier seasons, test on 2025-26.
train <- rbindlist(feats[setdiff(FULL, TEST)])
test <- feats[[TEST]][usable == TRUE]
y <- as.numeric(test$outcome == "goal")
in_net <- !test$empty_net
kinds <- c("logistic", "xgboost")
tested <- lapply(setNames(kinds, kinds), function(k) fit_xg(train, k))
preds <- lapply(tested, predict_xg, features = test)
base_rate <- train[usable == TRUE, mean(outcome == "goal")]
base_rate_in_net <- train[usable == TRUE & empty_net == FALSE, mean(outcome == "goal")]
row <- function(model, shots, keep, p) data.table(model = model, shots = shots, as.data.table(score_metrics(y[keep], p[keep])))
metrics <- rbind(
  row("every shot the same", "goalie in net", in_net, rep(base_rate_in_net, length(y))),
  rbindlist(lapply(kinds, function(k) row(k, "goalie in net", in_net, preds[[k]]))),
  row("every shot the same", "all", TRUE, rep(base_rate, length(y))),
  rbindlist(lapply(kinds, function(k) row(k, "all", TRUE, preds[[k]])))
)
print(metrics)

# 2. Pick the simpler model unless the other is clearly better.
loss <- function(m) metrics[model == m & shots == "goalie in net", log_loss]
chosen <- if (loss("logistic") - loss("xgboost") >= MIN_GAIN) "xgboost" else "logistic"
cat("Chosen model:", chosen, "\n")

best <- metrics[model == chosen & shots == "goalie in net"]
gates <- c("AUC at least 0.73" = best$auc >= 0.73, "xG within 7% of goals" = abs(best$ratio - 1) <= 0.07,
           "beats the same chance for every shot" = best$log_loss < loss("every shot the same"))
print(gates)
if (!all(gates)) stop("Model failed its test: ", paste(names(gates)[!gates], collapse = "; "))

# 3. Score past seasons with a model that never saw them, and this season with all three.
for (s in FULL) score(s, fit_xg(rbindlist(feats[setdiff(FULL, s)]), chosen), feats[[s]])
final <- fit_xg(rbindlist(feats[FULL]), chosen)
score(CURRENT, final, feats[[CURRENT]])

dir.create("data/models", showWarnings = FALSE)
saveRDS(final, "data/models/xg_current.rds")
report <- list(metrics = metrics, calibration = calibration_table(y[in_net], preds[[chosen]][in_net]),
               importance = feature_importance(tested[[chosen]], test[in_net]), chosen = chosen)
saveRDS(report, "data/processed/xg_report.rds")
# Every shot in this test has a goalie in net, so the empty-net feature can't matter here.
report$importance <- report$importance[feature != "empty_net"]
finished <- lapply(FULL, function(s) load_table("game_rows", s))
write_result("xg_report", c(report, list(test_season = TEST, test_shots = sum(in_net), games = sum(vapply(finished, nrow, 0L)),
                                         shots = sum(vapply(feats[FULL], nrow, 0L)))), max(finished[[length(FULL)]]$date))
