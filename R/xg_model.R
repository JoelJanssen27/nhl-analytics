# Fit, score and test expected-goals models.

# Yes/no and whole-number features shared by both models; shot type is added as one column per type.
MODEL_FLAGS <- c("rebound", "rush", "skater_diff", "score_state", "is_home", "empty_net", "own_empty")

type_columns <- function(f) {
  m <- vapply(SHOT_TYPES, function(s) as.numeric(f$shot_type_f == s), numeric(nrow(f)))
  matrix(m, nrow = nrow(f), dimnames = list(NULL, paste0("type_", SHOT_TYPES)))
}

flag_columns <- function(f) {
  matrix(unlist(lapply(MODEL_FLAGS, function(v) as.numeric(f[[v]]))), nrow = nrow(f), dimnames = list(NULL, MODEL_FLAGS))
}

xgb_matrix <- function(f) cbind(distance = f$distance, angle = f$angle, flag_columns(f), type_columns(f))

# Distance and angle bend; every other feature shifts the odds. "wrist" is the reference type,
# and a type with no training shots gets no shift of its own.
logistic_data <- function(f) {
  data.frame(distance = f$distance, angle = f$angle, flag_columns(f), type_columns(f)[, -1, drop = FALSE], check.names = TRUE)
}

XGB_PARAMS <- list(objective = "binary:logistic", eval_metric = "logloss", eta = 0.05, max_depth = 5,
                   min_child_weight = 20, subsample = 0.8, colsample_bytree = 0.8, nthread = 2)

fit_xg <- function(features, kind = c("logistic", "xgboost"), seed = 1) {
  kind <- match.arg(kind)
  f <- features[usable == TRUE]
  goal <- as.numeric(f$outcome == "goal")
  set.seed(seed)
  if (kind == "logistic") {
    d <- logistic_data(f)
    varies <- names(d)[vapply(d, function(v) length(unique(v)) > 1, logical(1))]
    terms <- c("splines::ns(distance, df = 5)", "splines::ns(angle, df = 4)", setdiff(varies, c("distance", "angle")))
    fit <- stats::glm(stats::reformulate(terms, "goal"), data = cbind(d, goal = goal), family = stats::binomial())
    fit$data <- fit$model <- fit$y <- fit$residuals <- fit$weights <- fit$fitted.values <- NULL
    fit$effects <- fit$linear.predictors <- fit$prior.weights <- NULL
    fit$qr$qr <- NULL
    # Otherwise the saved model drags the whole training set along.
    environment(fit$terms) <- environment(fit$formula) <- globalenv()
  } else {
    x <- xgboost::xgb.DMatrix(xgb_matrix(f), label = goal)
    # Cross-validation keeps whole games together, so shots from one game never sit on both sides.
    games <- unique(f$game_id)
    group <- sample(rep_len(1:5, length(games)))[match(f$game_id, games)]
    cv <- xgboost::xgb.cv(params = c(XGB_PARAMS, seed = seed), data = x, nrounds = 1000, folds = split(seq_along(group), group),
                          early_stopping_rounds = 25, verbose = 0)
    rounds <- which.min(cv$evaluation_log$test_logloss_mean)
    fit <- xgboost::xgb.train(params = c(XGB_PARAMS, seed = seed), data = x, nrounds = rounds, verbose = 0)
  }
  structure(list(kind = kind, fit = fit), class = "xg_model")
}

predict_xg <- function(model, features) {
  out <- rep(NA_real_, nrow(features))
  ok <- which(features$usable)
  if (!length(ok)) return(out)
  f <- features[ok]
  out[ok] <- if (model$kind == "logistic") {
    unname(stats::predict(model$fit, logistic_data(f), type = "response"))
  } else {
    stats::predict(model$fit, xgb_matrix(f))
  }
  out
}

score_metrics <- function(y, p) {
  ranks <- rank(p)
  n1 <- as.numeric(sum(y == 1))
  n0 <- as.numeric(sum(y == 0))
  list(
    log_loss = -mean(ifelse(y == 1, log(p), log(1 - p))),
    auc = (sum(ranks[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0),
    goals = sum(y), xg = sum(p), ratio = sum(p) / sum(y)
  )
}

calibration_table <- function(y, p, bins = 10) {
  d <- data.table::data.table(y = y, p = p, bin = ceiling(rank(p, ties.method = "first") / length(p) * bins))
  d[, .(n = .N, xg_rate = mean(p), goal_rate = mean(y)), keyby = bin]
}

# How much worse the model gets on these shots when one feature is shuffled.
feature_importance <- function(model, features, seed = 1) {
  f <- features[usable == TRUE]
  y <- as.numeric(f$outcome == "goal")
  base <- score_metrics(y, predict_xg(model, f))$log_loss
  set.seed(seed)
  loss_added <- vapply(c("distance", "angle", "shot_type_f", MODEL_FLAGS), function(v) {
    shuffled <- data.table::copy(f)
    data.table::set(shuffled, j = v, value = sample(f[[v]]))
    score_metrics(y, predict_xg(model, shuffled))$log_loss - base
  }, numeric(1))
  data.table::data.table(feature = names(loss_added), loss_added = unname(loss_added))[order(-loss_added)]
}
