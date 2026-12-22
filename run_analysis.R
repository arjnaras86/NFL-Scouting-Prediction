args <- if (sys.nframe() == 0L) commandArgs(trailingOnly = TRUE) else character()
if (length(args) > 1L) stop("Usage: Rscript run_analysis.R [data-directory]")
data_dir <- if (length(args)) args[1L] else "data"
if (!dir.exists(data_dir)) stop("Data directory not found: ", data_dir, ". Open the project folder and run again.")
dir.create("results", showWarnings = FALSE)
out <- function(file) file.path("results", file)
save_csv <- function(x, file) write.csv(x, out(file), row.names = FALSE, na = "")
message("Reading Combine data and player names...")
read_table <- function(name, columns) {
  file <- file.path(data_dir, paste0(name, ".csv"))
  if (!file.exists(file)) stop("Missing CSV: ", file, ". Extract the competition archive into the data directory.")
  header <- names(read.csv(file, nrows = 0, check.names = FALSE))
  if (!all(columns %in% header)) stop(name, " is missing: ", paste(setdiff(columns, header), collapse = ", "))
  read.csv(file, colClasses = ifelse(header %in% columns, "character", "NULL"),
           na.strings = c("", "NA"), check.names = FALSE)
}
combine <- read_table("combine_results", c("draft_year", "nfl_id", "combine_position", "forty", "combine_weight"))
combine <- subset(combine, combine_position == "WR")
names(combine)[names(combine) == "combine_weight"] <- "weight"
combine$forty <- as.numeric(combine$forty)
combine$weight <- as.numeric(combine$weight)
combine$draft_year <- as.integer(combine$draft_year)
stopifnot(!anyDuplicated(combine$nfl_id))
metadata <- read_table("players", c("nfl_id", "display_name"))
stopifnot(!anyDuplicated(metadata$nfl_id))
combine$display_name <- metadata$display_name[match(combine$nfl_id, metadata$nfl_id)]
tracking <- read_table("combine_tracking", c("nfl_id", "draft_year", "entity_type", "time",
                         "event_id", "attempt", "drill_name", "x", "y", "s"))
tracking <- subset(tracking, drill_name == "SLANT_ROUTE_LEFT" & entity_type == "PLAYER" &
                     nfl_id %in% combine$nfl_id)
stopifnot(nrow(tracking) > 0)
if (!all(tracking$draft_year == combine$draft_year[match(tracking$nfl_id, combine$nfl_id)]))
  stop("Combine year mismatch between tracking and results.")
for (column in c("x", "y", "s")) tracking[[column]] <- as.numeric(tracking[[column]])
tracking$stamp <- as.numeric(as.POSIXct(tracking$time, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC"))
message("Detecting breaks in slant attempts...")
# Compare displacement headings over 0.5 seconds before and after each frame.
# Favor the first nearly-maximal change during the running portion of the attempt.
detect_break <- function(z) {
  z <- z[order(z$stamp), ]
  id <- z[1L, c("nfl_id", "draft_year", "event_id", "attempt")]
  z <- z[complete.cases(z[c("stamp", "x", "y", "s")]), ]
  z <- z[!duplicated(z$stamp), ]
  result <- transform(id, status = "too_few_frames", break_time = NA_real_,
                      angle = NA_real_, speed_at_break = NA_real_,
                      speed_after = NA_real_, speed_gain = NA_real_)
  n <- nrow(z)
  if (n < 15L) return(result)
  z$t <- z$stamp - z$stamp[1L]
  z$smooth <- runmed(z$s, 3, endrule = "median")
  i <- seq.int(6L, n - 6L)
  ax <- z$x[i] - z$x[i - 5L]
  ay <- z$y[i] - z$y[i - 5L]
  bx <- z$x[i + 5L] - z$x[i]
  by <- z$y[i + 5L] - z$y[i]
  angle <- atan2(abs(ax * by - ay * bx), ax * bx + ay * by) * 180 / pi
  peak <- max(z$smooth)
  distance <- c(0, cumsum(sqrt(diff(z$x)^2 + diff(z$y)^2)))
  eligible <- which(abs(z$t[i + 6L] - z$t[i - 5L] - 1.1) < 0.025 &
                      distance[i] >= 3 & distance[i] <= 15 &
                      sqrt(ax^2 + ay^2) > 0.5 & sqrt(bx^2 + by^2) > 0.5 &
                      z$smooth[i - 5L] >= 0.40 * peak &
                      z$smooth[i + 5L] >= 0.40 * peak &
                      angle >= 14 & angle <= 90)
  result$status <- "no_eligible_break"
  if (!length(eligible)) return(result)
  best <- eligible[which.max(angle[eligible])]
  k <- i[best]
  result$status <- "usable"
  result$break_time <- z$t[k]
  result$angle <- angle[best]
  result$speed_at_break <- z$smooth[k]
  result$speed_after <- z$smooth[k + 5L]
  result$speed_gain <- result$speed_after - result$speed_at_break
  result
}
attempts <- split(tracking, interaction(tracking$nfl_id, tracking$event_id,
                                         tracking$attempt, drop = TRUE))
features <- do.call(rbind, lapply(attempts, detect_break))
rownames(features) <- NULL
save_csv(features, "attempt_features.csv")
usable <- subset(features, status == "usable")
if (!nrow(usable)) stop("No usable breaks. Inspect attempt_features.csv.")
combine$speed_gain <- vapply(combine$nfl_id, function(id) {
  x <- usable$speed_gain[usable$nfl_id == id]
  if (length(x)) median(x) else NA_real_
}, numeric(1))
combine$usable_attempts <- tabulate(match(usable$nfl_id, combine$nfl_id), nrow(combine))
combine$tracked <- combine$nfl_id %in% tracking$nfl_id
message("Reading NFL game and play context...")
games <- read_table("games", c("game_id", "season", "season_type"))
stopifnot(!anyDuplicated(games$game_id))
plays <- read_table("player_play", c("game_id", "play_id", "nfl_id", "route_ran",
                     "team_coverage_man_zone", "separation_at_pass_forward", "play_nullified_by_penalty"))
plays$season <- as.integer(games$season[match(plays$game_id, games$game_id)])
plays$season_type <- games$season_type[match(plays$game_id, games$game_id)]
plays$draft_year <- combine$draft_year[match(plays$nfl_id, combine$nfl_id)]
plays$separation <- as.numeric(plays$separation_at_pass_forward)
plays <- subset(plays, season_type == "REG" & season == draft_year &
                  play_nullified_by_penalty == "N" & !is.na(route_ran) &
                  is.finite(separation) & separation >= 0)
stopifnot(!anyDuplicated(plays[c("game_id", "play_id", "nfl_id")]))
plays$coverage <- ifelse(is.na(plays$team_coverage_man_zone), "UNKNOWN", plays$team_coverage_man_zone)

combine$route_count <- tabulate(match(plays$nfl_id, combine$nfl_id), nrow(combine))
combine$has_standard_inputs <- complete.cases(combine[c("forty", "weight")])

# Learn context means from development seasons. Sparse coverage/route combinations
# fall back to the route mean and sparse route groups to the overall mean.
context_key <- function(route, coverage) paste(route, coverage, sep = " | ")
context_means <- function(y, group, min_n = 25L) {
  groups <- split(y, group)
  vapply(groups[lengths(groups) >= min_n], mean, numeric(1))
}
adjust_outcome <- function(plays, development) {
  ref <- subset(plays, draft_year %in% development)
  if (!nrow(ref)) stop("No development plays.")
  overall <- mean(ref$separation)
  route_mean <- context_means(ref$separation, ref$route_ran)
  combo_mean <- context_means(ref$separation, context_key(ref$route_ran, ref$coverage))
  expected <- unname(combo_mean[context_key(plays$route_ran, plays$coverage)])
  fallback <- is.na(expected)
  expected[fallback] <- unname(route_mean[plays$route_ran[fallback]])
  expected[is.na(expected)] <- overall
  plays$adjusted <- plays$separation - expected
  plays
}
adjusted_players <- function(development) {
  adjusted <- adjust_outcome(plays, development)
  values <- tapply(adjusted$adjusted, adjusted$nfl_id, mean)
  raw <- tapply(adjusted$separation, adjusted$nfl_id, mean)
  transform(combine, adjusted_separation = unname(values[nfl_id]),
            raw_separation = unname(raw[nfl_id]))
}

# Holdout and alternate thresholds are pre-specified. Every comparison uses the
# same receivers for both models and keeps NFL information outside predictors.
message("Fitting paired models and scoring the held-out draft class...")
fit_models <- function(development = c(2023L, 2024L), holdout = 2025L,
                       min_routes = 20L, outcome = "adjusted_separation") {
  players <- adjusted_players(development)
  eligible <- subset(players, route_count >= min_routes & has_standard_inputs & is.finite(speed_gain))
  train <- subset(eligible, draft_year %in% development)
  test <- subset(eligible, draft_year == holdout)
  if (nrow(train) < 8 || nrow(test) < 3) stop("Too few matched players for the requested comparison.")
  baseline <- lm(reformulate(c("forty", "weight"), outcome), data = train)
  tracking_model <- lm(reformulate(c("forty", "weight", "speed_gain"), outcome), data = train)
  if (anyNA(coef(tracking_model))) stop("Tracking model predictors are collinear.")
  test$observed <- test[[outcome]]
  test$baseline <- predict(baseline, newdata = test)
  test$tracking <- predict(tracking_model, newdata = test)
  list(players = players, train = train, test = test, baseline = baseline, tracking_model = tracking_model)
}
metrics <- function(test) {
  actual <- test$observed
  error <- function(method) test[[method]] - actual
  data.frame(model = c("baseline", "tracking"),
             n = nrow(test),
             mae = vapply(c("baseline", "tracking"), function(m) mean(abs(error(m))), numeric(1)),
             rmse = vapply(c("baseline", "tracking"), function(m) sqrt(mean(error(m)^2)), numeric(1)))
}
primary <- fit_models()
save_csv(metrics(primary$test), "holdout_metrics.csv")
save_csv(primary$test, "holdout_predictions.csv")
save_csv(primary$players, "player_analysis.csv")
counts <- do.call(rbind, lapply(split(primary$players, primary$players$draft_year), function(z) {
  data.frame(draft_year = z$draft_year[1], combine_wr = nrow(z), tracked = sum(z$tracked),
             usable_break = sum(z$usable_attempts > 0), at_least_20_routes = sum(z$route_count >= 20),
             modeled = sum(z$route_count >= 20 & z$has_standard_inputs & z$usable_attempts > 0))
}))
save_csv(counts, "cohort_counts.csv")
specs <- data.frame(development = c("2023-2024", "2023-2024", "2023-2024", "2023"),
                    holdout = c(2025L, 2025L, 2025L, 2024L),
                    min_routes = c(10L, 30L, 20L, 20L),
                    outcome = c("adjusted_separation", "adjusted_separation", "raw_separation", "adjusted_separation"))
checks <- lapply(seq_len(nrow(specs)), function(i) {
  spec <- specs[i, ]
  rownames(spec) <- NULL
  fit <- tryCatch(fit_models(if (i == 4L) 2023L else c(2023L, 2024L),
                             spec$holdout, spec$min_routes, spec$outcome), error = identity)
  if (inherits(fit, "error")) return(cbind(spec, model = NA, n = NA, mae = NA, rmse = NA,
                                              status = conditionMessage(fit)))
  cbind(spec, metrics(fit$test), status = "ok")
})
save_csv(do.call(rbind, checks), "sensitivity_metrics.csv")

err_base <- abs(primary$test$baseline - primary$test$observed)
err_track <- abs(primary$test$tracking - primary$test$observed)
difference <- err_base - err_track
set.seed(2027)
boot <- replicate(5000, mean(sample(difference, replace = TRUE)))
interval <- unname(quantile(boot, c(0.025, 0.975)))
save_csv(data.frame(mae_improvement = mean(difference), lower = interval[1], upper = interval[2],
                    n = length(difference)), "mae_improvement.csv")
coef_table <- function(model, label) {
  est <- coef(summary(model))
  ci <- confint(model)
  data.frame(model = label, term = rownames(est), estimate = est[, 1], std_error = est[, 2],
             lower = ci[, 1], upper = ci[, 2], row.names = NULL)
}
save_csv(rbind(coef_table(primary$baseline, "baseline"),
               coef_table(primary$tracking_model, "tracking")), "coefficients.csv")
cards <- subset(primary$players, draft_year == 2025 & has_standard_inputs & is.finite(speed_gain),
                select = c(nfl_id, display_name, draft_year, forty, weight, speed_gain, usable_attempts))
scores <- predict(primary$tracking_model, newdata = cards, interval = "prediction")
cards$baseline <- predict(primary$baseline, newdata = cards)
cards <- cbind(cards, projected_adjusted_separation = scores[, "fit"],
               lower = scores[, "lwr"], upper = scores[, "upr"])
cards$tracking_delta <- cards$projected_adjusted_separation - cards$baseline
save_csv(cards[order(cards$projected_adjusted_separation, decreasing = TRUE), ], "scouting_cards_2025.csv")

message("Rendering figures...")
draw <- function(file, code, width = 1300, height = 850) {
  png(out(file), width = width, height = height, res = 140)
  on.exit(dev.off())
  par(mar = c(5, 5, 4, 1) + 0.1, las = 1)
  force(code)
}
blue <- "#156082"
orange <- "#C35225"
q <- quantile(usable$speed_gain, c(.1, .5, .9))
examples <- unique(vapply(q, function(value) which.min(abs(usable$speed_gain - value)), integer(1)))
draw("01_break_examples.png", {
  par(mfrow = c(length(examples), 2), mar = c(4.3, 4, 2.6, 1), oma = c(0, 0, 3, 0), mgp = c(2.25, 0.7, 0))
  for (j in examples) {
    ex <- usable[j, ]
    z <- subset(tracking, nfl_id == ex$nfl_id & event_id == ex$event_id & attempt == ex$attempt)
    z <- z[complete.cases(z[c("stamp", "x", "y", "s")]), ]
    z <- z[order(z$stamp), ]
    z <- z[!duplicated(z$stamp), ]
    t <- z$stamp - z$stamp[1]
    k <- which.min(abs(t - ex$break_time))
    player_name <- combine$display_name[match(ex$nfl_id, combine$nfl_id)]
    if (is.na(player_name)) player_name <- paste("Player", ex$nfl_id)
    plot(z$x, z$y, type = "l", asp = 1, col = blue, xlab = "Field x", ylab = "Field y",
         main = player_name)
    points(z$x[c(k, k + 5L)], z$y[c(k, k + 5L)], pch = c(19, 17), col = orange, cex = 1.3)
    plot(t, runmed(z$s, 3), type = "l", col = blue, xlab = "Seconds", ylab = "Tracking speed",
         main = sprintf("Speed gain: %+.2f", ex$speed_gain))
    abline(v = t[c(k, k + 5L)], lty = c(1, 2), col = orange)
  }
  mtext("Slant examples across the speed-gain distribution", outer = TRUE, line = 1, font = 2)
}, height = 1250)
draw("02_holdout_predictions.png", {
  test <- primary$test
  lim <- range(test[c("observed", "baseline", "tracking")])
  plot(test$observed, test$baseline, xlim = lim, ylim = lim, asp = 1, pch = 1, col = orange,
       xlab = "Observed adjusted separation", ylab = "Predicted adjusted separation",
       main = "Rookie separation predictions for the 2025 class")
  abline(0, 1, col = "grey65", lty = 2)
  points(test$observed, test$tracking, col = blue, pch = 19)
  legend("topleft", c("Standard Combine", "Plus speed gain"), pch = c(1, 19),
         col = c(orange, blue), bty = "n")
})
draw("03_heldout_error.png", {
  fit <- metrics(primary$test)
  m <- t(as.matrix(fit[c("mae", "rmse")]))
  barplot(t(m), beside = TRUE, names.arg = c("MAE", "RMSE"), col = c(orange, blue),
          ylim = c(0, 1.23 * max(m)), ylab = "Prediction error",
          main = sprintf("Held-out error on the same %d receivers", nrow(primary$test)))
  legend("topleft", c("Standard Combine", "Plus speed gain"), fill = c(orange, blue), bty = "n")
})
draw("04_development_relationship.png", {
  train <- primary$train
  x <- resid(lm(speed_gain ~ forty + weight, data = train))
  y <- resid(primary$baseline)
  plot(x, y, pch = 19, col = blue, xlab = "Speed gain after accounting for 40 time and weight",
       ylab = "Adjusted separation minus baseline fit",
       main = "Speed gain and separation in the development classes")
  abline(lm(y ~ x), col = orange, lwd = 2)
  abline(h = 0, col = "grey65", lty = 2)
})
capture.output(sessionInfo(), file = out("session_info.txt"))
print(counts, row.names = FALSE)
print(metrics(primary$test), row.names = FALSE)
message("Analysis complete. See results/.")
