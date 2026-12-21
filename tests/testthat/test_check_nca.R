run_check_nca_data <- function(d, ...) {
  suppressMessages(run_nca(d, dictionary = dict_check_nca, ...))
}

test_that("check_nca() returns no flags for clean profiles", {
  d <- make_check_nca_data()
  nca <- run_check_nca_data(d, partial_auc = data.frame(start = 0, end = 12))
  chk <- check_nca(nca)

  expect_named(chk, c("summary", "details", "thresholds"))
  expect_named(
    chk$details,
    c("lambda_z_ambiguity", "leave_one_out", "partial_auc", "tmax_in_lambda_z",
      "secondary_peak", "time_deviation")
  )
  ## one row per subject and interval (full profile and partial AUC)
  expect_equal(nrow(chk$summary), 6)
  expect_false(any(chk$summary$any_flag))
  full <- chk$summary[is.infinite(chk$summary$end), ]
  expect_equal(full$lambda_z_ambiguity, rep(FALSE, 3))
  expect_equal(full$leave_one_out, rep(FALSE, 3))
  expect_equal(full$tmax_in_lambda_z, rep(FALSE, 3))
  expect_equal(full$secondary_peak, rep(FALSE, 3))
  expect_equal(full$time_deviation, rep(FALSE, 3))
  ## partial AUC check only applies to intervals with a finite end
  expect_true(all(is.na(full$partial_auc)))
  expect_equal(chk$summary$partial_auc[is.finite(chk$summary$end)], rep(FALSE, 3))
})

test_that("check_nca() accepts a PKNCAresults object and validates input", {
  d <- make_check_nca_data(n = 1)
  nca <- run_check_nca_data(d)
  chk1 <- check_nca(nca, checks = c("secondary_peak", "tmax_in_lambda_z"))
  chk2 <- check_nca(attr(nca, "PKNCA_object"), checks = c("secondary_peak", "tmax_in_lambda_z"))
  expect_equal(chk1, chk2)
  expect_named(chk1$details, c("secondary_peak", "tmax_in_lambda_z"))
  expect_error(check_nca(d), "PKNCAresults")
  expect_error(check_nca(nca, checks = "unknown"))
  expect_error(check_nca(nca, thresholds = list(unknown = 1)), "Unknown threshold")
  expect_error(check_nca(nca, thresholds = list(loo_cmax = "a")), "non-negative number")
  expect_error(check_nca(nca, nominal_time = "nope"), "nominal_time")
  expect_error(check_nca(nca, lloq = "nope"), "lloq")
  expect_error(check_nca(nca, partial_auc = data.frame(a = 1)), "partial_auc")
})

test_that("lambda-z ambiguity: fits reproduce PKNCA and ambiguous tails are flagged", {
  ## Bi-exponential decline: longer tail windows fit nearly as well, but give
  ## a clearly shorter half-life
  t <- c(0, 0.5, 1, 2, 3, 4, 6, 8, 12, 16, 24, 36, 48)
  conc <- 10 * exp(-0.15 * t) + 2 * exp(-0.04 * t)
  conc[1] <- 0
  d <- rbind(
    data.frame(ID = 1, TIME = 0, NTIME = 0, DV = 0, AMT = 100, EVID = 1),
    data.frame(ID = 1, TIME = t, NTIME = t, DV = conc, AMT = 0, EVID = 0)
  )
  nca <- run_check_nca_data(d, no_dots = FALSE)
  ## not flagged with the default tolerance for adjusted R-squared (0.005)
  expect_false(check_nca(nca, checks = "lambda_z_ambiguity")$summary$lambda_z_ambiguity)
  chk <- check_nca(nca, checks = "lambda_z_ambiguity", thresholds = list(lambda_z_adj_r_squared = 0.02))
  fits <- chk$details$lambda_z_ambiguity
  expect_true(chk$summary$lambda_z_ambiguity)

  ## the fit selected by PKNCA is among the windows, with identical results
  expect_equal(sum(fits$selected), 1)
  sel <- fits[fits$selected, ]
  res <- as.data.frame(attr(nca, "PKNCA_object")$result)
  pknca <- stats::setNames(res$PPORRES, res$PPTESTCD)
  expect_equal(sel$lambda_z, pknca[["lambda.z"]])
  expect_equal(sel$half_life, pknca[["half.life"]])
  expect_equal(sel$adj_r_squared, pknca[["adj.r.squared"]])
  expect_equal(sel$n_points, pknca[["lambda.z.n.points"]])
  expect_equal(sel$time_first, pknca[["lambda.z.time.first"]])

  ## flag follows the rule
  flagged <- fits[fits$flag, ]
  expect_true(nrow(flagged) > 0)
  expect_true(all(flagged$adj_r_squared_diff >= -0.02))
  expect_true(all(abs(flagged$half_life_diff) > 0.2))
  expect_false(any(fits$flag[fits$selected]))

  ## stricter thresholds remove the flag
  chk2 <- check_nca(
    nca,
    checks = "lambda_z_ambiguity",
    thresholds = list(lambda_z_adj_r_squared = 0.0001)
  )
  expect_false(chk2$summary$lambda_z_ambiguity)
})

test_that("lambda-z ambiguity: selected fit is found for all admiral profiles", {
  dat <- nca_admiral
  ids <- unique(dat$USUBJID)
  nca <- suppressMessages(run_nca(dat[dat$USUBJID %in% ids[1:10], ]))
  chk <- check_nca(nca, checks = "lambda_z_ambiguity")
  n_selected <- tapply(chk$details$lambda_z_ambiguity$selected, chk$details$lambda_z_ambiguity$USUBJID, sum)
  expect_equal(as.numeric(n_selected), rep(1, 10))
})

test_that("lambda-z ambiguity is evaluated for manually selected points", {
  d <- make_check_nca_data(n = 1)
  d$sample_id <- seq_len(nrow(d))
  manual <- d$sample_id[d$EVID == 0 & d$TIME %in% c(6, 8, 12)]
  nca <- run_check_nca_data(d, include_lambda_z = list(sample_id = list(id = manual, reason = "manual")), no_dots = FALSE)
  chk <- check_nca(nca, checks = "lambda_z_ambiguity")
  expect_equal(nca[["lambda.z.n.points"]], 3)
  expect_false(is.na(chk$summary$lambda_z_ambiguity))
  expect_true(nrow(chk$details$lambda_z_ambiguity) > 1)
})

test_that("leave-one-out flags an anomalous point and reproduces the original NCA", {
  d <- make_check_nca_data()
  outlier <- d$ID == 2 & d$EVID == 0 & d$TIME == 4
  d$DV[outlier] <- d$DV[outlier] * 4
  nca <- run_check_nca_data(d, no_dots = FALSE)
  options_before <- PKNCA::PKNCA.options()
  chk <- check_nca(nca, checks = "leave_one_out")
  expect_identical(PKNCA::PKNCA.options(), options_before)

  expect_equal(chk$summary$leave_one_out, c(FALSE, TRUE, FALSE))
  loo <- chk$details$leave_one_out
  ## one row for each quantifiable point, except the first and last
  expect_equal(nrow(loo), sum(d$EVID == 0 & d$DV > 0) - 2 * 3)
  expect_false(any(loo$time %in% c(0.25, 24)))
  flagged <- loo[loo$flag, ]
  expect_equal(unique(flagged$ID), 2)
  expect_true(4 %in% flagged$time)
  at_outlier <- loo[loo$ID == 2 & loo$time == 4, ]
  expect_true(abs(at_outlier$cmax_change) > 0.3)
  expect_true(abs(at_outlier$auclast_change) > 0.2)

  ## removing the outlier in the input data gives the same change in Cmax
  nca_drop <- run_check_nca_data(d[!outlier, ], no_dots = FALSE)
  expect_equal(
    at_outlier$cmax_change,
    nca_drop$cmax[nca_drop$ID == 2] / nca$cmax[nca$ID == 2] - 1
  )
  expect_equal(
    at_outlier$auclast_change,
    nca_drop$auclast[nca_drop$ID == 2] / nca$auclast[nca$ID == 2] - 1
  )
  expect_equal(
    at_outlier$half_life_change,
    nca_drop$half.life[nca_drop$ID == 2] / nca$half.life[nca$ID == 2] - 1
  )
})

test_that("leave-one-out uses the PKNCA options of the original analysis", {
  d <- make_check_nca_data(n = 1)
  d$DV[d$EVID == 0 & d$TIME == 16] <- d$DV[d$EVID == 0 & d$TIME == 16] * 1.3
  settings <- list(min.hl.points = 6, auc.method = "linear")
  nca <- run_check_nca_data(d, settings = settings, no_dots = FALSE)
  chk <- check_nca(nca, checks = "leave_one_out")
  drop <- d$EVID == 0 & d$TIME == 12
  nca_drop <- run_check_nca_data(d[!drop, ], settings = settings, no_dots = FALSE)
  at_drop <- chk$details$leave_one_out[chk$details$leave_one_out$time == 12, ]
  expect_equal(at_drop$auclast_change, nca_drop$auclast / nca$auclast - 1)
  expect_equal(at_drop$half_life_change, nca_drop$half.life / nca$half.life - 1)
  expect_equal(at_drop$aucinf_obs_change, nca_drop$aucinf.obs / nca$aucinf.obs - 1)
})

test_that("leave-one-out is skipped for profiles with fewer than 6 quantifiable points", {
  d <- make_check_nca_data(n = 2)
  d <- d[!(d$ID == 1 & d$EVID == 0 & !d$TIME %in% c(0, 1, 2, 4, 8, 12)), ]
  nca <- run_check_nca_data(d)
  chk <- check_nca(nca, checks = "leave_one_out")
  ## subject 1 has 5 quantifiable points (and a concentration of 0 at time 0)
  expect_equal(chk$summary$leave_one_out, c(NA, FALSE))
  expect_equal(unique(chk$details$leave_one_out$ID), 2)
  chk2 <- check_nca(nca, checks = "leave_one_out", thresholds = list(loo_min_points = 5))
  expect_false(any(is.na(chk2$summary$leave_one_out)))
})

test_that("secondary peaks are flagged", {
  d <- make_check_nca_data()
  ## subject 2: clear second peak; subject 3: small rise below 20% of trough
  bump <- d$ID == 2 & d$EVID == 0 & d$TIME == 8
  d$DV[bump] <- d$DV[d$ID == 2 & d$EVID == 0 & d$TIME == 6] * 1.5
  small <- d$ID == 3 & d$EVID == 0 & d$TIME == 8
  d$DV[small] <- d$DV[d$ID == 3 & d$EVID == 0 & d$TIME == 6] * 1.1
  nca <- run_check_nca_data(d)
  chk <- check_nca(nca, checks = "secondary_peak")
  expect_equal(chk$summary$secondary_peak, c(FALSE, TRUE, FALSE))
  peak <- chk$details$secondary_peak
  expect_equal(nrow(peak), 1)
  expect_equal(peak$trough_time, 6)
  expect_equal(peak$peak_time, 8)
  expect_equal(peak$rise, 0.5)

  ## rise must also be above 5% of Cmax, and both values at or above the LLOQ
  expect_false(any(check_nca(nca, checks = "secondary_peak", thresholds = list(peak_cmax_fraction = 0.5))$summary$secondary_peak))
  expect_false(any(check_nca(nca, checks = "secondary_peak", lloq = 1.2)$summary$secondary_peak))
})

test_that("nca_find_secondary_peak() applies the rule after the first decline", {
  thr <- nca_check_thresholds()
  t <- 1:6
  ## rising phase only, or monotonic decline: no peak
  expect_null(nca_find_secondary_peak(c(1, 2, 3, 4, 5, 6), t, 6, thr))
  expect_null(nca_find_secondary_peak(c(6, 5, 4, 3, 2, 1), t, 6, thr))
  ## rise of 25% over trough, above 5% of Cmax
  out <- nca_find_secondary_peak(c(5, 10, 4, 5, 3, 2), t, 10, thr)
  expect_equal(out$trough_time, 3)
  expect_equal(out$peak_time, 4)
  expect_equal(out$rise, 0.25)
  ## rise of 25% over trough, but below 5% of Cmax
  expect_null(nca_find_secondary_peak(c(5, 100, 4, 5, 3, 2), t, 100, thr))
  ## a trough below the LLOQ is not replaced by an earlier, quantifiable one
  expect_null(nca_find_secondary_peak(c(10, 4, 0.5, 6), 1:4, 10, thr, quant = c(TRUE, TRUE, FALSE, TRUE)))
  expect_equal(nca_find_secondary_peak(c(10, 4, 0.5, 6), 1:4, 10, thr)$trough_time, 3)
  ## the trough is the lowest concentration since the first decline
  out <- nca_find_secondary_peak(c(10, 4, 4.5, 5.2, 3, 2), t, 10, thr)
  expect_equal(out$trough_time, 2)
  expect_equal(out$peak_time, 4)
})

test_that("time deviations use the larger of 10 minutes and 20% of nominal time", {
  d <- make_check_nca_data()
  shift <- function(d, id, nominal, actual) {
    d$TIME[d$ID == id & d$EVID == 0 & d$NTIME == nominal] <- actual
    d
  }
  d <- shift(d, 1, 0.25, 0.25 + 4 / 60)  # 4 min late at 15 min: within 10 min
  d <- shift(d, 2, 1, 1.3)               # 18 min late at 1 h: outside 12 min
  d <- shift(d, 3, 12, 14)               # 2 h late at 12 h: within 2.4 h
  nca <- run_check_nca_data(d)
  chk <- check_nca(nca, checks = "time_deviation")
  expect_equal(chk$summary$time_deviation, c(FALSE, TRUE, FALSE))
  dev <- chk$details$time_deviation
  expect_equal(nrow(dev), sum(d$EVID == 0))
  expect_equal(sum(dev$flag), 1)
  flagged <- dev[dev$flag, ]
  expect_equal(flagged$ID, 2)
  expect_equal(flagged$nominal_time, 1)
  expect_equal(flagged$deviation, 0.3)
  expect_equal(flagged$tolerance, 0.2)
  expect_equal(dev$tolerance[dev$ID == 1 & dev$nominal_time == 0.25], 10 / 60)

  ## time unit: with times in minutes, 10 minutes is 10 time units
  chk_min <- check_nca(nca, checks = "time_deviation", time_unit = "min")
  expect_equal(chk_min$details$time_deviation$tolerance[2], 10)
  expect_false(any(chk_min$summary$time_deviation))

  ## nominal time column can be specified directly, and is required
  nca2 <- suppressMessages(run_nca(d, dictionary = dict_check_nca[names(dict_check_nca) != "time_nominal"]))
  expect_equal(
    check_nca(nca2, checks = "time_deviation", nominal_time = "NTIME")$summary,
    chk$summary
  )
  expect_message(
    chk_none <- check_nca(nca2, checks = "time_deviation"),
    "No nominal times"
  )
  expect_true(all(is.na(chk_none$summary$time_deviation)))
  expect_false(any(chk_none$summary$any_flag))
})

test_that("time unit is inferred from units", {
  d <- make_check_nca_data(n = 1)
  d$TIME <- d$TIME * 60
  d$NTIME <- d$NTIME * 60
  d$TIME[d$EVID == 0 & d$NTIME == 15] <- 23  # 8 min late at 15 min
  nca <- run_check_nca_data(d, units = list(concu = "ng/mL", timeu = "min", doseu = "mg"))
  chk <- check_nca(nca, checks = "time_deviation")
  expect_false(chk$summary$time_deviation)
  expect_equal(min(chk$details$time_deviation$tolerance), 10)
  expect_equal(nca_minutes_per_time_unit("hours"), 60)
  expect_equal(nca_minutes_per_time_unit("day"), 1440)
  expect_true(is.na(nca_minutes_per_time_unit("fortnight")))
})

test_that("compromised partial AUCs are flagged", {
  d <- make_check_nca_data(n = 5)
  pk <- d$EVID == 0
  ## 1: clean
  ## 2: sample at the end of the interval missing
  d <- d[!(d$ID == 2 & pk & d$NTIME == 12), ]
  ## 3: sample at the end of the interval drawn 3 hours late
  d$TIME[d$ID == 3 & d$EVID == 0 & d$NTIME == 12] <- 15
  ## 4: two consecutive samples missing
  d <- d[!(d$ID == 4 & d$EVID == 0 & d$NTIME %in% c(4, 6)), ]
  ## 5: sample next to Tmax (at 1 h) missing
  d <- d[!(d$ID == 5 & d$EVID == 0 & d$NTIME == 1.5), ]
  nca <- run_check_nca_data(d, partial_auc = data.frame(start = 0, end = 12))
  chk <- check_nca(nca, checks = "partial_auc")
  out <- chk$details$partial_auc
  expect_equal(out$ID, 1:5)
  expect_equal(out$end, rep(12, 5))
  expect_equal(out$flag, c(FALSE, TRUE, TRUE, TRUE, TRUE))
  expect_equal(out$boundary_missing, c(FALSE, TRUE, FALSE, FALSE, FALSE))
  expect_equal(out$boundary_off_window, c(FALSE, FALSE, TRUE, FALSE, FALSE))
  expect_equal(out$consecutive_missing, c(FALSE, FALSE, FALSE, TRUE, FALSE))
  expect_equal(out$tmax_adjacent_missing, c(FALSE, FALSE, FALSE, FALSE, TRUE))
  expect_equal(out$n_missing, c(0, 1, 0, 2, 1))
  expect_equal(out$missing_times[4], "4, 6")
  summ <- chk$summary[is.finite(chk$summary$end), ]
  expect_equal(summ$partial_auc, c(FALSE, TRUE, TRUE, TRUE, TRUE))

  ## intervals can also be specified directly
  chk2 <- check_nca(nca, checks = "partial_auc", partial_auc = data.frame(start = 0, end = 8))
  expect_equal(chk2$details$partial_auc$flag, c(FALSE, FALSE, FALSE, TRUE, TRUE))
})

test_that("Tmax in lambda-z is flagged", {
  p <- data.frame(start = 0, end = Inf)
  points <- data.frame(
    .time = c(0, 1, 2, 4, 8),
    .conc = c(0, 3, 5, 3, 1),
    .incl_hl = FALSE,
    .excl_hl = FALSE
  )
  thr <- nca_check_thresholds()
  flag_for <- function(tmax, time_first, points) {
    prof <- list(points = points, w = list(tmax = tmax, lambda.z.time.first = time_first))
    nca_check_tmax_in_lambda_z(p, prof, ctx = NULL, thr = thr)$flag
  }
  expect_true(flag_for(2, 2, points))
  expect_true(flag_for(2, 1, points))
  expect_false(flag_for(2, 4, points))
  expect_true(is.na(flag_for(2, NA, points)))
  ## Tmax excluded from the lambda-z fit
  excluded <- points
  excluded$.excl_hl[3] <- TRUE
  expect_false(flag_for(2, 1, excluded))
  ## manually selected points before and after Tmax, but not Tmax itself
  manual <- points
  manual$.incl_hl[c(2, 4, 5)] <- TRUE
  expect_false(flag_for(2, 1, manual))
  manual$.incl_hl[3] <- TRUE
  expect_true(flag_for(2, 1, manual))

  ## end-to-end: manually include the Tmax point in the lambda-z fit
  d <- make_check_nca_data(n = 2)
  d$sample_id <- seq_len(nrow(d))
  manual <- d$sample_id[d$ID == 1 & d$EVID == 0 & d$TIME %in% c(1, 4, 8, 12)]
  nca <- run_check_nca_data(d, include_lambda_z = list(sample_id = list(id = manual, reason = "manual")))
  chk <- check_nca(nca, checks = "tmax_in_lambda_z")
  expect_equal(chk$summary$tmax_in_lambda_z, c(TRUE, FALSE))
})

test_that("run_nca() attaches checks when requested", {
  d <- make_check_nca_data()
  d$LLOQ <- 0.001
  nca <- run_check_nca_data(d)
  expect_null(attr(nca, "checks"))

  nca <- suppressMessages(run_nca(d, dictionary = c(dict_check_nca, lloq = "LLOQ"), checks = TRUE))
  chk <- attr(nca, "checks")
  expect_equal(chk, check_nca(nca, lloq = "LLOQ"))
  expect_equal(nrow(chk$summary), 3)
  expect_false(any(chk$summary$any_flag))

  nca <- run_check_nca_data(d, checks = c("secondary_peak", "time_deviation"))
  expect_named(attr(nca, "checks")$details, c("secondary_peak", "time_deviation"))
})

test_that("check_nca() works without dose data and with groups", {
  dat <- nca_admiral
  ids <- unique(dat$USUBJID)
  dat <- dat[dat$USUBJID %in% ids[1:4], ]
  dat$EXDOSE <- NULL
  nca <- suppressMessages(run_nca(dat, groups = "ACTARM", dictionary = list(time_nominal = "NTIME")))
  chk <- check_nca(nca)
  expect_equal(nrow(chk$summary), 4)
  expect_true(all(c("ACTARM", "USUBJID", "start", "end") %in% names(chk$summary)))
  expect_false(any(is.na(chk$summary$leave_one_out)))
  expect_false(any(is.na(chk$summary$time_deviation)))
})

test_that("check_nca() evaluates each dosing interval of multi-dose data", {
  ## Two oral doses (0 and 24 h), sampled exactly at the dose times, so PKNCA
  ## selects the intervals 0-24 and 24-48
  rel <- c(0, 0.25, 0.5, 0.75, 1, 1.5, 2, 3, 4, 6, 8, 12, 16)
  times <- c(rel, 24 + rel, 48)
  dose_times <- c(0, 24)
  ka <- 2
  k <- c(0.25, 0.3, 0.35)
  conc <- do.call(rbind, lapply(1:3, function(i) {
    dv <- vapply(times, function(t) {
      tad <- t - dose_times[dose_times < t]
      sum(100 / 20 * ka / (ka - k[i]) * (exp(-k[i] * tad) - exp(-ka * tad)))
    }, numeric(1))
    data.frame(ID = i, TIME = times, NTIME = times, DV = dv, AMT = 0, EVID = 0)
  }))
  dose <- data.frame(ID = rep(1:3, each = 2), TIME = dose_times, NTIME = dose_times, DV = 0, AMT = 100, EVID = 1)
  d <- rbind(dose, conc)
  d <- d[order(d$ID, d$TIME, -d$EVID), ]

  nca <- suppressWarnings(run_check_nca_data(d, no_dots = FALSE))
  chk <- check_nca(nca)
  expect_equal(chk$summary$ID, rep(1:3, each = 2))
  expect_equal(chk$summary$start, rep(c(0, 24), 3))
  expect_equal(chk$summary$end, rep(c(24, 48), 3))
  expect_false(any(chk$summary$any_flag))
  ## PKNCA does not calculate lambda-z for the intervals it selects from the
  ## dosing schedule, so the lambda-z checks are not evaluated
  expect_true(all(is.na(chk$summary$lambda_z_ambiguity)))
  expect_true(all(is.na(chk$summary$tmax_in_lambda_z)))
  other <- setdiff(nca_check_names(), c("lambda_z_ambiguity", "tmax_in_lambda_z"))
  expect_false(anyNA(chk$summary[, other]))
  ## the trough sample at 24 h is not seen as the start of a second peak
  expect_null(chk$details$secondary_peak)

  ## Problems in the second dosing interval are only flagged for that interval
  pk <- d$EVID == 0
  d2 <- d
  outlier <- d2$ID == 2 & pk & d2$NTIME == 28
  d2$DV[outlier] <- d2$DV[outlier] * 4
  d2$TIME[d2$ID == 3 & pk & d2$NTIME == 25] <- 25.3  # 18 min late, 1 h after dose
  d2 <- d2[!(d2$ID == 1 & pk & d2$NTIME %in% c(27, 28)), ]
  nca2 <- suppressWarnings(run_check_nca_data(d2, no_dots = FALSE))
  chk2 <- check_nca(nca2)
  flagged <- function(check) {
    x <- chk2$summary[chk2$summary[[check]] %in% TRUE, ]
    paste(x$ID, x$start)
  }
  expect_equal(flagged("leave_one_out"), "2 24")
  ## the outlier is the Cmax of the interval, not a secondary peak
  expect_equal(flagged("secondary_peak"), character(0))
  expect_equal(flagged("time_deviation"), "3 24")
  expect_equal(flagged("partial_auc"), "1 24")
  dev <- chk2$details$time_deviation
  expect_equal(dev$nominal_time_after_dose[dev$flag], 1)
  expect_equal(dev$tolerance[dev$flag], 0.2)
  ## the pre-dose sample at 24 h is 24 h after the previous dose
  expect_equal(unique(dev$nominal_time_after_dose[dev$nominal_time == 24]), 24)
  loo <- chk2$details$leave_one_out
  expect_equal(unique(loo$time[loo$flag]), 28)
  ## leave-one-out reproduces the NCA of the data without the point
  is_outlier <- d2$ID == 2 & d2$EVID == 0 & d2$NTIME == 28
  nca_drop <- suppressWarnings(run_check_nca_data(d2[!is_outlier, ], no_dots = FALSE))
  pick <- function(x) x[x$ID == 2 & x$nca_start == 24, ]
  at_outlier <- loo[loo$ID == 2 & loo$start == 24 & loo$time == 28, ]
  expect_equal(at_outlier$cmax_change, pick(nca_drop)$cmax / pick(nca2)$cmax - 1)
  expect_equal(at_outlier$auclast_change, pick(nca_drop)$auclast / pick(nca2)$auclast - 1)
  pa <- chk2$details$partial_auc
  expect_true(pa$consecutive_missing[pa$ID == 1 & pa$start == 24])
  expect_false(any(pa$boundary_missing))
})

test_that("check_nca() reports times on the scale of the data for later intervals", {
  ## PK data only, with user-specified intervals: lambda-z is calculated for
  ## each interval
  rel <- c(0, 0.25, 0.5, 0.75, 1, 1.5, 2, 3, 4, 6, 8, 12, 16)
  times <- c(rel, 24 + rel, 48)
  ka <- 2
  k <- 0.3
  dv <- vapply(times, function(t) {
    tad <- t - c(0, 24)[c(0, 24) < t]
    sum(100 / 20 * ka / (ka - k) * (exp(-k * tad) - exp(-ka * tad)))
  }, numeric(1))
  d <- data.frame(ID = 1, TIME = times, NTIME = times, DV = dv)
  nca <- suppressMessages(run_nca(
    d,
    dictionary = list(subject_id = "ID", time = "TIME", conc = "DV", time_nominal = "NTIME"),
    intervals = data.frame(start = c(0, 24), end = c(24, 48)),
    no_dots = FALSE
  ))
  chk <- check_nca(nca)
  expect_equal(chk$summary$start, c(0, 24))
  expect_false(any(chk$summary$any_flag))
  expect_false(anyNA(chk$summary[, nca_check_names()]))
  second <- chk$details$tmax_in_lambda_z[chk$details$tmax_in_lambda_z$start == 24, ]
  expect_equal(second$tmax, 25)
  expect_true(second$lambda_z_time_first > 25)
  fits <- chk$details$lambda_z_ambiguity
  expect_equal(as.numeric(tapply(fits$selected, fits$start, sum)), c(1, 1))
  expect_true(all(fits$time_first[fits$start == 24] > 25))
  expect_true(all(fits$time_first[fits$start == 0] < 24))
})

test_that("time deviations are attributed to the interval of the nominal time", {
  d <- make_check_nca_data(n = 2)
  d$TIME[d$ID == 1 & d$EVID == 0 & d$NTIME == 12] <- 15
  nca <- run_check_nca_data(d, intervals = data.frame(start = 0, end = 12))
  chk <- check_nca(nca, checks = "time_deviation")
  expect_equal(chk$summary$time_deviation, c(TRUE, FALSE))
})

test_that("leave-one-out is not evaluated when nothing can be compared", {
  d <- make_check_nca_data(n = 1)
  nca <- run_check_nca_data(d)
  res <- attr(nca, "PKNCA_object")
  ## pretend only half-life was calculated, and make it impossible to estimate
  res$result <- res$result[res$result$PPTESTCD == "half_life", ]
  res$data$options$min.hl.points <- 50
  chk <- suppressWarnings(check_nca(res, checks = "leave_one_out"))
  expect_true(is.na(chk$summary$leave_one_out))
})

test_that("check_nca() handles PKNCA results created directly", {
  t <- c(0, 1, 2, 4, 8, 12, 24)
  d <- rbind(
    data.frame(id = 1, analyte = "A", t = t, conc = c(0, 10, 8, 5, 2.5, 1.2, 0.3)),
    data.frame(id = 1, analyte = "B", t = t, conc = c(0, 5, 6, 4, 2, 1, 0.25)),
    data.frame(id = 2, analyte = "A", t = t, conc = c(0, 9, 8, 5, 2.4, 1.1, 0.3)),
    data.frame(id = 2, analyte = "B", t = t, conc = c(0, 4, 6, 4, 2, 2.6, 0.25))
  )
  d$t[d$id == 2 & d$analyte == "A" & d$t == 12] <- 12.15  # 9 min late
  d$nominal <- round(d$t)
  d$excl <- ""  # PKNCA treats an empty string as not excluded
  conc_obj <- PKNCA::PKNCAconc(
    d, conc ~ t | id / analyte,
    exclude = "excl", timeu = "min", concu = "ng/mL"
  )
  data_obj <- PKNCA::PKNCAdata(
    conc_obj,
    intervals = data.frame(start = 0, end = Inf, cmax = TRUE, auclast = TRUE, half.life = TRUE),
    options = list(keep_interval_cols = "label")
  )
  data_obj$intervals$label <- "full"
  res <- suppressMessages(PKNCA::pk.nca(data_obj))
  chk <- check_nca(res, nominal_time = "nominal")

  ## analytes are kept as separate profiles
  expect_equal(chk$summary$id, c(1, 1, 2, 2))
  expect_equal(chk$summary$analyte, c("A", "B", "A", "B"))
  expect_equal(chk$summary$secondary_peak, c(FALSE, FALSE, FALSE, TRUE))
  expect_false(anyNA(chk$summary$leave_one_out))
  expect_equal(nrow(chk$details$leave_one_out), sum(d$conc > 0) - 2 * 4)
  ## time unit from the units stored with the data: 9 min is within 10 min
  expect_equal(min(chk$details$time_deviation$tolerance), 10)
  expect_false(any(chk$summary$time_deviation))

  ## without a time parameter in the results
  data_cmax <- PKNCA::PKNCAdata(conc_obj, intervals = data.frame(start = 0, end = Inf, cmax = TRUE))
  res_cmax <- suppressMessages(PKNCA::pk.nca(data_cmax))
  chk_cmax <- check_nca(res_cmax, checks = "time_deviation", nominal_time = "nominal")
  expect_equal(min(chk_cmax$details$time_deviation$tolerance), 10)

  ## sparse NCA is not supported
  sparse_obj <- PKNCA::PKNCAconc(d[d$analyte == "A", ], conc ~ t | id, sparse = TRUE)
  res$data$conc <- sparse_obj
  expect_error(check_nca(res), "sparse")
})

test_that("run_nca() keeps the position of the verbose argument", {
  args <- names(formals(run_nca))
  expect_true(which(args == "checks") > which(args == "..."))
  expect_true(which(args == "verbose") < which(args == "..."))
})

test_that("lambda-z windows use the BLQ rules of the analysis", {
  ## BLQ at the end is replaced by a positive value, and part of the fit
  t <- c(0, 1, 2, 4, 8, 12, 16, 24)
  d <- data.frame(id = 1, t = t, conc = c(0, 10, 8, 5.4, 2.4, 1.1, 0.5, 0))
  data_obj <- PKNCA::PKNCAdata(
    PKNCA::PKNCAconc(d, conc ~ t | id),
    intervals = data.frame(start = 0, end = Inf, cmax = TRUE, half.life = TRUE),
    options = list(conc.blq = list(first = "keep", middle = "drop", last = 0.1))
  )
  res <- suppressMessages(PKNCA::pk.nca(data_obj))
  chk <- check_nca(res, checks = "lambda_z_ambiguity")
  fits <- chk$details$lambda_z_ambiguity
  expect_equal(sum(fits$selected), 1)
  ## 6 points after Tmax, including the replaced BLQ at 24 h
  expect_equal(max(fits$n_points), 6)
  expect_equal(nca_observed_tmax(data.frame(.time = 1:3, .conc = c(2, 2, 1)), 0, list(first.tmax = FALSE)), 2)
  expect_equal(nca_observed_tmax(data.frame(.time = 1:3, .conc = c(2, 2, 1)), 0, list(first.tmax = TRUE)), 1)
})

test_that("leave-one-out handles subjects without doses and interval columns", {
  t <- c(0, 1, 2, 4, 8, 12, 24)
  d <- rbind(
    data.frame(id = 1, t = t[1:4], conc = c(0, 10, 8, 5)),
    data.frame(id = 2, t = t, conc = c(0, 9, 8, 5, 2.4, 1.1, 0.3))
  )
  conc_obj <- PKNCA::PKNCAconc(d, conc ~ t | id)
  dose_obj <- PKNCA::PKNCAdose(data.frame(id = 1, t = 0, dose = 100), dose ~ t | id)
  intervals <- data.frame(
    start = 0, end = Inf, cmax = TRUE, auclast = TRUE, impute = "start_conc0"
  )
  data_obj <- PKNCA::PKNCAdata(conc_obj, dose_obj, intervals = intervals, impute = "impute")
  data_obj$intervals$label <- "full"
  res <- suppressMessages(suppressWarnings(PKNCA::pk.nca(data_obj)))
  ## only the subject without a dose has enough points; interval columns to
  ## keep are set globally, not stored with the analysis
  res$data$options$keep_interval_cols <- NULL
  withr::defer(restore_pknca_options(PKNCA::PKNCA.options(default = TRUE)))
  PKNCA::PKNCA.options(keep_interval_cols = "label")
  chk <- check_nca(res, checks = "leave_one_out")
  expect_equal(chk$summary$leave_one_out, c(NA, FALSE))
  expect_equal(nrow(chk$details$leave_one_out), 4)
})

test_that("partial AUC check uses the Tmax of the analysis and needs nominal times", {
  d <- make_check_nca_data(n = 3)
  pk <- d$EVID == 0
  ## subject 1: tied peak at 1 and 2 h, sample after the second peak missing
  d$DV[d$ID == 1 & pk & d$NTIME == 2] <- d$DV[d$ID == 1 & pk & d$NTIME == 1]
  d$DV[d$ID == 1 & pk & d$NTIME == 1.5] <- 3
  d <- d[!(d$ID == 1 & d$EVID == 0 & d$NTIME == 3), ]
  ## subject 3: no nominal times
  d$NTIME[d$ID == 3] <- NA
  pk_data <- d[d$EVID == 0, ]
  run_pknca <- function(first_tmax) {
    data_obj <- PKNCA::PKNCAdata(
      PKNCA::PKNCAconc(pk_data, DV ~ TIME | ID, time.nominal = "NTIME"),
      intervals = data.frame(start = 0, end = 12, cmax = TRUE, tmax = TRUE),
      options = list(first.tmax = first_tmax)
    )
    suppressMessages(PKNCA::pk.nca(data_obj))
  }
  chk <- check_nca(run_pknca(FALSE), checks = "partial_auc")
  out <- chk$details$partial_auc
  expect_equal(out$tmax_adjacent_missing, c(TRUE, FALSE, NA))
  expect_equal(chk$summary$partial_auc, c(TRUE, FALSE, NA))
  ## with the first of the tied peaks as Tmax, the neighbours are present
  chk_first <- check_nca(run_pknca(TRUE), checks = "partial_auc")
  expect_false(chk_first$details$partial_auc$tmax_adjacent_missing[1])
})

test_that("check_nca() rejects profiles it cannot identify", {
  t <- c(0, 1, 2, 4, 8, 12, 24)
  d <- data.frame(id = 1, flag = "a", t = t, conc = c(0, 10, 8, 5, 2.4, 1.1, 0.3))
  intervals <- data.frame(start = 0, end = Inf, cmax = TRUE)
  res <- suppressMessages(PKNCA::pk.nca(
    PKNCA::PKNCAdata(PKNCA::PKNCAconc(d, conc ~ t | flag + id), intervals = intervals)
  ))
  expect_error(check_nca(res), "rename")
  ## two intervals with the same start and end
  res <- suppressMessages(PKNCA::pk.nca(
    PKNCA::PKNCAdata(PKNCA::PKNCAconc(d, conc ~ t | id), intervals = rbind(intervals, intervals))
  ))
  expect_error(check_nca(res), "not uniquely identified")
})

test_that("check_nca() handles repeated checks and empty results", {
  d <- make_check_nca_data(n = 1)
  nca <- run_check_nca_data(d)
  chk <- check_nca(nca, checks = c("secondary_peak", "tmax_in_lambda_z", "secondary_peak"))
  expect_named(chk$details, c("secondary_peak", "tmax_in_lambda_z"))
  expect_false(chk$summary$any_flag)
  res <- attr(nca, "PKNCA_object")
  res$result <- res$result[0, ]
  expect_error(check_nca(res), "nothing to check")
  ## missing group values are not confused with the literal value "NA"
  expect_false(identical(
    nca_key(data.frame(a = NA_character_), "a"),
    nca_key(data.frame(a = "NA"), "a")
  ))
})

test_that("leave-one-out keeps an interval imputation column that is used implicitly", {
  d <- data.frame(id = 1, t = c(1, 2, 3, 4, 6, 8, 12), conc = c(10, 9, 7.5, 6, 4, 2.4, 1.1))
  data_obj <- PKNCA::PKNCAdata(
    PKNCA::PKNCAconc(d, conc ~ t | id),
    intervals = data.frame(start = 0, end = Inf, auclast = TRUE, impute = "start_conc0")
  )
  res <- suppressMessages(PKNCA::pk.nca(data_obj))
  chk <- check_nca(res, checks = "leave_one_out")
  ## without imputation at the start of the interval, AUClast is not
  ## calculated and nothing could be compared
  expect_false(is.na(chk$summary$leave_one_out))
  expect_false(anyNA(chk$details$leave_one_out$auclast_change))
})

test_that("nominal dose times are used for the time after dose", {
  d <- make_check_nca_data(n = 1)
  ## dose given 1 hour late, sample planned at 0.5 h taken at 1.2 h
  d$TIME[d$EVID == 1] <- 1
  d$TIME[d$EVID == 0 & d$NTIME == 0.5] <- 1.2
  d <- d[!(d$EVID == 0 & d$NTIME %in% c(0.75, 1)), ]
  d <- d[order(d$TIME, -d$EVID), ]
  nca <- suppressWarnings(run_check_nca_data(d))
  dev <- check_nca(nca, checks = "time_deviation")$details$time_deviation
  at_sample <- dev[dev$nominal_time == 0.5, ]
  expect_equal(at_sample$nominal_time_after_dose, 0.5)
  expect_equal(at_sample$tolerance, 10 / 60)
  expect_true(at_sample$flag)
})

test_that("a failing leave-one-out replicate does not affect other replicates", {
  d <- make_check_nca_data(n = 2)
  nca <- run_check_nca_data(d)
  expected <- check_nca(nca, checks = "leave_one_out")

  ## PKNCA fails for all runs that include the 3rd replicate of the 2nd subject
  real_pk_nca <- PKNCA::pk.nca
  failing_time <- 0.75
  mockery::stub(nca_check_leave_one_out, "PKNCA::pk.nca", function(data, ...) {
    conc <- as.data.frame(data$conc$data)
    n_by_rep <- table(conc$.loo_id[conc$ID == 2 & conc$TIME == failing_time])
    all_reps <- unique(conc$.loo_id[conc$ID == 2])
    if(any(!all_reps %in% names(n_by_rep))) stop("cannot do NCA")
    real_pk_nca(data, ...)
  })
  out <- nca_check_leave_one_out(
    nca_check_context(attr(nca, "PKNCA_object"), NULL, NULL, NULL, nca_check_thresholds()),
    nca_check_thresholds()
  )
  expect_equal(out$flags$flag, c(FALSE, FALSE))
  failed <- out$details$ID == 2 & out$details$time == failing_time
  expect_equal(sum(failed), 1)
  expect_true(is.na(out$details$cmax_change[failed]))
  expect_equal(out$details$cmax_change[!failed], expected$details$leave_one_out$cmax_change[!failed])
  expect_equal(out$details$half_life_change[!failed], expected$details$leave_one_out$half_life_change[!failed])
})

test_that("run_nca() returns the NCA results when the checks fail", {
  d <- make_check_nca_data(n = 1)
  mockery::stub(run_nca, "check_nca", function(...) stop("something went wrong"))
  expect_warning(
    nca <- suppressMessages(run_nca(d, dictionary = dict_check_nca, checks = TRUE)),
    "could not be performed"
  )
  expect_equal(nrow(nca), 1)
  expect_null(attr(nca, "checks"))
})

test_that("secondary peaks: rebound after a BLQ trough and Cmax per dosing interval", {
  thr <- nca_check_thresholds()
  ## the rise from the BLQ at t=2 is not flagged, the later rebound is
  out <- nca_find_secondary_peak(c(10, 0, 4, 3, 4.5), 1:5, 10, thr, quant = c(TRUE, FALSE, TRUE, TRUE, TRUE))
  expect_equal(out$trough_time, 4)
  expect_equal(out$peak_time, 5)
  expect_equal(out$rise, 0.5)

  ## second dose at t=10: rise from 2 to 3 is small relative to the Cmax of
  ## the first dose, but not relative to the Cmax after the second dose
  points <- data.frame(
    .time = c(0, 1, 2, 4, 10, 11, 12, 14),
    .conc = c(0, 100, 50, 20, 5, 8, 2, 3),
    .quant = c(FALSE, rep(TRUE, 7))
  )
  p <- data.frame(start = 0, end = Inf)
  prof <- list(points = points, doses = data.frame(.time = c(0, 10)), w = list(cmax = 100))
  out <- nca_check_secondary_peak(p, prof, ctx = NULL, thr = thr)
  expect_true(out$flag)
  expect_equal(out$details$peak_time, 14)
  ## as a single dosing interval, only the rise to 8 is above 5% of Cmax
  prof$doses <- data.frame(.time = 0)
  expect_equal(nca_check_secondary_peak(p, prof, ctx = NULL, thr = thr)$details$peak_time, 11)
})

test_that("Tmax in lambda-z handles an imputed Tmax", {
  p <- data.frame(start = 0, end = Inf)
  points <- data.frame(.time = c(1, 2, 4), .conc = c(5, 3, 1), .incl_hl = FALSE, .excl_hl = FALSE)
  prof <- list(points = points, w = list(tmax = 0, lambda.z.time.first = 0))
  ctx <- list(options = list())
  expect_true(nca_check_tmax_in_lambda_z(p, prof, ctx, nca_check_thresholds())$flag)
  prof$w$lambda.z.time.first <- 1
  expect_false(nca_check_tmax_in_lambda_z(p, prof, ctx, nca_check_thresholds())$flag)
})

test_that("interval-specific settings override the options of the analysis", {
  ctx <- list(
    groups = "id",
    options = list(min.hl.points = 3, first.tmax = TRUE),
    intervals = data.frame(id = c(1, 2), start = 0, end = Inf, min.hl.points = c(8, NA))
  )
  expect_equal(nca_profile_options(ctx, data.frame(id = 1, start = 0, end = Inf))$min.hl.points, 8)
  expect_equal(nca_profile_options(ctx, data.frame(id = 2, start = 0, end = Inf))$min.hl.points, 3)
  expect_equal(nca_profile_options(ctx, data.frame(id = 3, start = 0, end = Inf))$min.hl.points, 3)
  expect_true(is.na(nca_interval_row(ctx, data.frame(id = 1, start = 0, end = 24))))
})

test_that("partial AUC boundaries follow a dose that was not given at its nominal time", {
  d <- make_check_nca_data(n = 2)
  ## dose and all samples 3 minutes late
  d$TIME <- d$TIME + 0.05
  nca <- suppressWarnings(run_check_nca_data(d))
  chk <- check_nca(nca, checks = "partial_auc", partial_auc = data.frame(start = 0.05, end = 12.05))
  expect_equal(chk$details$partial_auc$boundary_missing, c(FALSE, FALSE))
  expect_equal(chk$details$partial_auc$n_scheduled, c(12, 12))
  expect_equal(chk$details$partial_auc$flag, c(FALSE, FALSE))
})

test_that("an inferred dose is planned at time 0", {
  ## dose amount as column on the PK rows, sampling starts at 2 h
  d <- make_check_nca_data(n = 1)
  d <- d[d$EVID == 0 & d$TIME >= 2, c("ID", "TIME", "NTIME", "DV")]
  d$DOSE <- 100
  d$TIME[d$NTIME == 3] <- 3.3
  nca <- suppressMessages(run_nca(
    d,
    dictionary = list(subject_id = "ID", time = "TIME", conc = "DV", dose = "DOSE", time_nominal = "NTIME")
  ))
  dev <- check_nca(nca, checks = "time_deviation")$details$time_deviation
  at_sample <- dev[dev$nominal_time == 3, ]
  expect_equal(at_sample$nominal_time_after_dose, 3)
  expect_equal(at_sample$tolerance, 0.6)
  expect_false(at_sample$flag)
})

test_that("leave-one-out only uses the half-life for points outside the lambda-z fit", {
  d <- make_check_nca_data(n = 1)
  ## point in the terminal phase that strongly affects the half-life
  d$DV[d$EVID == 0 & d$TIME == 16] <- d$DV[d$EVID == 0 & d$TIME == 16] * 3
  nca <- run_check_nca_data(d, no_dots = FALSE)
  ## only look at the half-life, with a low threshold
  thresholds <- list(loo_half_life = 0.01, loo_cmax = Inf, loo_auclast = Inf, loo_aucinf = Inf)
  chk <- check_nca(nca, checks = "leave_one_out", thresholds = thresholds)
  loo <- chk$details$leave_one_out
  res <- as.data.frame(attr(nca, "PKNCA_object")$result)
  time_first <- res$PPORRES[res$PPTESTCD == "lambda.z.time.first"]
  expect_equal(loo$in_lambda_z_fit, loo$time >= time_first)
  expect_true(any(loo$in_lambda_z_fit) && any(!loo$in_lambda_z_fit))
  ## points in the fit change the half-life, but are not flagged for it
  in_fit <- loo[loo$in_lambda_z_fit, ]
  expect_true(any(abs(in_fit$half_life_change) > 0.01))
  expect_false(any(in_fit$flag))
  outside <- loo[!loo$in_lambda_z_fit, ]
  expect_equal(outside$flag, abs(outside$half_life_change) > 0.01)
})

test_that("secondary peaks are only evaluated after Tmax", {
  d <- make_check_nca_data(n = 1)
  ## dip during absorption, followed by the main peak
  d$DV[d$EVID == 0 & d$TIME == 0.5] <- 0.5
  nca <- run_check_nca_data(d)
  expect_false(check_nca(nca, checks = "secondary_peak")$summary$secondary_peak)
})
