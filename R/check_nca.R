#' Quality checks on the results of a non-compartmental analysis
#'
#' Runs a set of checks on a finished NCA and flags profiles (one profile is
#' one subject / group / NCA interval) that deserve a closer look. Most checks
#' are computed from the NCA results and the concentration data. Only the
#' leave-one-out check re-runs PKNCA, and does so in a single run.
#'
#' @section Checks:
#'
#' - `lambda_z_ambiguity`: PKNCA fits lambda-z on every tail window (the last
#'   `min.hl.points` points, then one more, etc.) and reports the best one.
#'   Here the same fits are repeated with `PKNCA::pk.calc.half.life()`. A
#'   profile is flagged when another window with lambda-z > 0 has an adjusted
#'   R-squared within 0.005 of the selected fit (or higher), while its
#'   half-life differs by more than 20%. This is also evaluated for profiles
#'   with manually selected points (`include_lambda_z`), where the manual fit
#'   is compared to the automatic tail windows.
#' - `leave_one_out`: each quantifiable point in a profile is dropped in turn
#'   and the NCA is repeated. A profile is flagged when dropping a single
#'   point changes Cmax by more than 30%, AUClast by more than 20%, AUCinf
#'   (observed or predicted) by more than 40%, or half-life by more than 50%.
#'   The first and last quantifiable point of a profile are not dropped,
#'   since removing these shortens the profile and changes the results by
#'   construction. The change in half-life is only used for points that are
#'   not part of the lambda-z fit: removing one of the few points of the fit
#'   reflects how well lambda-z is determined rather than an anomalous point
#'   (the effect of these points is still evaluated through AUCinf). Profiles
#'   with fewer than 6 quantifiable points are skipped. Only parameters that
#'   were part of the original NCA for the interval are compared.
#' - `partial_auc`: for NCA intervals with a finite end (or the intervals in
#'   `partial_auc`), flags when the sample at the start or end of the interval
#'   is missing or was drawn outside the time window (see `time_deviation`),
#'   when a scheduled sample next to Tmax is missing, or when 2 or more
#'   consecutive scheduled samples are missing. Requires nominal times. The
#'   expected sampling schedule is the set of nominal times of all subjects
#'   that share the same grouping (all grouping variables except the subject).
#' - `tmax_in_lambda_z`: flags when Tmax is one of the points used in the
#'   lambda-z regression.
#'
#'   Both lambda-z checks are only evaluated for intervals for which lambda-z
#'   was calculated. For multi-dose data, where PKNCA selects the intervals
#'   from the dosing schedule, this is usually only the last interval or none.
#' - `secondary_peak`: after Tmax, flags a concentration that is more than
#'   20% above a preceding trough and more than 5% of Cmax, with both the
#'   trough and the peak at or above the LLOQ. Rises before Tmax (e.g. a dip
#'   during absorption) are not flagged.
#'   When several doses are given within an NCA interval, each dosing interval
#'   is evaluated separately, using the Cmax and Tmax of that dosing interval.
#' - `time_deviation`: flags samples where the actual time differs from the
#'   nominal time by more than the larger of 10 minutes and 20% of the nominal
#'   time after dose. Requires nominal times. Nominal times before 0 are set
#'   to 0, as `run_nca()` does for the actual times.
#'
#' @section Reproducing the original NCA:
#'
#' The leave-one-out check re-runs PKNCA with the options stored in the
#' results object. PKNCA stores all options that were active during the
#' analysis there, so the re-run uses the same settings as the original
#' analysis, regardless of the currently active `PKNCA::PKNCA.options()`.
#'
#' @param nca output from `run_nca()`, or a `PKNCAresults` object. Not
#' supported are results of a sparse NCA, multiple intervals with the same
#' start and end for a group, and grouping variables that are only present in
#' the dose data.
#' @param checks character vector with the checks to perform, by default all
#' of them. See the *Checks* section.
#' @param nominal_time name of the column in the concentration data with the
#' nominal (planned) sampling times, on the same time scale as the time
#' column used for the NCA. If `NULL` (default), the nominal time column
#' registered in the PKNCA object is used (`dictionary$time_nominal` in
#' `run_nca()`). Without nominal times, the `partial_auc` and
#' `time_deviation` checks are not evaluated.
#' @param lloq lower limit of quantification, either a single number or the
#' name of a column in the concentration data. If `NULL` (default), all
#' concentrations above 0 are considered quantifiable.
#' @param partial_auc optional data.frame with `start` and `end` columns, with
#' the intervals to evaluate in the `partial_auc` check. By default, all NCA
#' intervals with a finite end are evaluated.
#' @param thresholds named list to override the default thresholds:
#' `lambda_z_adj_r_squared` (0.005), `lambda_z_half_life` (0.2), `loo_cmax`
#' (0.3), `loo_auclast` (0.2), `loo_half_life` (0.5), `loo_aucinf` (0.4),
#' `loo_min_points` (6), `peak_rise` (0.2), `peak_cmax_fraction` (0.05),
#' `time_abs_minutes` (10), `time_rel` (0.2), `consecutive_missing` (2).
#' @param time_unit unit of the time column, e.g. `"h"`, `"min"` or `"day"`,
#' used to convert the 10 minute time window. If `NULL` (default), the unit
#' is taken from the units in the NCA results (if `units` were specified in
#' `run_nca()`), and otherwise assumed to be hours.
#' @param verbose verbose output?
#'
#' @returns A list with:
#'
#' - `summary`: data.frame with one row per profile, a logical column for each
#'   check (`TRUE` = flagged, `NA` = not evaluated) and `any_flag`.
#' - `details`: named list with a data.frame for each check, with the numbers
#'   behind the flags (`NULL` if there is nothing to report for a check).
#' - `thresholds`: the thresholds that were used.
#'
#' @examples
#' \dontrun{
#' nca <- run_nca(data)
#' chk <- check_nca(nca, nominal_time = "NTIME")
#' chk$summary
#' chk$details$leave_one_out
#' }
#'
#' @export
check_nca <- function(
  nca,
  checks = c(
    "lambda_z_ambiguity",
    "leave_one_out",
    "partial_auc",
    "tmax_in_lambda_z",
    "secondary_peak",
    "time_deviation"
  ),
  nominal_time = NULL,
  lloq = NULL,
  partial_auc = NULL,
  thresholds = list(),
  time_unit = NULL,
  verbose = FALSE
) {
  checks <- unique(match.arg(checks, nca_check_names(), several.ok = TRUE))
  res <- if(inherits(nca, "PKNCAresults")) nca else attr(nca, "PKNCA_object")
  if(!inherits(res, "PKNCAresults")) {
    cli::cli_abort("`nca` should be the output from `run_nca()` or a `PKNCAresults` object.")
  }
  if(!is.null(partial_auc) &&
     (!inherits(partial_auc, "data.frame") || !all(c("start", "end") %in% names(partial_auc)))) {
    cli::cli_abort("`partial_auc` should be a data.frame with columns `start` and `end`.")
  }
  if(nrow(as.data.frame(res$result)) == 0 ||
     !all(c("start", "end", "PPTESTCD", "PPORRES") %in% names(res$result))) {
    cli::cli_abort("The NCA results do not contain any calculated parameters, nothing to check.")
  }
  if("data_sparse" %in% names(res$data$conc)) {
    cli::cli_abort("`check_nca()` does not support sparse NCA results.")
  }
  thresholds <- nca_check_thresholds(thresholds)
  ctx <- nca_check_context(res, nominal_time, lloq, time_unit, thresholds)
  groups <- ctx$groups
  profiles <- ctx$profiles
  id_cols <- c(groups, "start", "end")
  if(is.null(ctx$nominal_time) && any(c("partial_auc", "time_deviation") %in% checks)) {
    cli::cli_alert_warning(
      "No nominal times available, checks `partial_auc` and `time_deviation` are not evaluated. Use the `nominal_time` argument."
    )
  }

  ## Checks that only need the results and the concentration data
  per_profile <- c("lambda_z_ambiguity", "tmax_in_lambda_z", "secondary_peak", "time_deviation")
  flags <- list()
  details <- list()
  for(chk in intersect(checks, per_profile)) {
    if(verbose) cli::cli_alert_info("Running check: {chk}")
    out <- lapply(seq_len(nrow(profiles)), function(i) {
      p <- profiles[i, , drop = FALSE]
      x <- do.call(
        paste0("nca_check_", chk),
        list(p = p, prof = nca_profile_data(ctx, p), ctx = ctx, thr = thresholds)
      )
      list(
        flag = cbind(p[, id_cols, drop = FALSE], flag = x$flag, row.names = NULL),
        details = if(!is.null(x$details) && nrow(x$details) > 0) {
          cbind(p[rep(1, nrow(x$details)), id_cols, drop = FALSE], x$details, row.names = NULL)
        }
      )
    })
    flags[[chk]] <- dplyr::bind_rows(lapply(out, `[[`, "flag"))
    chk_details <- as.data.frame(dplyr::bind_rows(lapply(out, `[[`, "details")))
    if(nrow(chk_details) > 0) details[[chk]] <- chk_details
  }
  ## time deviations are reported per sample, not per interval
  if("time_deviation" %in% checks) {
    details$time_deviation <- nca_time_deviation_details(ctx)
  }

  if("partial_auc" %in% checks) {
    if(verbose) cli::cli_alert_info("Running check: partial_auc")
    out <- nca_check_partial_auc(ctx, partial_auc, thresholds)
    flags$partial_auc <- out$flags
    details$partial_auc <- out$details
  }

  if("leave_one_out" %in% checks) {
    if(verbose) cli::cli_alert_info("Running check: leave_one_out")
    out <- nca_check_leave_one_out(ctx, thresholds, verbose = verbose)
    flags$leave_one_out <- out$flags
    details$leave_one_out <- out$details
  }

  ## Summary: one row per profile, one column per check
  summary <- profiles[, id_cols, drop = FALSE]
  for(chk in checks) {
    f <- flags[[chk]]
    names(f)[names(f) == "flag"] <- chk
    summary <- merge(summary, f, by = id_cols, all = TRUE, sort = FALSE)
  }
  summary$any_flag <- rowSums(summary[, checks, drop = FALSE], na.rm = TRUE) > 0
  summary <- summary[do.call(order, unname(as.list(summary[, id_cols, drop = FALSE]))), , drop = FALSE]
  rownames(summary) <- NULL

  list(
    summary = summary,
    details = stats::setNames(lapply(checks, function(chk) details[[chk]]), checks),
    thresholds = thresholds
  )
}

#' Names of the available NCA checks
#' @noRd
nca_check_names <- function() {
  c(
    "lambda_z_ambiguity",
    "leave_one_out",
    "partial_auc",
    "tmax_in_lambda_z",
    "secondary_peak",
    "time_deviation"
  )
}

#' Default thresholds for the NCA checks, with user overrides
#' @noRd
nca_check_thresholds <- function(thresholds = list()) {
  defaults <- list(
    lambda_z_adj_r_squared = 0.005,
    lambda_z_half_life = 0.2,
    loo_cmax = 0.3,
    loo_auclast = 0.2,
    loo_half_life = 0.5,
    loo_aucinf = 0.4,
    loo_min_points = 6,
    peak_rise = 0.2,
    peak_cmax_fraction = 0.05,
    time_abs_minutes = 10,
    time_rel = 0.2,
    consecutive_missing = 2
  )
  if(is.null(thresholds)) thresholds <- list()
  if(!is.list(thresholds) || (length(thresholds) > 0 && is.null(names(thresholds)))) {
    cli::cli_abort("`thresholds` should be a named list.")
  }
  unknown <- setdiff(names(thresholds), names(defaults))
  if(length(unknown) > 0) {
    cli::cli_abort("Unknown threshold{?s}: {.val {unknown}}.")
  }
  for(key in names(thresholds)) {
    value <- thresholds[[key]]
    if(!is.numeric(value) || length(value) != 1 || is.na(value) || value < 0) {
      cli::cli_abort("Threshold {.val {key}} should be a single non-negative number.")
    }
    defaults[[key]] <- value
  }
  defaults
}

#' Number of minutes in a time unit
#' @noRd
nca_minutes_per_time_unit <- function(unit) {
  if(is.null(unit) || length(unit) != 1 || is.na(unit)) return(NA_real_)
  unit <- tolower(trimws(as.character(unit)))
  known <- list(
    "1/60" = c("s", "sec", "secs", "second", "seconds"),
    "1" = c("min", "mins", "minute", "minutes"),
    "60" = c("h", "hr", "hrs", "hour", "hours"),
    "1440" = c("d", "day", "days"),
    "10080" = c("w", "wk", "wks", "week", "weeks")
  )
  for(key in names(known)) {
    if(unit %in% known[[key]]) return(eval(parse(text = key)))
  }
  NA_real_
}

#' Key identifying the group of each row
#' @noRd
nca_key <- function(df, cols) {
  if(length(cols) == 0) return(rep("all", nrow(df)))
  ## keep missing values distinct from the literal value "NA"
  values <- lapply(unname(as.list(as.data.frame(df)[, cols, drop = FALSE])), function(x) {
    ifelse(is.na(x), "\001NA", as.character(x))
  })
  do.call(paste, c(values, sep = "\r"))
}

#' Are the values in `x` present in `table`, allowing for rounding errors
#' @noRd
nca_time_in <- function(x, table) {
  vapply(x, function(value) any(abs(table - value) < 1e-8), logical(1))
}

#' Gather everything the checks need from a PKNCA results object
#' @noRd
nca_check_context <- function(res, nominal_time, lloq, time_unit, thresholds) {
  conc_obj <- res$data$conc
  cols <- conc_obj$columns
  conc <- as.data.frame(conc_obj$data)
  ## all grouping columns, including the analyte (`conc ~ time | subject / analyte`)
  analyte <- cols$groups$group_analyte
  groups <- unique(c(cols$groups$group_vars, analyte))

  reserved <- intersect(groups, c("start", "end", "flag", "any_flag", nca_check_names()))
  if(length(reserved) > 0) {
    cli::cli_abort("Grouping column{?s} {.val {reserved}} cannot be used with `check_nca()`, please rename.")
  }

  if(is.null(nominal_time) && length(cols$time.nominal) == 1) {
    nominal_time <- cols$time.nominal
  }
  if(!is.null(nominal_time) &&
     (!is.character(nominal_time) || length(nominal_time) != 1 || !nominal_time %in% names(conc))) {
    cli::cli_abort("`nominal_time` should be the name of a column in the concentration data.")
  }

  ## Points, with standardized column names. PKNCA treats both `NA` and an
  ## empty string in the exclude column as not excluded.
  is_excluded <- function(x) !is.na(x) & !(as.character(x) %in% "")
  flag_col <- function(col) {
    if(length(col) == 1 && col %in% names(conc)) conc[[col]] %in% TRUE else rep(FALSE, nrow(conc))
  }
  pts <- conc[, groups, drop = FALSE]
  pts$.row <- seq_len(nrow(conc))
  pts$.time <- as.numeric(conc[[cols$time]])
  pts$.conc <- as.numeric(conc[[cols$concentration]])
  pts$.excluded <- if(length(cols$exclude) == 1 && cols$exclude %in% names(conc)) {
    is_excluded(conc[[cols$exclude]])
  } else {
    FALSE
  }
  pts$.excl_hl <- flag_col(cols$exclude_half.life)
  pts$.incl_hl <- flag_col(cols$include_half.life)
  pts$.lloq <- NA_real_
  if(!is.null(lloq)) {
    if(is.numeric(lloq) && length(lloq) == 1) {
      pts$.lloq <- lloq
    } else if(is.character(lloq) && length(lloq) == 1 && lloq %in% names(conc)) {
      pts$.lloq <- as.numeric(conc[[lloq]])
    } else {
      cli::cli_abort("`lloq` should be a single number, or the name of a column in the concentration data.")
    }
  }
  pts$.quant <- !is.na(pts$.conc) & pts$.conc > 0 &
    (is.na(pts$.lloq) | pts$.conc >= pts$.lloq)
  pts$.key <- nca_key(pts, groups)

  ## Doses
  dose <- NULL
  dose_groups <- character(0)
  if(inherits(res$data$dose, "PKNCAdose")) {
    dose_cols <- res$data$dose$columns
    dose_df <- as.data.frame(res$data$dose$data)
    if(length(dose_cols$time) == 1 && dose_cols$time %in% names(dose_df)) {
      dose_groups <- intersect(dose_cols$groups$group_vars, groups)
      dose <- dose_df[, dose_groups, drop = FALSE]
      dose$.time <- as.numeric(dose_df[[dose_cols$time]])
      duration <- if(length(dose_cols$duration) == 1 && dose_cols$duration %in% names(dose_df)) {
        as.numeric(dose_df[[dose_cols$duration]])
      } else {
        rep(0, nrow(dose_df))
      }
      dose$.duration <- ifelse(is.na(duration), 0, duration)
      ## nominal dose time if available, used for the nominal time after dose
      dose$.nominal <- dose$.time
      if(length(dose_cols$time.nominal) == 1 && dose_cols$time.nominal %in% names(dose_df)) {
        dose_nominal <- as.numeric(dose_df[[dose_cols$time.nominal]])
        dose$.nominal <- ifelse(is.na(dose_nominal), dose$.time, dose_nominal)
      }
      dose_excluded <- if(length(dose_cols$exclude) == 1 && dose_cols$exclude %in% names(dose_df)) {
        is_excluded(dose_df[[dose_cols$exclude]])
      } else {
        rep(FALSE, nrow(dose_df))
      }
      dose <- dose[!dose_excluded & !is.na(dose$.time), , drop = FALSE]
      dose$.key <- nca_key(dose, dose_groups)
      if(nrow(dose) == 0) dose <- NULL
    }
  }
  dose_by_key <- if(is.null(dose)) list() else split(dose, dose$.key)

  ## Results, with PKNCA parameter names
  result <- as.data.frame(res$result)
  result$PPTESTCD <- gsub("_", ".", result$PPTESTCD, fixed = TRUE)
  if(any(duplicated(result[, c(groups, "start", "end", "PPTESTCD"), drop = FALSE]))) {
    cli::cli_abort(c(
      "NCA profiles are not uniquely identified by the grouping of the concentration data and the start and end of the interval.",
      "i" = "`check_nca()` does not support multiple intervals with the same start and end for a group, or grouping variables that are only present in the dose data."
    ))
  }
  wide <- result[, c(groups, "start", "end", "PPTESTCD", "PPORRES"), drop = FALSE] %>%
    tidyr::pivot_wider(names_from = "PPTESTCD", values_from = "PPORRES") %>%
    as.data.frame()
  wide$.key <- nca_key(wide, groups)
  profiles <- wide[, c(groups, "start", "end", ".key"), drop = FALSE]

  ## Time window, in the unit of the time column
  if(is.null(time_unit) && "PPORRESU" %in% names(result)) {
    unit <- result$PPORRESU[result$PPTESTCD %in% c("tmax", "tlast", "half.life")]
    unit <- unique(unit[!is.na(unit)])
    if(length(unit) > 0) time_unit <- unit[1]
  }
  ## no time parameter in the results: use the units stored with the data
  units_table <- res$data$units
  if(is.null(time_unit) && is.data.frame(units_table) &&
     all(c("PPTESTCD", "PPORRESU") %in% names(units_table))) {
    unit <- units_table$PPORRESU[units_table$PPTESTCD %in% "tmax"]
    unit <- unique(unit[!is.na(unit)])
    if(length(unit) > 0) time_unit <- unit[1]
  }
  if(is.null(time_unit) && length(conc_obj$units$timeu) == 1) {
    time_unit <- as.character(conc_obj$units$timeu)
  }
  minutes_per_unit <- 60
  if(!is.null(time_unit)) {
    minutes_per_unit <- nca_minutes_per_time_unit(time_unit)
    if(is.na(minutes_per_unit)) {
      cli::cli_alert_warning("Time unit {.val {time_unit}} not recognized, assuming times are in hours.")
      minutes_per_unit <- 60
    }
  }

  ## Deviation between actual and nominal time, per sample
  pts$.nominal <- NA_real_
  pts$.tad <- NA_real_
  pts$.tdev <- NA_real_
  pts$.ttol <- NA_real_
  if(!is.null(nominal_time)) {
    nominal <- as.numeric(conc[[nominal_time]])
    pts$.nominal <- ifelse(!is.na(nominal) & nominal < 0, 0, nominal)
    ## nominal time after the last dose before the sample
    pts$.tad <- pts$.nominal
    if(!is.null(dose)) {
      dose_key <- nca_key(pts, dose_groups)
      for(key in unique(dose_key)) {
        dose_times <- sort(dose_by_key[[key]]$.nominal)
        if(length(dose_times) == 0) next
        idx <- which(dose_key == key)
        last_dose <- findInterval(pts$.nominal[idx], dose_times, left.open = TRUE)
        ref <- dose_times[pmax(last_dose, 1)]
        pts$.tad[idx] <- abs(pts$.nominal[idx] - ref)
      }
    }
    pts$.tdev <- pts$.time - pts$.nominal
    pts$.ttol <- pmax(
      thresholds$time_abs_minutes / minutes_per_unit,
      thresholds$time_rel * abs(pts$.tad)
    )
  }
  pts$.tflag <- abs(pts$.tdev) > pts$.ttol + 1e-8

  list(
    res = res,
    intervals = as.data.frame(res$data$intervals),
    options = res$data$options,
    groups = groups,
    subject = cols$subject,
    analyte = analyte,
    cols = cols,
    conc = conc,
    pts = pts,
    pts_by_key = split(pts, pts$.key),
    dose_groups = dose_groups,
    dose_by_key = dose_by_key,
    result = result,
    wide = wide,
    profiles = profiles,
    nominal_time = nominal_time
  )
}

#' Data for a single profile (group and interval)
#' @noRd
nca_profile_data <- function(ctx, p) {
  group <- ctx$pts_by_key[[nca_key(p, ctx$groups)]]
  if(is.null(group)) group <- ctx$pts[0, , drop = FALSE]
  group <- group[order(group$.time), , drop = FALSE]
  in_interval <- !is.na(group$.time) & group$.time >= p$start & group$.time <= p$end
  doses <- ctx$dose_by_key[[nca_key(p, ctx$dose_groups)]]
  w <- ctx$wide[
    ctx$wide$.key == nca_key(p, ctx$groups) & ctx$wide$start == p$start & ctx$wide$end == p$end,
    ,
    drop = FALSE
  ]
  list(
    group = group,
    ## points used for the NCA of this interval
    points = group[in_interval & !group$.excluded, , drop = FALSE],
    doses = doses,
    w = if(nrow(w) > 0) as.list(w[1, , drop = FALSE]) else list()
  )
}

#' Row number of the interval specification that was used for a profile
#' (`NA` if it cannot be found)
#' @noRd
nca_interval_row <- function(ctx, p) {
  intervals <- ctx$intervals
  if(!all(c("start", "end") %in% names(intervals))) return(NA_integer_)
  match_interval <- intervals$start == p$start & intervals$end == p$end
  interval_groups <- intersect(ctx$groups, names(intervals))
  if(length(interval_groups) > 0) {
    match_interval <- match_interval &
      nca_key(intervals, interval_groups) == nca_key(p, interval_groups)
  }
  which(match_interval %in% TRUE)[1]
}

#' PKNCA options for a profile: options of the analysis, with any overrides
#' specified as columns in the interval specification
#' @noRd
nca_profile_options <- function(ctx, p) {
  options <- ctx$options
  row <- nca_interval_row(ctx, p)
  if(is.na(row)) return(options)
  for(name in c("min.hl.points", "allow.tmax.in.half.life", "first.tmax")) {
    value <- ctx$intervals[[name]][row]
    if(length(value) == 1 && !is.na(value)) options[[name]] <- value
  }
  options
}

#' Value of a parameter in the NCA results of a profile
#' @noRd
nca_w <- function(w, name) {
  value <- w[[name]]
  if(is.null(value) || length(value) != 1) NA_real_ else as.numeric(value)
}

#' Observed Tmax, relative to the start of the interval, using PKNCA's rule
#' for ties (`first.tmax` option)
#' @noRd
nca_observed_tmax <- function(points, start, options = list()) {
  points <- points[!is.na(points$.conc) & !is.na(points$.time), , drop = FALSE]
  if(nrow(points) == 0) return(NA_real_)
  points <- points[order(points$.time), , drop = FALSE]
  if(is.null(options)) options <- list()
  tmax <- tryCatch(
    suppressWarnings(PKNCA::pk.calc.tmax(
      conc = points$.conc,
      time = points$.time,
      options = options,
      check = FALSE
    )),
    error = function(e) NA_real_
  )
  as.numeric(tmax) - start
}

## Check: lambda-z ambiguity ---------------------------------------------------

#' @noRd
nca_check_lambda_z_ambiguity <- function(p, prof, ctx, thr) {
  w <- prof$w
  d <- prof$points
  options <- nca_profile_options(ctx, p)
  selected <- list(
    lambda_z = nca_w(w, "lambda.z"),
    adj_r_squared = nca_w(w, "adj.r.squared"),
    half_life = nca_w(w, "half.life"),
    n_points = nca_w(w, "lambda.z.n.points")
  )
  if(is.na(selected$lambda_z) || is.na(selected$adj_r_squared) || nrow(d) == 0) {
    return(list(flag = NA, details = NULL))
  }
  if(is.na(selected$half_life)) selected$half_life <- log(2) / selected$lambda_z

  ## Remove the points excluded from lambda-z, then apply the BLQ and missing
  ## value rules of the analysis (as PKNCA does), since these can replace BLQ
  ## or missing concentrations with a positive value
  d <- d[!d$.excl_hl, , drop = FALSE]
  cleaned <- tryCatch(
    suppressWarnings(PKNCA::clean.conc.blq(
      conc = d$.conc,
      time = d$.time,
      options = options
    )),
    error = function(e) NULL
  )
  if(!is.null(cleaned)) {
    d <- data.frame(.time = cleaned$time, .conc = cleaned$conc)
  }
  if(nrow(d) == 0) {
    return(list(flag = NA, details = NULL))
  }

  ## Candidate points, selected the same way as PKNCA::pk.calc.half.life()
  time_rel <- d$.time - p$start
  positive <- !is.na(d$.conc) & d$.conc > 0
  tmax <- nca_w(w, "tmax")
  if(is.na(tmax)) tmax <- nca_observed_tmax(d, p$start, options)
  tlast <- nca_w(w, "tlast")
  if(is.na(tlast)) tlast <- max(time_rel[positive])
  allow_tmax <- isTRUE(PKNCA::PKNCA.choose.option("allow.tmax.in.half.life", options = options))
  min_points <- PKNCA::PKNCA.choose.option("min.hl.points", options = options)
  keep <- positive & if(allow_tmax) time_rel >= tmax else time_rel > tmax
  if(!is.null(prof$doses)) {
    in_interval <- prof$doses$.time >= p$start & prof$doses$.time < p$end
    if(any(in_interval)) {
      end_dose <- max(prof$doses$.time[in_interval] + prof$doses$.duration[in_interval])
      keep <- keep & d$.time > end_dose
    }
  }
  cand_conc <- d$.conc[keep]
  cand_time <- time_rel[keep]
  n <- length(cand_conc)
  if(n < min_points) {
    return(list(flag = FALSE, details = NULL))
  }

  ## Fit all tail windows, using PKNCA's own fit
  fits <- lapply(min_points:n, function(i) {
    idx <- (n - i + 1):n
    fit <- tryCatch(
      suppressWarnings(
        PKNCA::pk.calc.half.life(
          conc = cand_conc[idx],
          time = cand_time[idx],
          tmax = tmax,
          tlast = tlast,
          manually.selected.points = TRUE,
          options = options,
          check = FALSE
        )
      ),
      error = function(e) NULL
    )
    if(is.null(fit)) return(NULL)
    data.frame(
      n_points = i,
      time_first = p$start + cand_time[idx[1]],
      lambda_z = as.numeric(fit$lambda.z),
      half_life = as.numeric(fit$half.life),
      adj_r_squared = as.numeric(fit$adj.r.squared)
    )
  })
  fits <- dplyr::bind_rows(fits)
  if(nrow(fits) == 0) {
    return(list(flag = FALSE, details = NULL))
  }
  fits$selected <- !is.na(fits$lambda_z) & fits$n_points %in% selected$n_points &
    abs(fits$lambda_z - selected$lambda_z) <= 1e-6 * abs(selected$lambda_z)
  fits$adj_r_squared_diff <- fits$adj_r_squared - selected$adj_r_squared
  fits$half_life_diff <- fits$half_life / selected$half_life - 1
  fits$flag <- !fits$selected &
    fits$lambda_z > 0 &
    fits$adj_r_squared_diff >= -thr$lambda_z_adj_r_squared &
    abs(fits$half_life_diff) > thr$lambda_z_half_life
  fits$flag[is.na(fits$flag)] <- FALSE
  list(flag = any(fits$flag), details = fits)
}

## Check: Tmax in lambda-z -----------------------------------------------------

#' @noRd
nca_check_tmax_in_lambda_z <- function(p, prof, ctx, thr) {
  d <- prof$points
  tmax <- nca_w(prof$w, "tmax")
  time_first <- nca_w(prof$w, "lambda.z.time.first")
  if(is.na(tmax) && !is.na(time_first)) tmax <- nca_observed_tmax(d, p$start, ctx$options)
  if(is.na(tmax) || is.na(time_first)) {
    return(list(flag = NA, details = NULL))
  }
  ## Points used in the fit: the manually selected points if there are any,
  ## otherwise all eligible points from the first point of the fit
  time_rel <- d$.time - p$start
  eligible <- if(any(d$.incl_hl)) d$.incl_hl else !d$.excl_hl
  used <- eligible & !is.na(d$.conc) & d$.conc > 0 & time_rel >= time_first - 1e-8
  at_tmax <- abs(time_rel - tmax) < 1e-8
  flag <- if(any(at_tmax)) {
    any(used & at_tmax)
  } else {
    ## Tmax is not an observed sample but an imputed concentration (e.g. at
    ## the start of the interval): part of the fit if within the fitted range
    time_first <= tmax + 1e-8
  }
  list(
    flag = flag,
    details = data.frame(
      tmax = p$start + tmax,
      lambda_z_time_first = p$start + time_first,
      flag = flag
    )
  )
}

## Check: secondary peaks ------------------------------------------------------

#' Find a secondary peak in a series of concentrations
#'
#' After the first decline, each concentration is compared to the troughs
#' before it. A trough is a concentration that is the lowest up to the peak.
#' Both the trough and the peak need to be quantifiable, so a rise from a
#' trough below the LLOQ is not flagged, but a later rebound from a
#' quantifiable trough is.
#' @noRd
nca_find_secondary_peak <- function(conc, time, cmax, thr, quant = rep(TRUE, length(conc))) {
  n <- length(conc)
  if(n < 3) return(NULL)
  first_decline <- which(diff(conc) < 0)[1] + 1
  if(is.na(first_decline) || first_decline >= n) return(NULL)
  best <- NULL
  for(j in (first_decline + 1):n) {
    if(!quant[j] || conc[j] <= thr$peak_cmax_fraction * cmax) next
    ## lowest concentration from each candidate trough up to the peak
    lowest <- rev(cummin(rev(conc[first_decline:(j - 1)])))
    for(i in first_decline:(j - 1)) {
      trough <- conc[i]
      if(!quant[i] || trough <= 0 || trough > lowest[i - first_decline + 1]) next
      rise <- conc[j] / trough - 1
      if(rise > thr$peak_rise && (is.null(best) || rise > best$rise)) {
        best <- data.frame(
          trough_time = time[i],
          trough_conc = trough,
          peak_time = time[j],
          peak_conc = conc[j],
          rise = rise,
          fraction_of_cmax = conc[j] / cmax
        )
      }
    }
  }
  best
}

#' @noRd
nca_check_secondary_peak <- function(p, prof, ctx, thr) {
  d <- prof$points[!is.na(prof$points$.conc), , drop = FALSE]
  if(!any(d$.quant)) {
    return(list(flag = NA, details = NULL))
  }
  cmax <- nca_w(prof$w, "cmax")
  if(is.na(cmax)) cmax <- max(d$.conc[d$.quant])
  ## Evaluate each dosing interval separately
  segment <- rep(0, nrow(d))
  if(!is.null(prof$doses)) {
    breaks <- sort(unique(prof$doses$.time[prof$doses$.time > p$start & prof$doses$.time < p$end]))
    if(length(breaks) > 0) segment <- findInterval(d$.time, breaks)
  }
  multiple_segments <- length(unique(segment)) > 1
  peaks <- lapply(split(d, segment), function(x) {
    ## with several doses in the interval, compare to the Cmax after each dose
    if(multiple_segments) {
      if(!any(x$.quant)) return(NULL)
      cmax <- max(x$.conc[x$.quant])
    }
    ## only evaluate the profile from Tmax onwards
    if(!any(x$.quant)) return(NULL)
    x <- x[which.max(ifelse(x$.quant, x$.conc, -Inf)):nrow(x), , drop = FALSE]
    nca_find_secondary_peak(x$.conc, x$.time, cmax, thr, quant = x$.quant)
  })
  peaks <- dplyr::bind_rows(peaks)
  if(nrow(peaks) == 0) {
    return(list(flag = FALSE, details = NULL))
  }
  peaks$flag <- TRUE
  list(flag = TRUE, details = peaks)
}

## Check: actual vs nominal time -----------------------------------------------

#' @noRd
nca_check_time_deviation <- function(p, prof, ctx, thr) {
  if(is.null(ctx$nominal_time)) {
    return(list(flag = NA, details = NULL))
  }
  ## samples taken or scheduled in the interval
  g <- prof$group[!prof$group$.excluded, , drop = FALSE]
  in_interval <- function(x) !is.na(x) & x >= p$start & x <= p$end
  flag <- g$.tflag[in_interval(g$.time) | in_interval(g$.nominal)]
  if(length(flag) == 0 || all(is.na(flag))) {
    return(list(flag = NA, details = NULL))
  }
  list(flag = any(flag, na.rm = TRUE), details = NULL)
}

#' Deviation from nominal time for all samples
#' @noRd
nca_time_deviation_details <- function(ctx) {
  if(is.null(ctx$nominal_time)) return(NULL)
  pts <- ctx$pts[!ctx$pts$.excluded, , drop = FALSE]
  out <- pts[, ctx$groups, drop = FALSE]
  out$time <- pts$.time
  out$nominal_time <- pts$.nominal
  out$nominal_time_after_dose <- pts$.tad
  out$deviation <- pts$.tdev
  out$tolerance <- pts$.ttol
  out$flag <- pts$.tflag
  rownames(out) <- NULL
  out
}

## Check: partial AUC ----------------------------------------------------------

#' @noRd
nca_check_partial_auc <- function(ctx, partial_auc, thr) {
  groups <- ctx$groups
  id_cols <- c(groups, "start", "end")
  if(is.null(partial_auc)) {
    profiles <- ctx$profiles[is.finite(ctx$profiles$end), id_cols, drop = FALSE]
  } else {
    group_values <- unique(ctx$pts[, groups, drop = FALSE])
    profiles <- merge(
      group_values,
      unique(as.data.frame(partial_auc)[, c("start", "end"), drop = FALSE]),
      by = NULL
    )
  }
  if(nrow(profiles) == 0) {
    return(list(flags = cbind(profiles, flag = logical(0)), details = NULL))
  }
  if(is.null(ctx$nominal_time)) {
    return(list(flags = cbind(profiles, flag = NA), details = NULL))
  }

  ## Expected schedule: nominal times of all subjects with the same grouping
  schedule_groups <- setdiff(groups, ctx$subject)
  schedule_key <- nca_key(ctx$pts, schedule_groups)
  schedules <- lapply(split(ctx$pts$.nominal, schedule_key), function(x) sort(unique(x[!is.na(x)])))

  details <- lapply(seq_len(nrow(profiles)), function(i) {
    p <- profiles[i, , drop = FALSE]
    group <- ctx$pts_by_key[[nca_key(p, groups)]]
    if(is.null(group) || all(is.na(group$.nominal))) {
      ## no nominal times for this profile: not evaluated
      return(cbind(p, flag = NA, row.names = NULL))
    }
    ## Bounds on the nominal time scale: when the interval starts at a dose
    ## that was not given at its nominal time, shift the interval accordingly
    bounds <- c(p$start, p$end)
    doses <- ctx$dose_by_key[[nca_key(p, ctx$dose_groups)]]
    if(!is.null(doses)) {
      at_start <- which(abs(doses$.time - p$start) < 1e-8)
      if(length(at_start) > 0) bounds <- bounds + (doses$.nominal[at_start[1]] - p$start)
    }
    schedule <- schedules[[nca_key(p, schedule_groups)]]
    schedule <- schedule[schedule >= bounds[1] - 1e-8 & schedule <= bounds[2] + 1e-8]
    sampled <- group[!group$.excluded & !is.na(group$.conc) & !is.na(group$.nominal), , drop = FALSE]
    missing <- !nca_time_in(schedule, sampled$.nominal)

    ## samples at the start and end of the interval
    boundary_missing <- FALSE
    boundary_off_window <- FALSE
    for(boundary in bounds) {
      at_boundary <- abs(sampled$.nominal - boundary) < 1e-8
      if(!any(at_boundary)) {
        boundary_missing <- TRUE
      } else if(any(sampled$.tflag[at_boundary] %in% TRUE)) {
        boundary_off_window <- TRUE
      }
    }

    ## scheduled samples next to Tmax
    tmax_adjacent_missing <- FALSE
    in_interval <- sampled[sampled$.time >= p$start & sampled$.time <= p$end, , drop = FALSE]
    if(nrow(in_interval) > 0 && length(schedule) > 0) {
      ## Tmax of the analysis if available, otherwise the observed Tmax
      tmax <- nca_w(nca_profile_data(ctx, p)$w, "tmax")
      if(is.na(tmax)) tmax <- nca_observed_tmax(in_interval, p$start, ctx$options)
      tmax_nominal <- in_interval$.nominal[abs(in_interval$.time - (p$start + tmax)) < 1e-8]
      pos <- which(abs(schedule - tmax_nominal[1]) < 1e-8)
      if(length(tmax_nominal) > 0 && length(pos) == 1) {
        adjacent <- intersect(c(pos - 1, pos + 1), seq_along(schedule))
        tmax_adjacent_missing <- any(missing[adjacent])
      }
    }

    ## consecutive missing samples
    runs <- rle(missing)
    consecutive_missing <- any(runs$values & runs$lengths >= thr$consecutive_missing)

    cbind(
      p,
      data.frame(
        n_scheduled = length(schedule),
        n_missing = sum(missing),
        missing_times = paste(schedule[missing], collapse = ", "),
        boundary_missing = boundary_missing,
        boundary_off_window = boundary_off_window,
        tmax_adjacent_missing = tmax_adjacent_missing,
        consecutive_missing = consecutive_missing,
        flag = boundary_missing | boundary_off_window | tmax_adjacent_missing | consecutive_missing
      ),
      row.names = NULL
    )
  })
  details <- dplyr::bind_rows(details)
  list(
    flags = details[, c(id_cols, "flag"), drop = FALSE],
    details = details
  )
}

## Check: leave-one-out --------------------------------------------------------

#' Leave-one-out check, using a single additional PKNCA run
#'
#' For each eligible profile, the data for the group is replicated once for
#' each quantifiable point in the interval (with that point removed), plus
#' once without removing a point as the reference. All replicates are
#' analyzed in one PKNCA run, using an additional grouping column.
#' @noRd
nca_check_leave_one_out <- function(ctx, thr, verbose = FALSE) {
  groups <- ctx$groups
  id_cols <- c(groups, "start", "end")
  params <- c("cmax", "auclast", "half.life", "aucinf.obs", "aucinf.pred")
  thr_params <- c(
    cmax = thr$loo_cmax,
    auclast = thr$loo_auclast,
    half.life = thr$loo_half_life,
    aucinf.obs = thr$loo_aucinf,
    aucinf.pred = thr$loo_aucinf
  )
  profiles <- ctx$profiles
  flags <- cbind(profiles[, id_cols, drop = FALSE], flag = NA)
  rownames(flags) <- NULL

  ## Parameters that were part of the original NCA, per profile
  computed <- ctx$result[ctx$result$PPTESTCD %in% params, , drop = FALSE]
  computed_key <- paste(nca_key(computed, groups), computed$start, computed$end, computed$PPTESTCD)
  orig_intervals <- ctx$intervals
  ## Imputation is either a method for all intervals, or the name of a column
  ## in the intervals with the method for each interval
  impute <- ctx$res$data$impute
  if(length(impute) != 1 || is.na(impute)) impute <- NULL
  ## (PKNCA uses the column `impute` when no imputation is specified)
  if(is.null(impute) && "impute" %in% names(orig_intervals)) impute <- "impute"
  has_impute_col <- !is.null(impute) && impute %in% names(orig_intervals)

  ## Replicates
  reps <- list()
  intervals <- list()
  rows <- list()
  loo_id <- 0
  for(i in seq_len(nrow(profiles))) {
    p <- profiles[i, , drop = FALSE]
    prof <- nca_profile_data(ctx, p)
    requested <- params[paste(p$.key, p$start, p$end, params) %in% computed_key]
    drop_rows <- prof$points$.row[prof$points$.quant]
    if(length(requested) == 0 || length(drop_rows) < thr$loo_min_points) next
    interval <- p[, id_cols, drop = FALSE]
    interval[, params] <- as.list(params %in% requested)
    interval_row <- nca_interval_row(ctx, p)
    if(has_impute_col) {
      interval$impute <- as.character(orig_intervals[[impute]])[interval_row]
    }
    ## The first and last quantifiable point are not dropped: this shortens
    ## the profile, which changes the results by construction
    drop_rows <- drop_rows[-c(1, length(drop_rows))]
    ## Points that are part of the lambda-z fit
    time_first <- p$start + nca_w(prof$w, "lambda.z.time.first")
    fit_rows <- if(any(prof$points$.incl_hl)) {
      prof$points$.row[prof$points$.incl_hl]
    } else {
      prof$points$.row[prof$points$.time >= time_first - 1e-8 & !is.na(time_first)]
    }
    for(drop_row in c(NA, drop_rows)) {
      loo_id <- loo_id + 1
      reps[[loo_id]] <- data.frame(
        .loo_id = loo_id, .profile = i, .row = drop_row, .interval_row = interval_row,
        .in_fit = drop_row %in% fit_rows
      )
      intervals[[loo_id]] <- cbind(interval, .loo_id = loo_id, row.names = NULL)
      rows[[loo_id]] <- prof$group$.row[!prof$group$.row %in% drop_row]
    }
  }
  if(loo_id == 0) {
    return(list(flags = flags, details = NULL))
  }
  reps <- dplyr::bind_rows(reps)
  intervals <- dplyr::bind_rows(intervals)
  if(verbose) {
    cli::cli_alert_info("Leave-one-out: re-running NCA for {nrow(reps)} profiles")
  }

  ## Concentration data
  bt <- function(x) paste0("`", x, "`")
  cols <- ctx$cols
  conc <- ctx$conc[unlist(rows), , drop = FALSE]
  conc$.loo_id <- rep(seq_along(rows), lengths(rows))
  conc_args <- list(
    data = conc,
    formula = stats::as.formula(paste(
      bt(cols$concentration), "~", bt(cols$time), "|",
      paste(
        bt(c(".loo_id", setdiff(groups, c(cols$subject, ctx$analyte)), cols$subject)),
        collapse = "+"
      ),
      if(length(ctx$analyte) > 0) paste("/", paste(bt(ctx$analyte), collapse = "+"))
    ))
  )
  for(arg in c("exclude", "exclude_half.life", "include_half.life", "duration", "volume", "time.nominal")) {
    col <- cols[[arg]]
    if(length(col) == 1 && col %in% names(conc)) conc_args[[arg]] <- col
  }

  ## Dose data
  dose_args <- NULL
  if(inherits(ctx$res$data$dose, "PKNCAdose")) {
    dose_cols <- ctx$res$data$dose$columns
    dose_df <- as.data.frame(ctx$res$data$dose$data)
    dose_groups <- dose_cols$groups$group_vars
    rep_groups <- unique(conc[, c(".loo_id", intersect(dose_groups, groups)), drop = FALSE])
    by <- intersect(dose_groups, groups)
    dose_df <- merge(dose_df, rep_groups, by = if(length(by) > 0) by else NULL)
    dose_args <- list(
      data = dose_df,
      formula = stats::as.formula(paste(
        if(length(dose_cols$dose) == 1) bt(dose_cols$dose) else "",
        "~",
        if(length(dose_cols$time) == 1) bt(dose_cols$time) else ".",
        "|",
        paste(bt(c(".loo_id", dose_groups)), collapse = "+")
      ))
    )
    for(arg in c("exclude", "route", "duration", "time.nominal")) {
      col <- dose_cols[[arg]]
      if(length(col) == 1 && col %in% names(dose_df)) dose_args[[arg]] <- col
    }
  }

  ## Run the NCA with the options of the original run
  options <- ctx$options
  options <- options[!vapply(options, is.null, logical(1))]
  options$progress <- FALSE
  ## interval columns that PKNCA is asked to keep in the results (stored or
  ## global option) need to exist, and can only be added to the PKNCAdata
  ## object. These can hold interval-specific arguments for the calculations.
  keep_cols <- tryCatch(
    PKNCA::PKNCA.choose.option("keep_interval_cols", options = options),
    error = function(e) NULL
  )
  undo_expose <- expose_nca_impute_methods()
  on.exit(undo_expose(), add = TRUE)
  run_batch <- function(ids) {
    batch_conc <- conc_args
    batch_conc$data <- conc[conc$.loo_id %in% ids, , drop = FALSE]
    data_args <- list(
      data.conc = do.call(PKNCA::PKNCAconc, batch_conc),
      intervals = intervals[intervals$.loo_id %in% ids, , drop = FALSE],
      options = options
    )
    if(!is.null(dose_args)) {
      batch_dose <- dose_args
      batch_dose$data <- dose_args$data[dose_args$data$.loo_id %in% ids, , drop = FALSE]
      if(nrow(batch_dose$data) > 0) {
        data_args$data.dose <- do.call(PKNCA::PKNCAdose, batch_dose)
      }
    }
    if(has_impute_col) {
      data_args$impute <- "impute"
    } else if(!is.null(impute)) {
      data_args$impute <- impute
    }
    loo_data <- do.call(PKNCA::PKNCAdata, data_args)
    for(col in setdiff(keep_cols, names(loo_data$intervals))) {
      loo_data$intervals[[col]] <- if(col %in% names(orig_intervals)) {
        interval_row <- reps$.interval_row[match(loo_data$intervals$.loo_id, reps$.loo_id)]
        orig_intervals[[col]][interval_row]
      } else {
        NA
      }
    }
    result <- as.data.frame(PKNCA::pk.nca(loo_data, verbose = FALSE)$result)
    result[result$PPTESTCD %in% params, c(".loo_id", "PPTESTCD", "PPORRES"), drop = FALSE]
  }
  ## All replicates are analyzed in one run. If PKNCA fails (e.g. when the
  ## NCA cannot be done after removing a point), the run is repeated for each
  ## profile, and if needed each replicate, so that only the replicates that
  ## fail are reported as not available.
  run_safely <- function(ids, level = "all") {
    out <- tryCatch(
      suppressMessages(suppressWarnings(run_batch(ids))),
      error = function(e) NULL
    )
    if(!is.null(out) || length(ids) <= 1) return(out)
    if(level == "all") {
      by_profile <- split(ids, reps$.profile[match(ids, reps$.loo_id)])
      dplyr::bind_rows(lapply(by_profile, run_safely, level = "profile"))
    } else {
      dplyr::bind_rows(lapply(ids, run_safely, level = "replicate"))
    }
  }
  loo <- as.data.frame(run_safely(reps$.loo_id))
  if(nrow(loo) == 0) {
    loo <- data.frame(.loo_id = integer(0))
  } else {
    loo <- loo %>%
      tidyr::pivot_wider(names_from = "PPTESTCD", values_from = "PPORRES") %>%
      as.data.frame()
  }
  loo <- merge(reps, loo, by = ".loo_id", all.x = TRUE)
  for(param in setdiff(params, names(loo))) loo[[param]] <- NA_real_

  ## Change relative to the reference (no point removed)
  reference <- loo[is.na(loo$.row), c(".profile", params), drop = FALSE]
  names(reference)[-1] <- paste0(params, ".ref")
  loo <- merge(loo[!is.na(loo$.row), , drop = FALSE], reference, by = ".profile")
  loo <- loo[order(loo$.loo_id), , drop = FALSE]
  details <- cbind(
    profiles[loo$.profile, id_cols, drop = FALSE],
    time = ctx$pts$.time[loo$.row],
    conc = ctx$pts$.conc[loo$.row],
    row.names = NULL
  )
  flag <- rep(FALSE, nrow(loo))
  evaluated <- rep(FALSE, nrow(loo))
  for(param in params) {
    ref <- loo[[paste0(param, ".ref")]]
    change <- ifelse(!is.na(ref) & ref != 0, loo[[param]] / ref - 1, NA_real_)
    details[[paste0(gsub(".", "_", param, fixed = TRUE), "_change")]] <- change
    ## the change in half-life is only used for points outside the lambda-z fit
    use <- if(param == "half.life") !loo$.in_fit else TRUE
    flag <- flag | (use & abs(change) > thr_params[[param]]) %in% TRUE
    evaluated <- evaluated | !is.na(change)
  }
  details$in_lambda_z_fit <- loo$.in_fit
  details$flag <- flag
  ## profiles without any valid comparison stay `NA` (not evaluated)
  flagged <- tapply(flag, loo$.profile, any)
  flagged[!tapply(evaluated, loo$.profile, any)] <- NA
  flags$flag[as.integer(names(flagged))] <- as.logical(flagged)
  list(flags = flags, details = details)
}
