# Analysis 4: Bayes Factor Sequential Design (`BayesFactorSequentialDesign`)
# powered by `bfpwr (>= 0.3)` (`pbf01seq`, `nbf01seq`, `ptbf01seq`, `ntbf01seq`).
# Hybrid `input_mode = "multi"`: runs with 0 datasets AND open D11 `_end` dataset!
# NEVER calls `plot.bfseqdesign()`.

# ── Schedule Parsing & bfpwr Sequential Helpers ───────────────────────────────

.bfsd_parse_schedule <- function(text, label, integer = FALSE) {
  vals <- unlist(strsplit(as.character(text), "[,;[:space:]]+"))
  vals <- vals[nzchar(vals)]
  parsed <- suppressWarnings(as.numeric(vals))
  if (length(parsed) == 0L || any(!is.finite(parsed))) {
    stop(sprintf("The %s must contain only finite numeric values.", label))
  }
  if (any(parsed <= 0)) stop(sprintf("The %s must contain only positive values.", label))
  if (isTRUE(integer)) parsed <- as.integer(ceiling(parsed))
  parsed
}

.bfsd_info_fractions <- function(s) {
  if (s$lookScheduleType != "custom") {
    if (s$numberOfLooks <= 1L) return(1.0)
    return(seq(s$firstInformationFraction, 1.0, length.out = as.integer(s$numberOfLooks)))
  }
  fr <- .bfsd_parse_schedule(s$informationFractionSchedule, "information fraction schedule", integer = FALSE)
  if (any(fr > 1)) stop("Information fractions must be less than or equal to 1.")
  if (any(diff(fr) <= 0)) stop("The information fraction schedule must be strictly increasing.")
  if (!isTRUE(all.equal(utils::tail(fr, 1L), 1, tolerance = sqrt(.Machine$double.eps)))) {
    stop("The information fraction schedule must end at 1.")
  }
  fr
}

.bfsd_increase_schedule <- function(s, max_n = s$maximumSampleSize) {
  first_n <- as.integer(ceiling(s$initialSampleSize))
  last_n <- as.integer(ceiling(max_n))
  step_n <- as.integer(ceiling(s$sampleSizeIncreasePerLook))
  if (first_n > last_n) stop("The sample size at the first look must be <= maximum sample size.")
  if (step_n < 1L) stop("The sample size increase must be at least 1.")
  n <- seq.int(first_n, last_n, by = step_n)
  n <- unique(as.integer(c(n[n < last_n], last_n)))
  if (any(n < 2L)) stop("Generated sample-size schedule contains values smaller than 2.")
  n
}

.bfsd_fixed_n1_schedule <- function(s) {
  if (s$lookScheduleType == "custom") {
    n <- .bfsd_parse_schedule(s$sampleSizeSchedule, "sample size schedule", integer = TRUE)
    if (any(n < 2L)) stop("All sample sizes in the custom schedule must be at least 2.")
    if (any(diff(n) <= 0)) stop("The custom sample size schedule must be strictly increasing.")
    return(n)
  }
  if (s$lookScheduleType == "increase") return(.bfsd_increase_schedule(s))
  first_n <- as.integer(ceiling(s$initialSampleSize))
  last_n <- as.integer(ceiling(s$maximumSampleSize))
  looks <- as.integer(s$numberOfLooks)
  if (first_n > last_n) stop("The initial sample size must be <= maximum sample size.")
  if (looks <= 1L) return(last_n)
  if (first_n == last_n) stop("More than one look requires maximum sample size > initial sample size.")
  n <- unique(as.integer(round(seq(first_n, last_n, length.out = looks))))
  if (length(n) != looks) stop("The number of looks is too large for the selected initial and maximum sample sizes.")
  n
}

.bfsd_n2_schedule <- function(s, n1_seq) {
  if (!s$isIndependentSamples) return(as.integer(n1_seq))
  if (s$lookScheduleType == "custom" && !identical(s$calculationTarget, "sampleSize")) {
    n2 <- .bfsd_parse_schedule(s$sampleSizeScheduleGroup2, "group 2 sample size schedule", integer = TRUE)
    if (length(n2) != length(n1_seq)) stop("Group 1 and group 2 custom sample size schedules must have the same number of looks.")
    if (any(n2 < 2L)) stop("All group 2 sample sizes must be at least 2.")
    if (any(diff(n2) <= 0)) stop("Custom group 2 sample size schedule must be strictly increasing.")
    return(n2)
  }
  n2 <- as.integer(ceiling(n1_seq * s$sampleSizeAllocationRatio))
  if (s$isTTest && any(n2 < 2L)) stop("The sample-size ratio leads to a second-group sample size smaller than 2.")
  n2
}

.bfsd_search_lower <- function(s) {
  lo <- as.integer(ceiling(s$lowerSearchBoundForMaximumSampleSize))
  if (identical(s$lookScheduleType, "increase")) lo <- max(lo, as.integer(ceiling(s$initialSampleSize)))
  lo
}

.bfsd_dir_mean <- function(s, m) {
  if (!isTRUE(s$isDirectionalZTest) || !identical(s$alternative, "less")) return(m)
  2 * s$nullValue - m
}

.bfsd_z_prior_args <- function(s, under) {
  dp <- .bf_cont_design_prior(s, under)
  if (isTRUE(s$isDirectionalZTest)) {
    p_type <- "directional"; pm <- .bfsd_dir_mean(s, .bf_z_pm(s)); psd <- .bf_z_psd(s)
  } else if (s$analysisPriorDistribution %in% c("point", "normal")) {
    p_type <- "normal"; pm <- .bf_z_pm(s); psd <- .bf_z_psd(s)
  } else {
    p_type <- "moment"; pm <- NULL; psd <- .bf_moment_spread(s)
  }
  args <- list(
    null = s$nullValue, pm = pm, psd = psd,
    dpm = .bfsd_dir_mean(s, dp$mean), dpsd = dp$sd,
    type = p_type, alternative = .bf_z_alt(s)
  )
  if (is.null(args$pm)) args$pm <- NULL
  args
}

.bfsd_t_prior_args <- function(s, under) {
  dp <- .bf_cont_design_prior(s, under)
  list(
    plocation = .bf_t_loc_rel(s), pscale = s$tPriorScale, pdf = .bf_t_df(s),
    dpm = dp$mean - s$nullValue, dpsd = dp$sd,
    type = s$testType, alternative = s$alternative
  )
}

.bfsd_int_args <- function(s) {
  args <- list(method = s$integrationMethod)
  if (s$integrationMethod == "lpmvnorm") {
    args$ngrid <- as.integer(s$integrationGridPoints)
  } else {
    args$abseps <- s$integrationAbsoluteTolerance
    args$releps <- s$integrationRelativeTolerance
    args$maxpts <- as.integer(s$integrationMaximumPoints)
  }
  args
}

.bfsd_std_errors <- function(s, n1_seq, n2_seq) {
  if (s$isIndependentSamples && identical(s$lookScheduleType, "custom") && !identical(s$calculationTarget, "sampleSize")) {
    return(s$knownStandardDeviation * sqrt(1 / n1_seq + 1 / n2_seq))
  }
  .bf_z_usd(s) / sqrt(n1_seq)
}

.bfsd_run_design <- function(s, n1_seq, n2_seq, under) {
  if (s$isZTest) {
    args <- c(
      list(k1 = 1 / s$conclusiveEvidenceThresholdH1, k0 = s$conclusiveEvidenceThresholdH0,
           se = .bfsd_std_errors(s, n1_seq, n2_seq), n = n1_seq),
      .bfsd_z_prior_args(s, under),
      list(strict = isTRUE(s$exactIntegrationOverAllRegions)),
      .bfsd_int_args(s)
    )
    return(do.call(bfpwr::pbf01seq, args))
  }
  n_args <- if (s$isIndependentSamples) list(n1 = n1_seq, n2 = n2_seq) else list(n = n1_seq)
  args <- c(
    list(k1 = 1 / s$conclusiveEvidenceThresholdH1, k0 = s$conclusiveEvidenceThresholdH0),
    n_args,
    .bfsd_t_prior_args(s, under),
    list(strict = isTRUE(s$exactIntegrationOverAllRegions), trange = .bf_t_search_range(s)),
    .bfsd_int_args(s)
  )
  suppressWarnings(do.call(bfpwr::ptbf01seq, args))
}

.bfsd_extract_design <- function(des) {
  list(
    cumpH1  = as.numeric(des$cumpH1),
    cumpH0  = as.numeric(des$cumpH0),
    cumpInc = as.numeric(des$cumpInc),
    zk1     = des$zk1,
    zk0     = des$zk0
  )
}

.bfsd_schedule_for_max_n <- function(s, max_n) {
  max_n <- as.integer(ceiling(max_n))
  if (s$lookScheduleType == "increase") {
    n1_seq <- .bfsd_increase_schedule(s, max_n)
  } else {
    fr <- .bfsd_info_fractions(s)
    n1_seq <- as.integer(ceiling(max_n * fr - sqrt(.Machine$double.eps)))
    n1_seq[length(n1_seq)] <- max_n
  }
  if (any(n1_seq < 2L)) stop("Generated sample-size schedule contains values smaller than 2.")
  if (any(diff(n1_seq) <= 0)) stop("Generated sample-size schedule is not strictly increasing.")
  n2_seq <- .bfsd_n2_schedule(s, n1_seq)
  list(n1Seq = n1_seq, n2Seq = n2_seq)
}

.bfsd_expected_n <- function(des, n_seq) {
  stage_stop <- diff(c(0.0, des$cumpH1 + des$cumpH0))
  rem <- max(0.0, 1.0 - sum(stage_stop))
  e1 <- sum(stage_stop * n_seq) + rem * max(n_seq)
  e2 <- sum(stage_stop * n_seq^2) + rem * max(n_seq)^2
  c(mean = e1, sd = sqrt(max(0.0, e2 - e1^2)))
}

.bfsd_h1_direction <- function(s) {
  if (identical(s$alternative, "greater")) return("positive")
  if (identical(s$alternative, "less")) return("negative")
  if (isTRUE(s$isZTest) && identical(s$analysisPriorDistribution, "point")) {
    return(if (s$analysisPriorLocation > s$nullValue) "positive" else "negative")
  }
  NULL
}

.bfsd_boundary_mat <- function(bnd, other_bnd, dir = NULL) {
  bnd <- replace(bnd, !is.finite(bnd), NA_real_)
  if (is.matrix(bnd)) return(bnd)
  if (is.null(dir)) dir <- if (all(bnd >= other_bnd, na.rm = TRUE)) "positive" else "negative"
  out <- matrix(NA_real_, nrow = 2L, ncol = length(bnd))
  if (dir == "positive") out[2L, ] <- bnd else out[1L, ] <- bnd
  out
}

# ── Cached Sequential Compute Step ────────────────────────────────────────────

bfsd_core_step <- jaspNg::jasp_step(cache = "auto") %jasp% function(s) {
  .pwr_with_null_device({
    if (!identical(s$calculationTarget, "sampleSize")) {
      n1_seq <- .bfsd_fixed_n1_schedule(s)
      n2_seq <- .bfsd_n2_schedule(s, n1_seq)
      d_h1 <- .bfsd_extract_design(.bfsd_run_design(s, n1_seq, n2_seq, "h1"))
      d_h0 <- .bfsd_extract_design(.bfsd_run_design(s, n1_seq, n2_seq, "h0"))
      ctx <- list(n1Seq = n1_seq, n2Seq = n2_seq, design = d_h1, null = d_h0)
      return(list(
        is_search = FALSE,
        common    = ctx,
        h1        = ctx,
        h0        = ctx,
        reached   = c(h1 = TRUE, h0 = TRUE)
      ))
    }

    # Maximum sample size search via bfpwr::nbf01seq / bfpwr::ntbf01seq
    nrange <- c(.bfsd_search_lower(s), as.integer(ceiling(s$upperSearchBoundForMaximumSampleSize)))
    sched_args <- if (s$lookScheduleType == "increase") {
      list(minN = as.integer(ceiling(s$initialSampleSize)), by = as.integer(ceiling(s$sampleSizeIncreasePerLook)))
    } else {
      list(timing = .bfsd_info_fractions(s))
    }

    search_one <- function(tgt) {
      jaspNg::jasp_check_cancelled()
      fn <- if (s$isZTest) bfpwr::nbf01seq else bfpwr::ntbf01seq
      base_args <- if (s$isZTest) {
        c(list(k1 = 1 / s$conclusiveEvidenceThresholdH1, k0 = s$conclusiveEvidenceThresholdH0,
               power = .bf_target_power(s, tgt), usd = .bf_z_usd(s)),
          .bfsd_z_prior_args(s, tgt))
      } else {
        c(list(k1 = 1 / s$conclusiveEvidenceThresholdH1, k0 = s$conclusiveEvidenceThresholdH0,
               power = .bf_target_power(s, tgt)),
          .bfsd_t_prior_args(s, tgt),
          list(ratio = if (s$isIndependentSamples) s$sampleSizeAllocationRatio else 1.0,
               trange = .bf_t_search_range(s)))
      }
      s_args <- list(
        target  = if (tgt == "h1") "H1" else "H0",
        nrange  = nrange,
        strict  = isTRUE(s$exactIntegrationOverAllRegions),
        integer = TRUE,
        details = TRUE
      )
      if (!identical(s$lookScheduleType, "increase")) s_args$search <- s$sampleSizeSearchStrategy

      srch <- suppressWarnings(do.call(fn, c(base_args, s_args, sched_args, .bfsd_int_args(s))))
      max_n <- srch$maximumN
      if (length(max_n) != 1L || !is.finite(max_n) || is.null(srch$result)) {
        err_msg <- if (is.character(srch$error) && length(srch$error) > 0L && nzchar(srch$error[1L])) {
          paste("The maximum sample-size search failed:", srch$error[1L])
        } else {
          "The bfpwr sample-size search did not return a sequential design."
        }
        stop(err_msg)
      }

      n1_seq <- as.integer(ceiling(if (!is.null(srch$result$n1)) srch$result$n1 else srch$result$n))
      n2_seq <- if (!is.null(srch$result$n2)) as.integer(ceiling(srch$result$n2)) else .bfsd_n2_schedule(s, n1_seq)

      d_self <- .bfsd_extract_design(srch$result)
      other <- if (tgt == "h1") "h0" else "h1"
      d_other <- .bfsd_extract_design(.bfsd_run_design(s, n1_seq, n2_seq, other))
      d_h1 <- if (tgt == "h1") d_self else d_other
      d_h0 <- if (tgt == "h0") d_self else d_other

      ach <- if (tgt == "h1") utils::tail(d_h1$cumpH1, 1L) else utils::tail(d_h0$cumpH0, 1L)
      reached <- isTRUE(srch$reached) && is.finite(ach) && ach >= .bf_target_power(s, tgt)
      list(
        n1Seq   = n1_seq,
        n2Seq   = n2_seq,
        maxN    = max(n1_seq),
        design  = d_h1,
        null    = d_h0,
        reached = reached
      )
    }

    c_h1 <- search_one("h1")
    c_h0 <- search_one("h0")
    reached_vec <- c(h1 = isTRUE(c_h1$reached), h0 = isTRUE(c_h0$reached))

    reached_maxes <- c(if (c_h1$reached) c_h1$maxN else NA_integer_, if (c_h0$reached) c_h0$maxN else NA_integer_)
    disp_max_n <- if (any(is.finite(reached_maxes))) max(reached_maxes, na.rm = TRUE) else max(c_h1$maxN, c_h0$maxN)

    if (identical(c_h1$maxN, disp_max_n)) {
      common_ctx <- c_h1
    } else if (identical(c_h0$maxN, disp_max_n)) {
      common_ctx <- c_h0
    } else {
      sch <- .bfsd_schedule_for_max_n(s, disp_max_n)
      common_ctx <- list(
        n1Seq  = sch$n1Seq,
        n2Seq  = sch$n2Seq,
        maxN   = max(sch$n1Seq),
        design = .bfsd_extract_design(.bfsd_run_design(s, sch$n1Seq, sch$n2Seq, "h1")),
        null   = .bfsd_extract_design(.bfsd_run_design(s, sch$n1Seq, sch$n2Seq, "h0"))
      )
    }

    list(
      is_search = TRUE,
      common    = common_ctx,
      h1        = c_h1,
      h0        = c_h0,
      reached   = reached_vec
    )
  })
}

# ── Context Selectors & R Code Builder ────────────────────────────────────────

.bfsd_ctx_for <- function(core, basis, under) {
  if (!isTRUE(core$is_search)) return(core$common)
  bt <- .bf_basis_target(basis, under)
  if (is.null(bt)) return(core$common)
  core[[bt]]
}

.bfsd_row_avail <- function(core, basis, under) {
  if (!isTRUE(core$is_search)) return(TRUE)
  if (identical(basis, "bothHypotheses")) return(isTRUE(core$reached[["h1"]]) && isTRUE(core$reached[["h0"]]))
  bt <- .bf_basis_target(basis, under)
  if (is.null(bt)) bt <- under
  isTRUE(core$reached[[bt]])
}

.bfsd_common_ctx <- function(core, basis) {
  if (!isTRUE(core$is_search)) return(core$common)
  if (identical(basis, "alternativeHypothesis")) return(core$h1)
  if (identical(basis, "nullHypothesis")) return(core$h0)
  core$common
}

.bfsd_boundary_rows <- function(s, ctx) {
  des <- ctx$design
  zk1 <- des$zk1
  zk0 <- des$zk0
  if (isTRUE(s$isDirectionalZTest) && identical(s$alternative, "less")) {
    zk1 <- -zk1; zk0 <- -zk0
  }
  h1_dir <- .bfsd_h1_direction(s)
  h0_dir <- if (is.null(h1_dir)) NULL else setdiff(c("positive", "negative"), h1_dir)
  m1 <- .bfsd_boundary_mat(zk1, zk0, h1_dir)
  m0 <- .bfsd_boundary_mat(zk0, zk1, h0_dir)
  df <- data.frame(look = seq_along(ctx$n1Seq), stringsAsFactors = FALSE)
  if (s$isIndependentSamples) {
    df$n1 <- ctx$n1Seq; df$n2 <- ctx$n2Seq
  } else {
    df$n <- ctx$n1Seq
  }
  df$h1Lower <- m1[1L, ]; df$h1Upper <- m1[2L, ]
  df$h0Lower <- m0[1L, ]; df$h0Upper <- m0[2L, ]
  df
}

.bfsd_build_r_code <- function(s, core) {
  calls <- vapply(c("h1", "h0"), function(tgt) {
    pref <- if (tgt == "h1") "# Plan for evidence for H1" else "# Plan for evidence for H0"
    ctx <- core[[tgt]]
    if (isTRUE(core$is_search)) {
      nrange <- c(.bfsd_search_lower(s), as.integer(ceiling(s$upperSearchBoundForMaximumSampleSize)))
      sched_args <- if (s$lookScheduleType == "increase") {
        list(minN = as.integer(ceiling(s$initialSampleSize)), by = as.integer(ceiling(s$sampleSizeIncreasePerLook)))
      } else {
        list(timing = .bfsd_info_fractions(s))
      }
      s_args <- list(target = if (tgt == "h1") "H1" else "H0", nrange = nrange,
                     strict = isTRUE(s$exactIntegrationOverAllRegions), integer = TRUE, details = TRUE)
      if (!identical(s$lookScheduleType, "increase")) s_args$search <- s$sampleSizeSearchStrategy
      call_txt <- if (s$isZTest) {
        .pwr_format_r_call("bfpwr::nbf01seq", c(
          list(k1 = 1 / s$conclusiveEvidenceThresholdH1, k0 = s$conclusiveEvidenceThresholdH0,
               power = .bf_target_power(s, tgt), usd = .bf_z_usd(s)),
          .bfsd_z_prior_args(s, tgt), s_args, sched_args, .bfsd_int_args(s)
        ))
      } else {
        .pwr_format_r_call("bfpwr::ntbf01seq", c(
          list(k1 = 1 / s$conclusiveEvidenceThresholdH1, k0 = s$conclusiveEvidenceThresholdH0,
               power = .bf_target_power(s, tgt)),
          .bfsd_t_prior_args(s, tgt),
          list(ratio = if (s$isIndependentSamples) s$sampleSizeAllocationRatio else 1.0,
               trange = .bf_t_search_range(s)),
          s_args, sched_args, .bfsd_int_args(s)
        ))
      }
    } else if (s$isZTest) {
      call_txt <- .pwr_format_r_call("bfpwr::pbf01seq", c(
        list(k1 = 1 / s$conclusiveEvidenceThresholdH1, k0 = s$conclusiveEvidenceThresholdH0,
             se = .bfsd_std_errors(s, ctx$n1Seq, ctx$n2Seq), n = ctx$n1Seq),
        .bfsd_z_prior_args(s, tgt),
        list(strict = isTRUE(s$exactIntegrationOverAllRegions)),
        .bfsd_int_args(s)
      ))
    } else {
      n_args <- if (s$isIndependentSamples) list(n1 = ctx$n1Seq, n2 = ctx$n2Seq) else list(n = ctx$n1Seq)
      call_txt <- .pwr_format_r_call("bfpwr::ptbf01seq", c(
        list(k1 = 1 / s$conclusiveEvidenceThresholdH1, k0 = s$conclusiveEvidenceThresholdH0),
        n_args, .bfsd_t_prior_args(s, tgt),
        list(strict = isTRUE(s$exactIntegrationOverAllRegions), trange = .bf_t_search_range(s)),
        .bfsd_int_args(s)
      ))
    }
    paste(pref, call_txt, sep = "\n")
  }, character(1L))
  paste(calls, collapse = "\n\n")
}

# ── Exported Analysis: BayesFactorSequentialDesign ────────────────────────────

#' Bayes Factor Sequential Design Analysis (NEO R NG, powered by `bfpwr >= 0.3`).
#' @export
BayesFactorSequentialDesign <- jaspNg::jasp_analysis(
  "BayesFactorSequentialDesign",
  options    = BayesFactorSequentialDesignOptions,
  input_mode = "multi"
) %jasp% function(datasets, opts) {
  report <- jaspNg::jasp_report()
  data <- .pwr_first_dataset(datasets)

  s <- .bf_prepare_base_settings(opts, sequential = TRUE)
  s$lookScheduleType                       <- opts$look_schedule_type
  s$numberOfLooks                          <- as.integer(opts$number_of_looks)
  s$firstInformationFraction               <- as.numeric(opts$first_information_fraction)
  s$initialSampleSize                      <- as.integer(opts$initial_sample_size)
  s$sampleSizeIncreasePerLook              <- as.integer(opts$sample_size_increase_per_look)
  s$maximumSampleSize                      <- as.integer(opts$maximum_sample_size)
  s$sampleSizeSchedule                     <- opts$sample_size_schedule
  s$sampleSizeScheduleGroup2               <- opts$sample_size_schedule_group_2
  s$informationFractionSchedule            <- opts$information_fraction_schedule
  s$lowerSearchBoundForMaximumSampleSize   <- as.integer(opts$lower_search_bound_for_maximum_sample_size)
  s$upperSearchBoundForMaximumSampleSize   <- as.integer(opts$upper_search_bound_for_maximum_sample_size)
  s$sampleSizeSearchStrategy               <- opts$sample_size_search_strategy
  s$exactIntegrationOverAllRegions         <- isTRUE(opts$exact_integration_over_all_regions)
  s$integrationMethod                      <- opts$integration_method
  s$integrationGridPoints                  <- as.integer(opts$integration_grid_points)
  s$integrationAbsoluteTolerance           <- as.numeric(opts$integration_absolute_tolerance)
  s$integrationRelativeTolerance           <- as.numeric(opts$integration_relative_tolerance)
  s$integrationMaximumPoints               <- as.integer(opts$integration_maximum_points)

  core <- tryCatch(bfsd_core_step(s), error = function(e) e)
  if (inherits(core, "error")) {
    report$callout("bfsd_error", paste("Unable to compute Bayes factor sequential design:", .pwr_clean_error(core)),
                   level = "error", title = "Bayes Factor Sequential Design")
    return(report)
  }

  basis <- opts$sample_size_basis
  c_h1 <- .bfsd_ctx_for(core, basis, "h1")
  c_h0 <- .bfsd_ctx_for(core, basis, "h0")
  av_h1 <- .bfsd_row_avail(core, basis, "h1")
  av_h0 <- .bfsd_row_avail(core, basis, "h0")

  h1_final <- c(
    null        = if (av_h1) .pwr_clamp_prob(utils::tail(c_h1$design$cumpH0, 1L)) else NA_real_,
    undecided   = if (av_h1) .pwr_clamp_prob(utils::tail(c_h1$design$cumpInc, 1L)) else NA_real_,
    alternative = if (av_h1) .pwr_clamp_prob(utils::tail(c_h1$design$cumpH1, 1L)) else NA_real_
  )
  h0_final <- c(
    null        = if (av_h0) .pwr_clamp_prob(utils::tail(c_h0$null$cumpH0, 1L)) else NA_real_,
    undecided   = if (av_h0) .pwr_clamp_prob(utils::tail(c_h0$null$cumpInc, 1L)) else NA_real_,
    alternative = if (av_h0) .pwr_clamp_prob(utils::tail(c_h0$null$cumpH1, 1L)) else NA_real_
  )

  # 1. Design Summary Table
  if (isTRUE(opts$design_summary)) {
    cols <- list(
      jaspNg::jasp_col("designPrior", "Design Prior", "string"),
      jaspNg::jasp_col("evidenceThreshold", "Evidence Threshold", "string", overtitle = "User Defined")
    )
    if (isTRUE(core$is_search)) {
      cols[[length(cols) + 1L]] <- jaspNg::jasp_col("targetProbability", "Target Probability", "number", overtitle = "User Defined")
    }
    cols[[length(cols) + 1L]] <- jaspNg::jasp_col("actualProbability", "Achieved Probability", "number", overtitle = "Computed")
    if (s$isIndependentSamples) {
      cols[[length(cols) + 1L]] <- jaspNg::jasp_col("maximumN1", "Maximum N\u2081", "int", overtitle = "Computed")
      cols[[length(cols) + 1L]] <- jaspNg::jasp_col("maximumN2", "Maximum N\u2082", "int", overtitle = "Computed")
    } else {
      cols[[length(cols) + 1L]] <- jaspNg::jasp_col("maximumN", "Maximum N", "int", overtitle = "Computed")
    }

    mk_sum_row <- function(u, ctx, av, ach) {
      rw <- list(designPrior = .bf_under_label(u), evidenceThreshold = .bf_threshold_label(s, u))
      if (isTRUE(core$is_search)) rw$targetProbability <- .bf_target_power(s, u)
      rw$actualProbability <- if (av) ach else NA_real_
      if (s$isIndependentSamples) {
        rw$maximumN1 <- if (av) as.integer(max(ctx$n1Seq)) else NA_integer_
        rw$maximumN2 <- if (av) as.integer(max(ctx$n2Seq)) else NA_integer_
      } else {
        rw$maximumN <- if (av) as.integer(max(ctx$n1Seq)) else NA_integer_
      }
      rw
    }

    fns <- character(0)
    if (isTRUE(core$is_search) && all(core$reached)) {
      n1m <- max(core$common$n1Seq); n2m <- max(core$common$n2Seq)
      fns <- c(fns, if (s$isIndependentSamples) {
        sprintf("To satisfy both design priors in a single sequential design, use a final look of N\u2081 = %d and N\u2082 = %d (total N = %d).", n1m, n2m, n1m + n2m)
      } else {
        sprintf("To satisfy both design priors in a single sequential design, use a final look of N = %d.", n1m)
      })
    }
    if (isTRUE(opts$explanatory_text)) {
      fns <- c(fns, "Achieved probabilities are cumulative stopping probabilities for conclusive evidence through the final planned look.")
    }

    report$table(
      "bfsd_design_summary", "Bayes Factor Sequential Design",
      columns = cols,
      rows = list(
        mk_sum_row("h1", c_h1, av_h1, unname(h1_final[["alternative"]])),
        mk_sum_row("h0", c_h0, av_h0, unname(h0_final[["null"]]))
      ),
      footnotes = fns
    )
  }

  # 2. Sample Size Operating Characteristics
  if (isTRUE(opts$sample_size_summary)) {
    cols <- list(jaspNg::jasp_col("designPrior", "Design Prior", "string"))
    if (isTRUE(core$is_search)) cols[[length(cols) + 1L]] <- jaspNg::jasp_col("evidenceThreshold", "Evidence Threshold", "string", overtitle = "User Defined")
    cols[[length(cols) + 1L]] <- jaspNg::jasp_col("looks", "Looks", "int")
    if (s$isIndependentSamples) {
      cols <- c(cols, list(
        jaspNg::jasp_col("firstN1", "N\u2081", "int", overtitle = "First Look"),
        jaspNg::jasp_col("firstN2", "N\u2082", "int", overtitle = "First Look"),
        jaspNg::jasp_col("maximumN1", "N\u2081", "int", overtitle = "Maximum Sample Size"),
        jaspNg::jasp_col("maximumN2", "N\u2082", "int", overtitle = "Maximum Sample Size"),
        jaspNg::jasp_col("meanN1", "N\u2081", "number", overtitle = "Mean Sample Size"),
        jaspNg::jasp_col("meanN2", "N\u2082", "number", overtitle = "Mean Sample Size"),
        jaspNg::jasp_col("sdN1", "N\u2081", "number", overtitle = "Standard Deviation"),
        jaspNg::jasp_col("sdN2", "N\u2082", "number", overtitle = "Standard Deviation")
      ))
    } else {
      cols <- c(cols, list(
        jaspNg::jasp_col("firstN", "N", "int", overtitle = "First Look"),
        jaspNg::jasp_col("maximumN", "N", "int", overtitle = "Maximum Sample Size"),
        jaspNg::jasp_col("meanN", "N", "number", overtitle = "Mean Sample Size"),
        jaspNg::jasp_col("sdN", "N", "number", overtitle = "Standard Deviation")
      ))
    }

    mk_ss_row <- function(u, ctx, av) {
      des <- if (u == "h0") ctx$null else ctx$design
      e1 <- .bfsd_expected_n(des, ctx$n1Seq)
      e2 <- .bfsd_expected_n(des, ctx$n2Seq)
      rw <- list(designPrior = .bf_under_label(u))
      if (isTRUE(core$is_search)) rw$evidenceThreshold <- .bf_threshold_label(s, u)
      rw$looks <- length(ctx$n1Seq)
      if (s$isIndependentSamples) {
        rw$firstN1 <- if (av) as.integer(ctx$n1Seq[1L]) else NA_integer_
        rw$firstN2 <- if (av) as.integer(ctx$n2Seq[1L]) else NA_integer_
        rw$maximumN1 <- if (av) as.integer(max(ctx$n1Seq)) else NA_integer_
        rw$maximumN2 <- if (av) as.integer(max(ctx$n2Seq)) else NA_integer_
        rw$meanN1 <- if (av) unname(e1[["mean"]]) else NA_real_
        rw$meanN2 <- if (av) unname(e2[["mean"]]) else NA_real_
        rw$sdN1 <- if (av) unname(e1[["sd"]]) else NA_real_
        rw$sdN2 <- if (av) unname(e2[["sd"]]) else NA_real_
      } else {
        rw$firstN <- if (av) as.integer(ctx$n1Seq[1L]) else NA_integer_
        rw$maximumN <- if (av) as.integer(max(ctx$n1Seq)) else NA_integer_
        rw$meanN <- if (av) unname(e1[["mean"]]) else NA_real_
        rw$sdN <- if (av) unname(e1[["sd"]]) else NA_real_
      }
      rw
    }

    report$table(
      "bfsd_sample_size_summary", "Sample Size Operating Characteristics",
      columns = cols,
      rows = list(mk_ss_row("h1", c_h1, av_h1), mk_ss_row("h0", c_h0, av_h0))
    )
  }

  # 3. Evidence Probabilities Table
  if (isTRUE(opts$evidence_probabilities)) {
    report$table(
      "bfsd_evidence_probabilities", "Bayes Factor Evidence Probabilities",
      columns = list(
        jaspNg::jasp_col("under", "Design Prior", "string"),
        jaspNg::jasp_col("null", "Evidence for H\u2080", "number"),
        jaspNg::jasp_col("undecided", "Inconclusive", "number"),
        jaspNg::jasp_col("alternative", "Evidence for H\u2081", "number")
      ),
      rows = list(
        list(under = "Under H\u2081", null = unname(h1_final[["null"]]), undecided = unname(h1_final[["undecided"]]), alternative = unname(h1_final[["alternative"]])),
        list(under = "Under H\u2080", null = unname(h0_final[["null"]]), undecided = unname(h0_final[["undecided"]]), alternative = unname(h0_final[["alternative"]]))
      )
    )
  }

  # 4. Design Specification Table
  if (isTRUE(opts$design_specification)) {
    extra_fn <- if (s$isTTest && !identical(s$nullValue, 0)) {
      "Sequential bfpwr t-test calculations are performed on the effect-size scale centered at the null value."
    } else {
      character(0)
    }
    .bf_emit_specification_table(report, s, "bfsd_design_specification",
                                 explanatory_text = opts$explanatory_text, extra_footnotes = extra_fn)
  }

  sep_sched <- isTRUE(core$is_search) && identical(basis, "eachHypothesis") &&
    (!identical(as.integer(c_h1$n1Seq), as.integer(c_h0$n1Seq)) || !identical(as.integer(c_h1$n2Seq), as.integer(c_h0$n2Seq)))
  pad_len <- function(x, n) { out <- rep(NA_real_, n); out[seq_along(x)] <- x; out }
  pad_int <- function(x, n) { out <- rep(NA_integer_, n); out[seq_along(x)] <- as.integer(x); out }

  # 5. Cumulative Evidence Probabilities by Look
  if (isTRUE(opts$cumulative_evidence_probabilities)) {
    n_looks <- max(length(c_h1$n1Seq), length(c_h0$n1Seq))
    cols <- list(jaspNg::jasp_col("look", "Look", "int"))
    if (sep_sched) {
      if (s$isIndependentSamples) {
        cols <- c(cols, list(jaspNg::jasp_col("h1N1", "N\u2081", "int", overtitle = "Design Prior: Under H\u2081"),
                             jaspNg::jasp_col("h1N2", "N\u2082", "int", overtitle = "Design Prior: Under H\u2081")))
      } else {
        cols <- c(cols, list(jaspNg::jasp_col("h1N", "N", "int", overtitle = "Design Prior: Under H\u2081")))
      }
      cols <- c(cols, list(
        jaspNg::jasp_col("h1Alternative", "Evidence for H\u2081", "number", overtitle = "Design Prior: Under H\u2081"),
        jaspNg::jasp_col("h1Undecided", "Inconclusive", "number", overtitle = "Design Prior: Under H\u2081"),
        jaspNg::jasp_col("h1Null", "Evidence for H\u2080", "number", overtitle = "Design Prior: Under H\u2081")
      ))
      if (s$isIndependentSamples) {
        cols <- c(cols, list(jaspNg::jasp_col("h0N1", "N\u2081", "int", overtitle = "Design Prior: Under H\u2080"),
                             jaspNg::jasp_col("h0N2", "N\u2082", "int", overtitle = "Design Prior: Under H\u2080")))
      } else {
        cols <- c(cols, list(jaspNg::jasp_col("h0N", "N", "int", overtitle = "Design Prior: Under H\u2080")))
      }
      cols <- c(cols, list(
        jaspNg::jasp_col("h0Alternative", "Evidence for H\u2081", "number", overtitle = "Design Prior: Under H\u2080"),
        jaspNg::jasp_col("h0Undecided", "Inconclusive", "number", overtitle = "Design Prior: Under H\u2080"),
        jaspNg::jasp_col("h0Null", "Evidence for H\u2080", "number", overtitle = "Design Prior: Under H\u2080")
      ))
    } else {
      if (s$isIndependentSamples) {
        cols <- c(cols, list(jaspNg::jasp_col("n1", "N\u2081", "int"), jaspNg::jasp_col("n2", "N\u2082", "int")))
      } else {
        cols <- c(cols, list(jaspNg::jasp_col("n", "N", "int")))
      }
      cols <- c(cols, list(
        jaspNg::jasp_col("h1Alternative", "Evidence for H\u2081", "number", overtitle = "Design Prior: Under H\u2081"),
        jaspNg::jasp_col("h1Undecided", "Inconclusive", "number", overtitle = "Design Prior: Under H\u2081"),
        jaspNg::jasp_col("h1Null", "Evidence for H\u2080", "number", overtitle = "Design Prior: Under H\u2081"),
        jaspNg::jasp_col("h0Alternative", "Evidence for H\u2081", "number", overtitle = "Design Prior: Under H\u2080"),
        jaspNg::jasp_col("h0Undecided", "Inconclusive", "number", overtitle = "Design Prior: Under H\u2080"),
        jaspNg::jasp_col("h0Null", "Evidence for H\u2080", "number", overtitle = "Design Prior: Under H\u2080")
      ))
    }

    h1_a <- pad_len(c_h1$design$cumpH1, n_looks); h1_u <- pad_len(c_h1$design$cumpInc, n_looks); h1_0 <- pad_len(c_h1$design$cumpH0, n_looks)
    h0_a <- pad_len(c_h0$null$cumpH1, n_looks);   h0_u <- pad_len(c_h0$null$cumpInc, n_looks);   h0_0 <- pad_len(c_h0$null$cumpH0, n_looks)
    h1_n1 <- pad_int(c_h1$n1Seq, n_looks); h1_n2 <- pad_int(c_h1$n2Seq, n_looks)
    h0_n1 <- pad_int(c_h0$n1Seq, n_looks); h0_n2 <- pad_int(c_h0$n2Seq, n_looks)

    rows <- lapply(seq_len(n_looks), function(i) {
      rw <- list(look = i)
      if (sep_sched) {
        if (s$isIndependentSamples) { rw$h1N1 <- h1_n1[i]; rw$h1N2 <- h1_n2[i] } else { rw$h1N <- h1_n1[i] }
        rw$h1Alternative <- h1_a[i]; rw$h1Undecided <- h1_u[i]; rw$h1Null <- h1_0[i]
        if (s$isIndependentSamples) { rw$h0N1 <- h0_n1[i]; rw$h0N2 <- h0_n2[i] } else { rw$h0N <- h0_n1[i] }
        rw$h0Alternative <- h0_a[i]; rw$h0Undecided <- h0_u[i]; rw$h0Null <- h0_0[i]
      } else {
        if (s$isIndependentSamples) { rw$n1 <- h1_n1[i]; rw$n2 <- h1_n2[i] } else { rw$n <- h1_n1[i] }
        rw$h1Alternative <- h1_a[i]; rw$h1Undecided <- h1_u[i]; rw$h1Null <- h1_0[i]
        rw$h0Alternative <- h0_a[i]; rw$h0Undecided <- h0_u[i]; rw$h0Null <- h0_0[i]
      }
      rw
    })
    report$table("bfsd_cumulative_evidence", "Cumulative Evidence Probabilities by Look", columns = cols, rows = rows)
  }

  # 6. Incremental Stopping Probabilities by Look
  if (isTRUE(opts$incremental_stopping_probabilities)) {
    n_looks <- max(length(c_h1$n1Seq), length(c_h0$n1Seq))
    h1_da <- diff(c(0, c_h1$design$cumpH1)); h1_d0 <- diff(c(0, c_h1$design$cumpH0))
    h0_da <- diff(c(0, c_h0$null$cumpH1));   h0_d0 <- diff(c(0, c_h0$null$cumpH0))
    cols <- list(jaspNg::jasp_col("look", "Look", "int"))
    if (s$isIndependentSamples) {
      cols <- c(cols, list(jaspNg::jasp_col("n1", "N\u2081", "int"), jaspNg::jasp_col("n2", "N\u2082", "int")))
    } else {
      cols <- c(cols, list(jaspNg::jasp_col("n", "N", "int")))
    }
    cols <- c(cols, list(
      jaspNg::jasp_col("h1AlternativeStop", "Stop for H\u2081", "number", overtitle = "Design Prior: Under H\u2081"),
      jaspNg::jasp_col("h1NullStop", "Stop for H\u2080", "number", overtitle = "Design Prior: Under H\u2081"),
      jaspNg::jasp_col("h1AnyStop", "Any Stop", "number", overtitle = "Design Prior: Under H\u2081"),
      jaspNg::jasp_col("h0AlternativeStop", "Stop for H\u2081", "number", overtitle = "Design Prior: Under H\u2080"),
      jaspNg::jasp_col("h0NullStop", "Stop for H\u2080", "number", overtitle = "Design Prior: Under H\u2080"),
      jaspNg::jasp_col("h0AnyStop", "Any Stop", "number", overtitle = "Design Prior: Under H\u2080")
    ))
    h1_n1 <- pad_int(c_h1$n1Seq, n_looks); h1_n2 <- pad_int(c_h1$n2Seq, n_looks)
    p_h1a <- pad_len(h1_da, n_looks); p_h10 <- pad_len(h1_d0, n_looks)
    p_h0a <- pad_len(h0_da, n_looks); p_h00 <- pad_len(h0_d0, n_looks)
    rows <- lapply(seq_len(n_looks), function(i) {
      rw <- list(look = i)
      if (s$isIndependentSamples) { rw$n1 <- h1_n1[i]; rw$n2 <- h1_n2[i] } else { rw$n <- h1_n1[i] }
      rw$h1AlternativeStop <- p_h1a[i]; rw$h1NullStop <- p_h10[i]; rw$h1AnyStop <- p_h1a[i] + p_h10[i]
      rw$h0AlternativeStop <- p_h0a[i]; rw$h0NullStop <- p_h00[i]; rw$h0AnyStop <- p_h0a[i] + p_h00[i]
      rw
    })
    report$table("bfsd_incremental_stopping", "Incremental Stopping Probabilities by Look", columns = cols, rows = rows)
  }

  # 7. Stopping Boundaries Table
  common_ctx <- .bfsd_common_ctx(core, basis)
  if (isTRUE(opts$stopping_boundaries_table)) {
    bdf <- .bfsd_boundary_rows(s, common_ctx)
    b_cols <- list(jaspNg::jasp_col("look", "Look", "int"))
    if (s$isIndependentSamples) {
      b_cols <- c(b_cols, list(jaspNg::jasp_col("n1", "N\u2081", "int"), jaspNg::jasp_col("n2", "N\u2082", "int")))
    } else {
      b_cols <- c(b_cols, list(jaspNg::jasp_col("n", "N", "int")))
    }
    h1_ot <- sprintf("Stop for H\u2081: %s", .bf_threshold_label(s, "h1"))
    h0_ot <- sprintf("Stop for H\u2080: %s", .bf_threshold_label(s, "h0"))
    b_cols <- c(b_cols, list(
      jaspNg::jasp_col("h1Lower", "Lower Statistic", "number", overtitle = h1_ot),
      jaspNg::jasp_col("h1Upper", "Upper Statistic", "number", overtitle = h1_ot),
      jaspNg::jasp_col("h0Lower", "Lower Statistic", "number", overtitle = h0_ot),
      jaspNg::jasp_col("h0Upper", "Upper Statistic", "number", overtitle = h0_ot)
    ))
    report$table(
      "bfsd_stopping_boundaries", "Stopping Boundaries",
      columns   = b_cols,
      rows      = .pwr_df_to_row_list(bdf),
      footnotes = "Boundaries are shown on the test-statistic scale. Empty cells mean no finite statistic reaches that evidence threshold at that look."
    )
  }

  # 8. Prior Distribution Plots
  .bf_emit_prior_plots(report, s, opts, id_prefix = "bfsd")

  # 9. Cumulative Evidence Probabilities Plot
  dims <- .pwr_plot_dims(opts$plot_width, opts$plot_height, 520L, 350L)
  x_lbl <- if (s$isIndependentSamples) "Sample size (group 1)" else "Sample size"

  if (isTRUE(opts$cumulative_evidence_probabilities_plot)) {
    mk_plot_df <- function(u, ctx) {
      des <- if (u == "h0") ctx$null else ctx$design
      h1_o <- if (u == "h1") "Conclusive" else "Misleading"
      h0_o <- if (u == "h0") "Conclusive" else "Misleading"
      data.frame(
        n           = rep(ctx$n1Seq, 3L),
        probability = c(des$cumpH1, des$cumpInc, des$cumpH0),
        outcome     = rep(c(h1_o, "Inconclusive", h0_o), each = length(ctx$n1Seq)),
        under       = .bf_under_label(u),
        stringsAsFactors = FALSE
      )
    }
    full_df <- rbind(mk_plot_df("h1", c_h1), mk_plot_df("h0", c_h0))
    base_title <- "Cumulative Evidence Probabilities by Look"

    if (isTRUE(opts$combine_h1_h0_figures)) {
      tlines <- if (isTRUE(core$is_search)) c(.bf_target_power(s, "h1"), .bf_target_power(s, "h0")) else numeric(0)
      spec <- .bfd_plot_evidence_curve(
        full_df, x_field = "n", x_label = x_lbl, y_label = "Cumulative probability",
        log_x = FALSE, target_lines = tlines, show_points = TRUE,
        legend_pos = opts$legend_position, palette = opts$color_palette,
        width = dims$width, height = dims$height
      )
      report$plot("bfsd_cumulative_plot", base_title, spec, width = dims$width, height = dims$height)
    } else {
      for (u in c("h1", "h0")) {
        sub_df <- full_df[full_df$under == .bf_under_label(u), , drop = FALSE]
        tlines <- if (isTRUE(core$is_search)) .bf_target_power(s, u) else numeric(0)
        spec <- .bfd_plot_evidence_curve(
          sub_df, x_field = "n", x_label = x_lbl, y_label = "Cumulative probability",
          log_x = FALSE, target_lines = tlines, show_points = TRUE,
          legend_pos = opts$legend_position, palette = opts$color_palette,
          width = dims$width, height = dims$height
        )
        report$plot(paste0("bfsd_cumulative_plot_", u),
                    sprintf("%s: %s", base_title, .bf_design_prior_under_label(u)),
                    spec, width = dims$width, height = dims$height)
      }
    }
  }

  # 10. Stopping Boundaries Plot
  if (isTRUE(opts$stopping_boundaries_plot)) {
    bdf <- .bfsd_boundary_rows(s, common_ctx)
    n_ax <- common_ctx$n1Seq
    plot_df <- rbind(
      data.frame(n = n_ax, criticalValue = bdf$h1Upper, target = "H\u2081", boundary = "Upper", stringsAsFactors = FALSE),
      data.frame(n = n_ax, criticalValue = bdf$h0Upper, target = "H\u2080", boundary = "Upper", stringsAsFactors = FALSE),
      data.frame(n = n_ax, criticalValue = bdf$h1Lower, target = "H\u2081", boundary = "Lower", stringsAsFactors = FALSE),
      data.frame(n = n_ax, criticalValue = bdf$h0Lower, target = "H\u2080", boundary = "Lower", stringsAsFactors = FALSE)
    )
    plot_df <- plot_df[is.finite(plot_df$criticalValue), , drop = FALSE]
    if (nrow(plot_df) > 0L) {
      y_lbl <- if (s$isTTest) "Critical t-value" else "Critical z-value"
      spec <- .bfsd_plot_stopping_boundaries(
        plot_df, x_label = x_lbl, y_label = y_lbl,
        legend_pos = opts$legend_position, palette = opts$color_palette,
        width = dims$width, height = dims$height
      )
      report$plot("bfsd_stopping_boundaries_plot", "Stopping Boundaries", spec,
                  width = dims$width, height = dims$height)
    }
  }

  # 11. Observed Data Analysis
  .bf_emit_observed_analysis(report, data, opts, s, id_prefix = "bfsd", sequential = TRUE)

  # 12. Report Text
  if (isTRUE(opts$generate_report)) {
    latex <- isTRUE(opts$generate_report_latex_formatted_output)
    e_h1 <- .bfsd_expected_n(c_h1$design, c_h1$n1Seq)
    e_h0 <- .bfsd_expected_n(c_h0$null, c_h0$n1Seq)
    txt <- sprintf(
      "We performed a sequential Bayes factor design calculation for a %s using the bfpwr package. Under H\u2081, the planned maximum sample size was %d with E(n) = %.1f (SD = %.1f) and conclusive probability %s. Under H\u2080, the planned maximum sample size was %d with E(n) = %.1f (SD = %.1f) and conclusive probability %s.",
      .bf_test_label(s$statisticalTest),
      max(c_h1$n1Seq), e_h1[["mean"]], e_h1[["sd"]], .bf_fmt_report_prob(h1_final[["alternative"]]),
      max(c_h0$n1Seq), e_h0[["mean"]], e_h0[["sd"]], .bf_fmt_report_prob(h0_final[["null"]])
    )
    report$text("bfsd_report", txt, title = "Report", format = if (latex) "plain" else "markdown")
  }

  # 13. Copyable R Code
  if (isTRUE(opts$generate_r_code)) {
    report$code("bfsd_r_code", .bfsd_build_r_code(s, core), language = "r", title = "R Code")
  }

  report
}
