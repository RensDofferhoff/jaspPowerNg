# Shared Bayes Factor Design & Sequential Design helpers for `jaspPowerNg`.
# Handles:
#   - Settings normalization matching QML defaults (t / z / general z / binomial)
#   - Prior density & point-mass spike grids for native VL6 plots
#   - Observed data analysis from summary statistics OR D11-encoded dataset columns
#   - Report prose (plain + LaTeX) and design specification tables

# ── Test / Prior Normalization ────────────────────────────────────────────────

.bf_test_type <- function(test) {
  switch(
    test,
    independentSamplesTTest = "two.sample",
    independentSamplesZTest = "two.sample",
    pairedSamplesTTest      = "paired",
    pairedSamplesZTest      = "paired",
    oneSampleTTest          = "one.sample",
    oneSampleZTest          = "one.sample",
    oneSampleProportion     = "binomial",
    generalZApproximation   = "general",
    stop(sprintf("Unsupported statisticalTest '%s'.", test))
  )
}

.bf_test_label <- function(test) {
  switch(
    test,
    independentSamplesTTest = "independent-samples t-test",
    pairedSamplesTTest      = "paired-samples t-test",
    oneSampleTTest          = "one-sample t-test",
    independentSamplesZTest = "independent-samples z-test",
    pairedSamplesZTest      = "paired-samples z-test",
    oneSampleZTest          = "one-sample z-test",
    oneSampleProportion     = "one-sample proportion test",
    generalZApproximation   = "general z-approximation",
    test
  )
}

.bf_observed_test_label <- function(test) {
  switch(
    test,
    independentSamplesTTest = "Independent Samples T-Test",
    pairedSamplesTTest      = "Paired Samples T-Test",
    oneSampleTTest          = "One Sample T-Test",
    independentSamplesZTest = "Independent Samples Z-Test",
    pairedSamplesZTest      = "Paired Samples Z-Test",
    oneSampleZTest          = "One Sample Z-Test",
    oneSampleProportion     = "One Sample Proportion Test",
    generalZApproximation   = "General (z-approximation)",
    test
  )
}

.bf_prepare_base_settings <- function(opts, sequential = FALSE) {
  test <- opts$statistical_test
  is_ind <- grepl("independentSamples", test, fixed = TRUE)
  is_t <- grepl("TTest", test, fixed = TRUE)
  is_gen_z <- identical(test, "generalZApproximation")
  is_z <- grepl("ZTest", test, fixed = TRUE) || is_gen_z
  is_bin <- !isTRUE(sequential) && identical(test, "oneSampleProportion")

  # Match QML DropDown indexDefaultValue: 0 when caller switches statisticalTest without overriding prior
  ap_dist <- opts$analysis_prior_distribution
  if (is_bin) {
    ap_dist <- "beta"
  } else if (is_z && !(ap_dist %in% c("normal", "point", "normalMomentMode", "normalMomentSpread"))) {
    ap_dist <- "normal"
  } else if (is_t && !(ap_dist %in% c("cauchy", "t"))) {
    ap_dist <- "cauchy"
  }

  alt <- if (identical(ap_dist, "point")) {
    "two.sided"
  } else {
    switch(
      opts$analysis_prior_direction,
      twoSided = "two.sided",
      less     = "less",
      greater  = "greater",
      "greater"
    )
  }

  null_dist <- opts$null_prior_distribution
  is_dir_z <- isTRUE(sequential) && is_z && identical(ap_dist, "normal") &&
    !identical(alt, "two.sided") && identical(null_dist, "normal")

  is_std_z <- is_z && !is_gen_z && !identical(opts$z_test_scale, "raw")
  known_sd <- if (is_std_z) 1.0 else as.numeric(opts$known_standard_deviation)

  list(
    sequential                               = isTRUE(sequential),
    statisticalTest                          = test,
    testType                                 = .bf_test_type(test),
    isIndependentSamples                     = is_ind,
    isTTest                                  = is_t,
    isGeneralZ                               = is_gen_z,
    isZTest                                  = is_z,
    isBinomial                               = is_bin,
    isStandardizedZ                          = is_std_z,
    isDirectionalZTest                       = is_dir_z,
    calculationTarget                        = opts$calculation_target,
    conclusiveEvidenceThresholdH1            = as.numeric(opts$conclusive_evidence_threshold_h1),
    conclusiveEvidenceThresholdH0            = as.numeric(opts$conclusive_evidence_threshold_h0),
    probabilityOfConclusiveEvidenceUnderH1   = as.numeric(opts$probability_of_conclusive_evidence_under_h1),
    probabilityOfConclusiveEvidenceUnderH0   = as.numeric(opts$probability_of_conclusive_evidence_under_h0),
    sampleSizeAllocationRatio                = as.numeric(opts$sample_size_allocation_ratio),
    zTestScale                               = opts$z_test_scale,
    knownStandardDeviation                   = known_sd,
    unitInformationSd                        = as.numeric(opts$unit_information_sd),
    nullPriorDistribution                    = null_dist,
    nullValue                                = as.numeric(opts$null_value),
    nullProportion                           = as.numeric(opts$null_proportion),
    binomialTestType                         = if (identical(null_dist, "beta")) "direction" else "point",
    analysisPriorDistribution                = ap_dist,
    analysisPriorDirection                   = opts$analysis_prior_direction,
    alternative                              = alt,
    analysisPriorLocation                    = as.numeric(opts$analysis_prior_location),
    analysisPriorMean                        = as.numeric(opts$analysis_prior_mean),
    analysisPriorScale                       = as.numeric(opts$analysis_prior_scale),
    analysisPriorSpread                      = as.numeric(opts$analysis_prior_spread),
    analysisPriorMode                        = as.numeric(opts$analysis_prior_mode),
    tPriorLocation                           = as.numeric(opts$t_prior_location),
    tPriorScale                              = as.numeric(opts$t_prior_scale),
    tPriorDegreesOfFreedom                   = as.numeric(opts$t_prior_degrees_of_freedom),
    analysisPriorSuccesses                   = as.numeric(opts$analysis_prior_successes),
    analysisPriorFailures                    = as.numeric(opts$analysis_prior_failures),
    designNullPriorDistribution              = opts$design_null_prior_distribution,
    designNullPriorMean                      = as.numeric(opts$design_null_prior_mean),
    designNullPriorStandardDeviation         = as.numeric(opts$design_null_prior_standard_deviation),
    binomialDesignNullPriorDistribution      = opts$binomial_design_null_prior_distribution,
    designNullProportion                     = as.numeric(opts$design_null_proportion),
    designNullPriorSuccesses                 = as.numeric(opts$design_null_prior_successes),
    designNullPriorFailures                  = as.numeric(opts$design_null_prior_failures),
    designNullPriorLowerTruncation           = as.numeric(opts$design_null_prior_lower_truncation),
    designNullPriorUpperTruncation           = as.numeric(opts$design_null_prior_upper_truncation),
    designPriorDistribution                  = opts$design_prior_distribution,
    designPriorMean                          = as.numeric(opts$design_prior_mean),
    designPriorStandardDeviation             = as.numeric(opts$design_prior_standard_deviation),
    binomialDesignPriorDistribution          = opts$binomial_design_prior_distribution,
    designProportion                         = as.numeric(opts$design_proportion),
    designPriorSuccesses                     = as.numeric(opts$design_prior_successes),
    designPriorFailures                      = as.numeric(opts$design_prior_failures),
    designPriorLowerTruncation               = as.numeric(opts$design_prior_lower_truncation),
    designPriorUpperTruncation               = as.numeric(opts$design_prior_upper_truncation),
    tSearchRangeMode                         = opts$t_search_range_mode,
    tSearchRangeLower                        = as.numeric(opts$t_search_range_lower),
    tSearchRangeUpper                        = as.numeric(opts$t_search_range_upper)
  )
}

# ── Shared Prior & Threshold Accessors ────────────────────────────────────────

.bf_event_k <- function(s, target) {
  if (target == "h1") 1.0 / s$conclusiveEvidenceThresholdH1 else s$conclusiveEvidenceThresholdH0
}

.bf_lower_tail <- function(target) identical(target, "h1")

.bf_target_power <- function(s, target) {
  if (target == "h1") s$probabilityOfConclusiveEvidenceUnderH1 else s$probabilityOfConclusiveEvidenceUnderH0
}

.bf_t_search_range <- function(s) {
  if (!identical(s$tSearchRangeMode, "custom")) return("adaptive")
  c(s$tSearchRangeLower, s$tSearchRangeUpper)
}

.bf_z_pm <- function(s) if (identical(s$analysisPriorDistribution, "point")) s$analysisPriorLocation else s$analysisPriorMean
.bf_z_psd <- function(s) if (identical(s$analysisPriorDistribution, "point")) 0.0 else s$analysisPriorScale
.bf_moment_spread <- function(s) if (identical(s$analysisPriorDistribution, "normalMomentMode")) s$analysisPriorMode / sqrt(2) else s$analysisPriorSpread
.bf_moment_mode <- function(s) sqrt(2) * .bf_moment_spread(s)
.bf_t_df <- function(s) if (isTRUE(s$isTTest) && identical(s$analysisPriorDistribution, "cauchy")) 1.0 else s$tPriorDegreesOfFreedom
.bf_t_loc_rel <- function(s) s$tPriorLocation - s$nullValue
.bf_z_alt <- function(s) if (isTRUE(s$isDirectionalZTest)) "two.sided" else s$alternative

.bf_z_usd <- function(s) {
  if (isTRUE(s$isGeneralZ)) return(s$unitInformationSd)
  if (isTRUE(s$isIndependentSamples)) return(s$knownStandardDeviation * sqrt(1 + 1 / s$sampleSizeAllocationRatio))
  s$knownStandardDeviation
}

.bf_n2 <- function(s, n1) {
  if (!isTRUE(s$isIndependentSamples)) return(as.integer(n1))
  as.integer(ceiling(n1 * s$sampleSizeAllocationRatio))
}

.bf_cont_design_prior <- function(s, under) {
  if (identical(under, "h0")) {
    dist <- s$designNullPriorDistribution
    mean_v <- s$designNullPriorMean
    sd_v <- if (dist == "point") 0.0 else s$designNullPriorStandardDeviation
  } else {
    dist <- s$designPriorDistribution
    mean_v <- s$designPriorMean
    sd_v <- if (dist == "point") 0.0 else s$designPriorStandardDeviation
  }
  lbl <- if (dist == "point") "Point" else "Normal"
  prm <- if (dist == "point") {
    sprintf("location = %s", .pwr_fmt_sig4(mean_v))
  } else {
    sprintf("mean = %s, sd = %s", .pwr_fmt_sig4(mean_v), .pwr_fmt_sig4(sd_v))
  }
  list(distribution = dist, mean = mean_v, sd = sd_v, label = lbl, parameters = prm)
}

.bf_bin_design_prior <- function(s, under) {
  if (identical(under, "h0")) {
    if (s$binomialDesignNullPriorDistribution == "point") {
      p <- s$designNullProportion
      return(list(distribution = "point", proportion = p, label = "Point proportion",
                  parameters = sprintf("p = %s", .pwr_fmt_sig4(p))))
    }
    a <- s$designNullPriorSuccesses; b <- s$designNullPriorFailures
    l <- s$designNullPriorLowerTruncation; u <- s$designNullPriorUpperTruncation
  } else {
    if (s$binomialDesignPriorDistribution == "point") {
      p <- s$designProportion
      return(list(distribution = "point", proportion = p, label = "Point proportion",
                  parameters = sprintf("p = %s", .pwr_fmt_sig4(p))))
    }
    a <- s$designPriorSuccesses; b <- s$designPriorFailures
    l <- s$designPriorLowerTruncation; u <- s$designPriorUpperTruncation
  }
  list(
    distribution = "beta", a = a, b = b, lower = l, upper = u, label = "Beta",
    parameters = sprintf("a = %s, b = %s, lower = %s, upper = %s",
                         .pwr_fmt_sig4(a), .pwr_fmt_sig4(b), .pwr_fmt_sig4(l), .pwr_fmt_sig4(u))
  )
}

.bf_bin_design_args <- function(s, under = "h1") {
  dp <- .bf_bin_design_prior(s, under)
  if (dp$distribution == "point") return(list(dp = dp$proportion))
  list(dp = NA_real_, da = dp$a, db = dp$b, dl = dp$lower, du = dp$upper)
}

.bf_under_label <- function(under) if (under == "h1") "Under H\u2081" else "Under H\u2080"
.bf_design_prior_under_label <- function(under) if (under == "h1") "Design Prior Under H\u2081" else "Design Prior Under H\u2080"
.bf_analysis_prior_plot_label <- function(under) if (under == "h0") "Analysis Prior Under H\u2080" else "Analysis Prior Under H\u2081"

.bf_threshold_label <- function(s, target) {
  hdr <- jaspBayesNg::jb_bf_header(if (target == "h1") "BF10" else "BF01")
  thr <- if (target == "h1") s$conclusiveEvidenceThresholdH1 else s$conclusiveEvidenceThresholdH0
  sprintf("%s \u2265 %s", hdr, .pwr_fmt_sig4(thr))
}

.bf_basis_target <- function(basis, under) {
  switch(basis, eachHypothesis = under, bothHypotheses = NULL,
         alternativeHypothesis = "h1", nullHypothesis = "h0", under)
}

# ── Design Specification Table ────────────────────────────────────────────────

.bf_analysis_prior_label <- function(s) {
  if (s$isBinomial) return("Beta")
  if (s$isTTest && s$analysisPriorDistribution == "cauchy") return("Cauchy")
  if (s$isTTest) return("Student-t")
  if (s$analysisPriorDistribution == "point") return("Point")
  if (s$analysisPriorDistribution == "normal") return("Normal")
  "Normal-moment"
}

.bf_analysis_prior_table_label <- function(s) {
  lbl <- .bf_analysis_prior_label(s)
  if (!s$isBinomial && identical(s$alternative, "greater")) return(paste0(lbl, "\u208A"))
  if (!s$isBinomial && identical(s$alternative, "less")) return(paste0(lbl, "\u208B"))
  lbl
}

.bf_analysis_prior_params <- function(s) {
  if (s$isBinomial) {
    return(sprintf("a = %s, b = %s", .pwr_fmt_sig4(s$analysisPriorSuccesses), .pwr_fmt_sig4(s$analysisPriorFailures)))
  }
  if (s$isTTest) {
    if (s$analysisPriorDistribution == "cauchy") {
      return(sprintf("location = %s, scale = %s", .pwr_fmt_sig4(s$tPriorLocation), .pwr_fmt_sig4(s$tPriorScale)))
    }
    return(sprintf("location = %s, scale = %s, df = %s",
                   .pwr_fmt_sig4(s$tPriorLocation), .pwr_fmt_sig4(s$tPriorScale), .pwr_fmt_sig4(.bf_t_df(s))))
  }
  if (s$analysisPriorDistribution == "point") {
    return(sprintf("location = %s", .pwr_fmt_sig4(.bf_z_pm(s))))
  }
  if (s$analysisPriorDistribution == "normal") {
    return(sprintf("mean = %s, sd = %s", .pwr_fmt_sig4(.bf_z_pm(s)), .pwr_fmt_sig4(.bf_z_psd(s))))
  }
  modes <- s$nullValue + c(-1, 1) * .bf_moment_mode(s)
  m_txt <- if (s$alternative == "greater") {
    sprintf("mode = %s", .pwr_fmt_sig4(modes[2L]))
  } else if (s$alternative == "less") {
    sprintf("mode = %s", .pwr_fmt_sig4(modes[1L]))
  } else {
    sprintf("modes = (%s, %s)", .pwr_fmt_sig4(modes[1L]), .pwr_fmt_sig4(modes[2L]))
  }
  sprintf("spread = %s, %s", .pwr_fmt_sig4(.bf_moment_spread(s)), m_txt)
}

.bf_null_prior_string <- function(s) {
  if (!s$isBinomial && !isTRUE(s$isDirectionalZTest)) {
    return(sprintf("Point(location = %s)", .pwr_fmt_sig4(s$nullValue)))
  }
  if (s$isBinomial && s$nullPriorDistribution != "beta") {
    return(sprintf("Point(p = %s)", .pwr_fmt_sig4(s$nullProportion)))
  }
  restr <- if (s$isBinomial) {
    sprintf("p \u2264 %s", .pwr_fmt_sig4(s$nullProportion))
  } else if (identical(s$alternative, "less")) {
    sprintf("\u03B8 \u2265 %s", .pwr_fmt_sig4(s$nullValue))
  } else {
    sprintf("\u03B8 \u2264 %s", .pwr_fmt_sig4(s$nullValue))
  }
  sprintf("%s(%s, %s)", .bf_analysis_prior_label(s), .bf_analysis_prior_params(s), restr)
}

.bf_emit_specification_table <- function(report, s, table_id, explanatory_text = TRUE, extra_footnotes = character(0)) {
  dp_h1 <- if (s$isBinomial) .bf_bin_design_prior(s, "h1") else .bf_cont_design_prior(s, "h1")
  dp_h0 <- if (s$isBinomial) .bf_bin_design_prior(s, "h0") else .bf_cont_design_prior(s, "h0")

  rows <- list(
    list(
      hypothesis    = "H\u2081",
      designPrior   = sprintf("%s(%s)", dp_h1$label, dp_h1$parameters),
      analysisPrior = sprintf("%s(%s)", .bf_analysis_prior_table_label(s), .bf_analysis_prior_params(s))
    ),
    list(
      hypothesis    = "H\u2080",
      designPrior   = sprintf("%s(%s)", dp_h0$label, dp_h0$parameters),
      analysisPrior = .bf_null_prior_string(s)
    )
  )
  fns <- extra_footnotes
  if (isTRUE(explanatory_text)) {
    fns <- c(fns, "The analysis prior is used to compute the Bayes factor from the data. The design prior describes the effect sizes assumed during planning.")
  }
  report$table(
    id        = table_id,
    title     = "Design Specification",
    columns   = list(
      jaspNg::jasp_col("hypothesis", "Hypothesis", "string"),
      jaspNg::jasp_col("designPrior", "Design Prior", "string"),
      jaspNg::jasp_col("analysisPrior", "Analysis Prior", "string")
    ),
    rows      = rows,
    footnotes = fns
  )
}

# ── Prior Distribution Plot Data Builders (VL6) ───────────────────────────────

.bf_prior_density_rows <- function(x, density, prior, lower = -Inf, upper = Inf,
                                   lower_d = NULL, upper_d = NULL) {
  mk <- function(xv, dv) {
    if (length(xv) == 0L) return(data.frame(x = numeric(0), density = numeric(0), prior = character(0), stringsAsFactors = FALSE))
    d <- data.frame(x = as.numeric(xv), density = as.numeric(dv), prior = rep(prior, length(xv)), stringsAsFactors = FALSE)
    d[is.finite(d$x) & is.finite(d$density), , drop = FALSE]
  }
  if (!is.finite(lower) && !is.finite(upper)) return(mk(x, density))
  parts <- list()
  if (is.finite(lower)) {
    parts[[length(parts) + 1L]] <- mk(x[x < lower], rep(0, sum(x < lower)))
    parts[[length(parts) + 1L]] <- mk(lower, 0)
    if (!is.null(lower_d) && is.finite(lower_d)) parts[[length(parts) + 1L]] <- mk(lower, lower_d)
  }
  sup <- x > lower & x < upper
  parts[[length(parts) + 1L]] <- mk(x[sup], density[sup])
  if (is.finite(upper)) {
    if (!is.null(upper_d) && is.finite(upper_d)) parts[[length(parts) + 1L]] <- mk(upper, upper_d)
    parts[[length(parts) + 1L]] <- mk(upper, 0)
    parts[[length(parts) + 1L]] <- mk(x[x > upper], rep(0, sum(x > upper)))
  }
  do.call(rbind, parts)
}

.bf_build_prior_plot_data <- function(s, prior_set, curve_points = 100L) {
  pts <- max(20L, min(300L, as.integer(curve_points)))
  inc_a <- "analysis" %in% prior_set
  inc_d <- "design" %in% prior_set

  if (s$isBinomial) {
    vals <- numeric(0)
    if (inc_a) vals <- c(vals, s$nullProportion, 0, 1)
    if (inc_d) {
      for (u in c("h0", "h1")) {
        dp <- .bf_bin_design_prior(s, u)
        vals <- c(vals, if (dp$distribution == "point") dp$proportion else c(dp$lower, dp$upper))
      }
    }
    x_range <- c(max(0, min(vals, 0)), min(1, max(vals, 1)))
    if (x_range[1L] >= x_range[2L]) x_range <- c(0, 1)
    xx <- seq(max(x_range[1L], 1e-4), min(x_range[2L], 1 - 1e-4), length.out = pts)

    d_rows <- list()
    if (inc_a) {
      a <- s$analysisPriorSuccesses; b <- s$analysisPriorFailures
      raw_d <- stats::dbeta(xx, a, b)
      if (s$nullPriorDistribution == "beta") {
        p0 <- s$nullProportion
        h1_norm <- max(stats::pbeta(p0, a, b, lower.tail = FALSE), 1e-12)
        h0_norm <- max(stats::pbeta(p0, a, b), 1e-12)
        d_rows[[length(d_rows) + 1L]] <- .bf_prior_density_rows(xx, raw_d / h1_norm, .bf_analysis_prior_plot_label("h1"),
                                                                lower = p0, lower_d = stats::dbeta(p0, a, b) / h1_norm)
        d_rows[[length(d_rows) + 1L]] <- .bf_prior_density_rows(xx, raw_d / h0_norm, .bf_analysis_prior_plot_label("h0"),
                                                                upper = p0, upper_d = stats::dbeta(p0, a, b) / h0_norm)
      } else {
        d_rows[[length(d_rows) + 1L]] <- .bf_prior_density_rows(xx, raw_d, .bf_analysis_prior_plot_label("h1"))
      }
    }
    if (inc_d) {
      for (u in c("h0", "h1")) {
        dp <- .bf_bin_design_prior(s, u)
        if (dp$distribution == "beta") {
          norm_v <- max(diff(stats::pbeta(c(dp$lower, dp$upper), dp$a, dp$b)), 1e-12)
          d_rows[[length(d_rows) + 1L]] <- .bf_prior_density_rows(
            xx, stats::dbeta(xx, dp$a, dp$b) / norm_v, .bf_design_prior_under_label(u),
            lower = dp$lower, upper = dp$upper,
            lower_d = stats::dbeta(dp$lower, dp$a, dp$b) / norm_v,
            upper_d = stats::dbeta(dp$upper, dp$a, dp$b) / norm_v
          )
        }
      }
    }
    dens_df <- if (length(d_rows) > 0L) do.call(rbind, d_rows) else data.frame(x = numeric(0), density = numeric(0), prior = character(0), stringsAsFactors = FALSE)
    h_spike <- if (nrow(dens_df) > 0L && any(is.finite(dens_df$density)) && max(dens_df$density, na.rm = TRUE) > 0) 1.15 * max(dens_df$density, na.rm = TRUE) else 1.0
    s_rows <- list()
    if (inc_a && s$nullPriorDistribution != "beta") {
      s_rows[[length(s_rows) + 1L]] <- data.frame(x = s$nullProportion, height = h_spike, prior = .bf_analysis_prior_plot_label("h0"), stringsAsFactors = FALSE)
    }
    if (inc_d) {
      for (u in c("h0", "h1")) {
        dp <- .bf_bin_design_prior(s, u)
        if (dp$distribution == "point") {
          s_rows[[length(s_rows) + 1L]] <- data.frame(x = dp$proportion, height = h_spike, prior = .bf_design_prior_under_label(u), stringsAsFactors = FALSE)
        }
      }
    }
    spike_df <- if (length(s_rows) > 0L) do.call(rbind, s_rows) else data.frame(x = numeric(0), height = numeric(0), prior = character(0), stringsAsFactors = FALSE)
    x_label <- "Proportion"
  } else {
    vals <- numeric(0)
    if (inc_a) {
      vals <- c(vals, s$nullValue)
      if (s$isZTest && s$analysisPriorDistribution == "point") {
        vals <- c(vals, .bf_z_pm(s))
      } else if (s$isZTest && s$analysisPriorDistribution == "normal") {
        vals <- c(vals, .bf_z_pm(s) + c(-2.5, 2.5) * .bf_z_psd(s))
      } else if (s$isZTest) {
        vals <- c(vals, s$nullValue + c(-2.5, 2.5) * sqrt(3) * .bf_moment_spread(s))
      } else {
        df_t <- .bf_t_df(s)
        sp <- if (df_t > 2) s$tPriorScale * sqrt(df_t / (df_t - 2)) else s$tPriorScale * 1.5
        vals <- c(vals, s$tPriorLocation + c(-2.5, 2.5) * sp)
      }
    }
    if (inc_d) {
      for (u in c("h0", "h1")) {
        dp <- .bf_cont_design_prior(s, u)
        vals <- c(vals, if (dp$distribution == "normal") dp$mean + c(-2.5, 2.5) * dp$sd else dp$mean)
      }
    }
    vals <- vals[is.finite(vals)]
    x_range <- if (length(vals) > 0L) range(vals) else c(-1, 1)
    if (x_range[1L] == x_range[2L]) x_range <- x_range + c(-0.5, 0.5)
    pad <- 0.08 * diff(x_range)
    x_range <- c(x_range[1L] - pad, x_range[2L] + pad)
    xx <- seq(x_range[1L], x_range[2L], length.out = pts)

    add_one_sided <- function(dens_vec, d_cut, tail_p, cutoff, gt, lbl) {
      norm_v <- max(tail_p, 1e-12)
      d_at <- d_cut / norm_v
      .bf_prior_density_rows(
        xx, dens_vec / norm_v, lbl,
        lower = if (gt) cutoff else -Inf, upper = if (gt) Inf else cutoff,
        lower_d = if (gt) d_at else NULL, upper_d = if (gt) NULL else d_at
      )
    }

    d_rows <- list()
    if (inc_a) {
      nv <- s$nullValue
      if (s$isZTest) {
        if (s$analysisPriorDistribution == "normal") {
          pm <- .bf_z_pm(s); psd <- .bf_z_psd(s)
          raw_d <- stats::dnorm(xx, pm, psd); d_cut <- stats::dnorm(nv, pm, psd)
          if (isTRUE(s$isDirectionalZTest)) {
            h1_gt <- identical(s$alternative, "greater")
            for (u in c("h1", "h0")) {
              gt <- if (u == "h1") h1_gt else !h1_gt
              tp <- if (gt) stats::pnorm(nv, pm, psd, lower.tail = FALSE) else stats::pnorm(nv, pm, psd)
              d_rows[[length(d_rows) + 1L]] <- add_one_sided(raw_d, d_cut, tp, nv, gt, .bf_analysis_prior_plot_label(u))
            }
          } else if (s$alternative != "two.sided") {
            gt <- identical(s$alternative, "greater")
            tp <- if (gt) stats::pnorm(nv, pm, psd, lower.tail = FALSE) else stats::pnorm(nv, pm, psd)
            d_rows[[length(d_rows) + 1L]] <- add_one_sided(raw_d, d_cut, tp, nv, gt, .bf_analysis_prior_plot_label("h1"))
          } else {
            d_rows[[length(d_rows) + 1L]] <- .bf_prior_density_rows(xx, raw_d, .bf_analysis_prior_plot_label("h1"))
          }
        } else if (s$analysisPriorDistribution %in% c("normalMomentMode", "normalMomentSpread")) {
          sp <- .bf_moment_spread(s)
          raw_d <- ((xx - nv)^2 / sp^2) * stats::dnorm(xx, mean = nv, sd = sp)
          if (s$alternative == "two.sided") {
            d_rows[[length(d_rows) + 1L]] <- .bf_prior_density_rows(xx, raw_d, .bf_analysis_prior_plot_label("h1"))
          } else {
            gt <- identical(s$alternative, "greater")
            d_rows[[length(d_rows) + 1L]] <- .bf_prior_density_rows(
              xx, 2 * raw_d, .bf_analysis_prior_plot_label("h1"),
              lower = if (gt) nv else -Inf, upper = if (gt) Inf else nv
            )
          }
        }
      } else {
        # t-test Cauchy / Student-t prior
        loc <- s$tPriorLocation; sc <- s$tPriorScale; df_t <- .bf_t_df(s)
        raw_d <- stats::dt((xx - loc) / sc, df = df_t) / sc
        if (s$alternative == "two.sided") {
          d_rows[[length(d_rows) + 1L]] <- .bf_prior_density_rows(xx, raw_d, .bf_analysis_prior_plot_label("h1"))
        } else {
          gt <- identical(s$alternative, "greater")
          tp <- if (gt) 1 - stats::pt((nv - loc) / sc, df = df_t) else stats::pt((nv - loc) / sc, df = df_t)
          d_rows[[length(d_rows) + 1L]] <- add_one_sided(
            raw_d, stats::dt((nv - loc) / sc, df = df_t) / sc, tp, nv, gt, .bf_analysis_prior_plot_label("h1")
          )
        }
      }
    }
    if (inc_d) {
      for (u in c("h0", "h1")) {
        dp <- .bf_cont_design_prior(s, u)
        if (dp$distribution == "normal") {
          d_rows[[length(d_rows) + 1L]] <- .bf_prior_density_rows(xx, stats::dnorm(xx, dp$mean, dp$sd), .bf_design_prior_under_label(u))
        }
      }
    }
    dens_df <- if (length(d_rows) > 0L) do.call(rbind, d_rows) else data.frame(x = numeric(0), density = numeric(0), prior = character(0), stringsAsFactors = FALSE)
    h_spike <- if (nrow(dens_df) > 0L && any(is.finite(dens_df$density)) && max(dens_df$density, na.rm = TRUE) > 0) 1.15 * max(dens_df$density, na.rm = TRUE) else 1.0
    s_rows <- list()
    if (inc_a) {
      if (!isTRUE(s$isDirectionalZTest)) {
        s_rows[[length(s_rows) + 1L]] <- data.frame(x = s$nullValue, height = h_spike, prior = .bf_analysis_prior_plot_label("h0"), stringsAsFactors = FALSE)
      }
      if (s$isZTest && s$analysisPriorDistribution == "point") {
        s_rows[[length(s_rows) + 1L]] <- data.frame(x = .bf_z_pm(s), height = h_spike, prior = .bf_analysis_prior_plot_label("h1"), stringsAsFactors = FALSE)
      }
    }
    if (inc_d) {
      for (u in c("h0", "h1")) {
        dp <- .bf_cont_design_prior(s, u)
        if (dp$distribution == "point") {
          s_rows[[length(s_rows) + 1L]] <- data.frame(x = dp$mean, height = h_spike, prior = .bf_design_prior_under_label(u), stringsAsFactors = FALSE)
        }
      }
    }
    spike_df <- if (length(s_rows) > 0L) do.call(rbind, s_rows) else data.frame(x = numeric(0), height = numeric(0), prior = character(0), stringsAsFactors = FALSE)
    x_label <- "Parameter value"
  }

  merged <- inc_a && inc_d
  add_aesthetics <- function(df) {
    if (nrow(df) == 0L) {
      df$hypothesis <- character(0)
      df$priorType <- character(0)
      return(df)
    }
    pr <- as.character(df$prior)
    df$hypothesis <- ifelse(grepl("H\u2081", pr, fixed = TRUE), "H\u2081", "H\u2080")
    df$priorType <- ifelse(grepl("^Analysis", pr), "Analysis Prior", "Design Prior")
    if (!merged) {
      df$prior <- ifelse(df$hypothesis == "H\u2081", "Under H\u2081", "Under H\u2080")
    }
    df
  }
  dens_df <- add_aesthetics(dens_df)
  spike_df <- add_aesthetics(spike_df)

  y_vals <- c(dens_df$density, spike_df$height)
  y_vals <- y_vals[is.finite(y_vals)]
  y_max <- if (length(y_vals) > 0L && max(y_vals) > 0) max(y_vals) * 1.08 else 1.0
  leg_title <- if (identical(prior_set, "analysis")) "Analysis Prior" else if (identical(prior_set, "design")) "Design Prior" else "Prior"

  list(
    density_df   = dens_df,
    spike_df     = spike_df,
    x_label      = x_label,
    x_range      = x_range,
    y_range      = c(0.0, y_max),
    merged       = merged,
    legend_title = leg_title
  )
}

.bf_emit_prior_plots <- function(report, s, opts, id_prefix) {
  psets <- character(0)
  if (isTRUE(opts$design_prior_distribution_figure)) psets <- c(psets, "design")
  if (isTRUE(opts$analysis_prior_distribution_figure)) psets <- c(psets, "analysis")
  if (length(psets) == 0L) return(invisible(NULL))

  dims <- .pwr_plot_dims(opts$plot_width, opts$plot_height, 520L, 350L)

  specs <- if (isTRUE(opts$combine_design_analysis_prior_figures)) {
    ttl <- if (length(psets) == 2L) "Design and Analysis Priors" else if (psets == "analysis") "Analysis Prior" else "Design Prior"
    list(list(id = paste0(id_prefix, "_prior_merged"), title = ttl, pset = psets))
  } else {
    lapply(psets, function(ps) {
      list(
        id    = paste0(id_prefix, "_prior_", ps),
        title = if (ps == "design") "Design Prior" else "Analysis Prior",
        pset  = ps
      )
    })
  }

  for (sp in specs) {
    pdata <- tryCatch(.bf_build_prior_plot_data(s, sp$pset, curve_points = opts$curve_points), error = function(e) e)
    if (inherits(pdata, "error")) {
      report$callout(paste0(sp$id, "_error"), .pwr_clean_error(pdata), level = "warning", title = sp$title)
    } else if (nrow(pdata$density_df) > 0L || nrow(pdata$spike_df) > 0L) {
      spec <- .bfd_plot_prior(
        density_df   = pdata$density_df,
        spike_df     = pdata$spike_df,
        x_label      = pdata$x_label,
        x_range      = pdata$x_range,
        y_range      = pdata$y_range,
        merged       = pdata$merged,
        legend_title = pdata$legend_title,
        legend_pos   = opts$legend_position,
        palette      = opts$color_palette,
        width        = dims$width,
        height       = dims$height
      )
      report$plot(sp$id, sp$title, spec, width = dims$width, height = dims$height)
    }
  }
}

.bf_emit_evidence_plot <- function(report, df, id_base, base_title,
                                    x_field, x_label, y_label,
                                    log_x, show_points, x_domain = NULL,
                                    s, opts, show_targets = FALSE) {
  dims <- .pwr_plot_dims(opts$plot_width, opts$plot_height, 520L, 350L)
  if (isTRUE(opts$combine_h1_h0_figures)) {
    tlines <- if (isTRUE(show_targets)) c(.bf_target_power(s, "h1"), .bf_target_power(s, "h0")) else numeric(0)
    spec <- .bfd_plot_evidence_curve(
      df, x_field = x_field, x_label = x_label, y_label = y_label,
      log_x = isTRUE(log_x), target_lines = tlines, show_points = isTRUE(show_points),
      x_domain = x_domain, legend_pos = opts$legend_position, palette = opts$color_palette,
      width = dims$width, height = dims$height
    )
    report$plot(id_base, base_title, spec, width = dims$width, height = dims$height)
  } else {
    for (u in c("h1", "h0")) {
      sub_df <- df[df$under == .bf_under_label(u), , drop = FALSE]
      if (nrow(sub_df) == 0L) next
      tlines <- if (isTRUE(show_targets)) .bf_target_power(s, u) else numeric(0)
      spec <- .bfd_plot_evidence_curve(
        sub_df, x_field = x_field, x_label = x_label, y_label = y_label,
        log_x = isTRUE(log_x), target_lines = tlines, show_points = isTRUE(show_points),
        x_domain = x_domain, legend_pos = opts$legend_position, palette = opts$color_palette,
        width = dims$width, height = dims$height
      )
      report$plot(
        paste0(id_base, "_", u),
        sprintf("%s: %s", base_title, .bf_design_prior_under_label(u)),
        spec, width = dims$width, height = dims$height
      )
    }
  }
}

# ── Observed Data Analysis (Summary Stats + D11 Dataset Columns) ──────────────

.bf_observed_ready <- function(opts, s) {
  if (identical(opts$observed_data_analysis_input, "columns")) {
    if (s$isBinomial) return(!is.null(jaspNg::jasp_cell_str(opts$observed_proportion_variable)))
    if (s$isIndependentSamples) {
      return(!is.null(jaspNg::jasp_cell_str(opts$observed_dependent_variable)) &&
               !is.null(jaspNg::jasp_cell_str(opts$observed_grouping_variable)))
    }
    if (s$testType == "paired") {
      return(length(opts$observed_variable_pairs) > 0L)
    }
    return(!is.null(jaspNg::jasp_cell_str(opts$observed_variable)))
  }

  if (s$isBinomial) return((opts$observed_successes > 0L) || (opts$observed_failures > 0L))
  if (s$isGeneralZ) return(opts$observed_standard_error > 0)
  if (s$isIndependentSamples) {
    return((opts$observed_sample_size_group_1 > 0L) || (opts$observed_sample_size_group_2 > 0L))
  }
  opts$observed_sample_size > 0L
}

.bf_observed_uses_std <- function(s) isTRUE(s$isTTest) || isTRUE(s$isStandardizedZ)

.bf_observed_summary_from_options <- function(opts, s) {
  if (s$isBinomial) {
    succ <- as.integer(opts$observed_successes)
    fail <- as.integer(opts$observed_failures)
    trials <- succ + fail
    if (trials < 1L) stop("Total number of successes and failures must be at least 1.")
    return(list(successes = succ, trials = trials, proportion = succ / trials))
  }
  if (s$isGeneralZ) {
    est <- as.numeric(opts$observed_effect_size)
    se <- as.numeric(opts$observed_standard_error)
    if (!is.finite(se) || se <= 0) stop("SE must be positive.")
    return(list(estimate = est, standardError = se, testStatistic = (est - s$nullValue) / se))
  }

  use_std <- .bf_observed_uses_std(s)
  itype <- opts$observed_input_type

  if (s$isIndependentSamples) {
    n1 <- as.integer(opts$observed_sample_size_group_1)
    n2 <- as.integer(opts$observed_sample_size_group_2)
    min_n <- if (use_std) 2L else 1L
    if (n1 < min_n || n2 < min_n) stop(sprintf("Sample sizes must be at least %d.", min_n))
    if (use_std) {
      if (itype == "meansAndSDs") {
        sd1 <- opts$observed_sd_1; sd2 <- opts$observed_sd_2
        if (sd1 <= 0 || sd2 <= 0) stop("SD 1 and SD 2 must be positive.")
        sp <- sqrt(((n1 - 1) * sd1^2 + (n2 - 1) * sd2^2) / (n1 + n2 - 2))
        se <- sqrt(1 / n1 + 1 / n2)
        est <- (opts$observed_mean_1 - opts$observed_mean_2) / sp
        t_val <- (est - s$nullValue) / se
        return(list(n1 = n1, n2 = n2, pooledSd = sp, estimate = est, standardError = se, testStatistic = t_val))
      }
      se <- sqrt(1 / n1 + 1 / n2)
      if (itype == "cohensD") {
        est <- opts$observed_cohens_d; t_val <- (est - s$nullValue) / se
      } else {
        t_val <- opts$observed_t; est <- s$nullValue + t_val * se
      }
      return(list(n1 = n1, n2 = n2, estimate = est, standardError = se, testStatistic = t_val))
    }
    se <- s$knownStandardDeviation * sqrt(1 / n1 + 1 / n2)
    est <- opts$observed_mean_1 - opts$observed_mean_2
    return(list(n1 = n1, n2 = n2, estimate = est, standardError = se, testStatistic = (est - s$nullValue) / se))
  }

  # Paired or One-Sample
  n <- as.integer(opts$observed_sample_size)
  min_n <- if (use_std) 2L else 1L
  if (n < min_n) stop(sprintf("Sample size must be at least %d.", min_n))
  if (use_std) {
    if (s$testType == "paired" && itype == "meanDiffAndSD") {
      sdd <- opts$observed_sd_difference
      if (sdd <= 0) stop("SD difference must be positive.")
      se <- 1 / sqrt(n); est <- opts$observed_mean_difference / sdd
      return(list(n = n, sdDifference = sdd, estimate = est, standardError = se, testStatistic = (est - s$nullValue) / se))
    }
    if (s$testType != "paired" && itype == "meanAndSD") {
      sdv <- opts$observed_sd
      if (sdv <= 0) stop("SD must be positive.")
      se <- 1 / sqrt(n); est <- opts$observed_mean / sdv
      return(list(n = n, sd = sdv, estimate = est, standardError = se, testStatistic = (est - s$nullValue) / se))
    }
    se <- 1 / sqrt(n)
    if (itype == "cohensD") {
      est <- opts$observed_cohens_d; t_val <- (est - s$nullValue) / se
    } else {
      t_val <- opts$observed_t; est <- s$nullValue + t_val * se
    }
    return(list(n = n, estimate = est, standardError = se, testStatistic = t_val))
  }
  se <- s$knownStandardDeviation / sqrt(n)
  est <- if (s$testType == "paired") opts$observed_mean_difference else opts$observed_mean
  list(n = n, estimate = est, standardError = se, testStatistic = (est - s$nullValue) / se)
}

.bf_observed_summary_from_data <- function(data, opts, s) {
  if (is.null(data)) stop("No dataset is available for column input.")

  if (s$isBinomial) {
    col <- as.character(opts$observed_proportion_variable)[1L]
    if (!(col %in% data$columns)) stop("Selected proportion variable was not found in the dataset.")
    sub <- data$select(col)
    df <- sub$to_data_frame()
    vals <- df[[col]]
    vals <- vals[!is.na(vals)]
    if (length(vals) < 1L) stop("Selected variable contains no observed values.")
    target_val <- as.character(opts$observed_success_value)[1L]
    succ <- as.integer(sum(as.character(vals) == target_val))
    trials <- as.integer(length(vals))
    lbl <- sub$display_name(col)
    return(list(
      variable = lbl, successes = succ, trials = trials, proportion = succ / trials,
      summary_type = "binomial"
    ))
  }

  if (s$isIndependentSamples) {
    dv <- jaspNg::jasp_cell_str(opts$observed_dependent_variable) %||% ""
    gv <- jaspNg::jasp_cell_str(opts$observed_grouping_variable) %||% ""
    if (!(dv %in% data$columns) || !(gv %in% data$columns)) {
      stop("Selected variables were not found in the dataset.")
    }
    sub <- data$select(c(dv, gv))
    df <- sub$to_data_frame()
    y_raw <- jaspNg::jasp_coerce_numeric(df[[dv]], label = sub$display_name(dv), allow_na = TRUE, allow_inf = FALSE)
    g_raw <- df[[gv]]
    ok <- is.finite(y_raw) & !is.na(g_raw)
    y <- y_raw[ok]
    g_sub <- g_raw[ok]
    # ALWAYS preserve factor level order via jaspNg::jasp_factor_levels()!
    lvls <- jaspNg::jasp_factor_levels(g_raw)
    lvls <- lvls[lvls %in% unique(as.character(g_sub))]
    if (length(lvls) != 2L) stop("The grouping variable must contain exactly two observed groups.")
    g_chr <- as.character(g_sub)
    y1 <- y[g_chr == lvls[1L]]
    y2 <- y[g_chr == lvls[2L]]
    n1 <- length(y1); n2 <- length(y2)
    m1 <- mean(y1); m2 <- mean(y2)
    s1 <- if (n1 > 1L) stats::sd(y1) else NA_real_
    s2 <- if (n2 > 1L) stats::sd(y2) else NA_real_
    if (.bf_observed_uses_std(s)) {
      if (n1 < 2L || n2 < 2L) stop("Each group must contain at least 2 observations.")
      sp <- sqrt(((n1 - 1) * s1^2 + (n2 - 1) * s2^2) / (n1 + n2 - 2))
      if (!is.finite(sp) || sp <= 0) stop("Pooled SD must be positive.")
      se <- sqrt(1 / n1 + 1 / n2)
      est <- (m1 - m2) / sp
      stat <- (est - s$nullValue) / se
    } else {
      if (n1 < 1L || n2 < 1L) stop("Each group must contain at least 1 observation.")
      sp <- NA_real_
      se <- s$knownStandardDeviation * sqrt(1 / n1 + 1 / n2)
      est <- m1 - m2
      stat <- (est - s$nullValue) / se
    }
    return(list(
      variable = paste(sub$display_name(dv), "by", sub$display_name(gv)),
      group1 = lvls[1L], group2 = lvls[2L],
      n1 = n1, n2 = n2, mean1 = m1, mean2 = m2, sd1 = s1, sd2 = s2,
      pooledSd = sp, estimate = est, standardError = se, testStatistic = stat,
      summary_type = "independent"
    ))
  }

  if (s$testType == "paired") {
    pair <- opts$observed_variable_pairs[[1L]]
    c1 <- jaspNg::jasp_cell_str(pair[[1L]]) %||% ""
    c2 <- jaspNg::jasp_cell_str(pair[[2L]]) %||% ""
    if (identical(c1, c2)) stop("Variable pair must contain two different variables.")
    if (!(c1 %in% data$columns) || !(c2 %in% data$columns)) stop("Paired variables were not found in the dataset.")
    sub <- data$select(c(c1, c2))
    df <- sub$to_data_frame()
    v1 <- jaspNg::jasp_coerce_numeric(df[[c1]], label = sub$display_name(c1), allow_na = TRUE, allow_inf = FALSE)
    v2 <- jaspNg::jasp_coerce_numeric(df[[c2]], label = sub$display_name(c2), allow_na = TRUE, allow_inf = FALSE)
    ok <- is.finite(v1) & is.finite(v2)
    diff_v <- v1[ok] - v2[ok]
    n <- length(diff_v)
    md <- mean(diff_v)
    sdd <- if (n > 1L) stats::sd(diff_v) else NA_real_
    if (.bf_observed_uses_std(s)) {
      if (n < 2L) stop("At least 2 complete pairs are required.")
      if (!is.finite(sdd) || sdd <= 0) stop("SD of paired differences must be positive.")
      se <- 1 / sqrt(n); est <- md / sdd; stat <- (est - s$nullValue) / se
    } else {
      if (n < 1L) stop("At least 1 complete pair is required.")
      se <- s$knownStandardDeviation / sqrt(n); est <- md; stat <- (est - s$nullValue) / se
    }
    return(list(
      variable = paste(sub$display_name(c1), "-", sub$display_name(c2)),
      n = n, meanDifference = md, sdDifference = sdd,
      estimate = est, standardError = se, testStatistic = stat,
      summary_type = "paired"
    ))
  }

  # One-sample / General Z
  col <- jaspNg::jasp_cell_str(opts$observed_variable) %||% ""
  if (!(col %in% data$columns)) stop("Selected variable was not found in the dataset.")
  sub <- data$select(col)
  df <- sub$to_data_frame()
  vals <- jaspNg::jasp_coerce_numeric(df[[col]], label = sub$display_name(col), allow_na = TRUE, allow_inf = FALSE)
  vals <- vals[is.finite(vals)]
  n <- length(vals)
  m <- mean(vals)
  sdv <- if (n > 1L) stats::sd(vals) else NA_real_
  if (s$isGeneralZ) {
    if (n < 2L || !is.finite(sdv) || sdv <= 0) stop("At least 2 observations with positive SD are required.")
    se <- sdv / sqrt(n); est <- m; stat <- (m - s$nullValue) / se
  } else if (.bf_observed_uses_std(s)) {
    if (n < 2L || !is.finite(sdv) || sdv <= 0) stop("At least 2 observations with positive SD are required.")
    se <- 1 / sqrt(n); est <- m / sdv; stat <- (est - s$nullValue) / se
  } else {
    if (n < 1L) stop("At least 1 observation is required.")
    se <- s$knownStandardDeviation / sqrt(n); est <- m; stat <- (est - s$nullValue) / se
  }
  list(
    variable = sub$display_name(col),
    n = n, mean = m, sd = sdv, estimate = est, standardError = se, testStatistic = stat,
    summary_type = "one_sample"
  )
}

.bf_compute_observed_bf <- function(s, summary) {
  jaspNg::jasp_with_sandbox_guards({
    log_bf01 <- if (s$isBinomial) {
      bfpwr::binbf01(
        x = summary$successes, n = summary$trials, p0 = s$nullProportion,
        type = s$binomialTestType, a = s$analysisPriorSuccesses, b = s$analysisPriorFailures, log = TRUE
      )
    } else if (s$isTTest) {
      args <- list(
        t = summary$testStatistic, plocation = .bf_t_loc_rel(s), pscale = s$tPriorScale,
        pdf = .bf_t_df(s), type = s$testType, alternative = s$alternative, log = TRUE
      )
      if (s$isIndependentSamples) {
        args$n1 <- summary$n1; args$n2 <- summary$n2
      } else {
        args$n <- summary$n
      }
      do.call(bfpwr::tbf01, args)
    } else {
      est <- summary$estimate
      se <- summary$standardError
      if (isTRUE(s$isDirectionalZTest)) {
        null_v <- s$nullValue; pm_v <- .bf_z_pm(s)
        if (identical(s$alternative, "less")) {
          est <- 2 * null_v - est; pm_v <- 2 * null_v - pm_v
        }
        bfpwr::dirbf01(estimate = est, se = se, null = null_v, pm = pm_v, psd = .bf_z_psd(s), log = TRUE)
      } else if (s$analysisPriorDistribution %in% c("point", "normal")) {
        bfpwr::bf01(estimate = est, se = se, null = s$nullValue, pm = .bf_z_pm(s),
                    psd = .bf_z_psd(s), log = TRUE, alternative = .bf_z_alt(s))
      } else {
        bfpwr::nmbf01(estimate = est, se = se, null = s$nullValue,
                      psd = .bf_moment_spread(s), log = TRUE, alternative = .bf_z_alt(s))
      }
    }
    if (length(log_bf01) != 1L || is.na(log_bf01)) stop("Observed Bayes factor could not be computed.")
    lbf01 <- as.numeric(log_bf01)
    list(
      logBf01 = lbf01,
      bf01    = jaspBayesNg::jb_recode_bf(bf_type = "BF01", log_bf10 = -lbf01),
      bf10    = jaspBayesNg::jb_recode_bf(bf_type = "BF10", log_bf10 = -lbf01)
    )
  })
}

.bf_emit_observed_analysis <- function(report, data, opts, s, id_prefix, sequential = FALSE) {
  if (!.bf_observed_ready(opts, s)) return(invisible(NULL))

  is_col_mode <- identical(opts$observed_data_analysis_input, "columns")
  summary <- tryCatch(
    if (is_col_mode) .bf_observed_summary_from_data(data, opts, s) else .bf_observed_summary_from_options(opts, s),
    error = function(e) e
  )
  if (inherits(summary, "error")) {
    report$callout(paste0(id_prefix, "_observed_error"),
                   paste("Unable to summarize observed data:", .pwr_clean_error(summary)),
                   level = "warning", title = "Observed Data Analysis")
    return(invisible(NULL))
  }

  bf <- tryCatch(.bf_compute_observed_bf(s, summary), error = function(e) e)
  if (inherits(bf, "error")) {
    report$callout(paste0(id_prefix, "_observed_bf_error"),
                   paste("Unable to compute observed Bayes factor:", .pwr_clean_error(bf)),
                   level = "warning", title = "Observed Data Analysis")
    return(invisible(NULL))
  }

  decision <- if (-bf$logBf01 >= log(s$conclusiveEvidenceThresholdH1)) {
    if (isTRUE(sequential)) "Stop for H\u2081" else "BF supports H\u2081"
  } else if (bf$logBf01 >= log(s$conclusiveEvidenceThresholdH0)) {
    if (isTRUE(sequential)) "Stop for H\u2080" else "BF supports H\u2080"
  } else {
    if (isTRUE(sequential)) "Continue" else "Inconclusive"
  }

  stat_lbl <- if (s$isBinomial) "x" else if (s$isTTest) "t" else "z"
  stat_type <- if (s$isBinomial) "int" else "number"
  stat_val <- if (s$isBinomial) summary$successes else summary$testStatistic
  dec_key <- if (isTRUE(sequential)) "stoppingAction" else "evidence"
  dec_lbl <- if (isTRUE(sequential)) "Stopping Action" else "Evidence"

  fns <- character(0)
  if (s$isTTest) fns <- c(fns, "For t-tests, the estimate is the standardized mean difference on the analysis scale.")
  if (isTRUE(s$isStandardizedZ)) fns <- c(fns, "The z-test treats the standard deviation as known; the estimate is the standardized mean difference (Cohen's d).")
  if (isTRUE(sequential)) fns <- c(fns, "The stopping action is based on the observed Bayes factor and the specified evidence thresholds.")

  row <- list(test = .bf_observed_test_label(s$statisticalTest), statistic = stat_val, bf10 = bf$bf10, bf01 = bf$bf01)
  row[[dec_key]] <- decision

  report$table(
    id        = paste0(id_prefix, "_observed_result"),
    title     = "Observed Data Analysis",
    columns   = list(
      jaspNg::jasp_col("test", "Statistical Test", "string"),
      jaspNg::jasp_col("statistic", stat_lbl, stat_type),
      jaspNg::jasp_col("bf10", jaspBayesNg::jb_bf_header("BF10"), "number"),
      jaspNg::jasp_col("bf01", jaspBayesNg::jb_bf_header("BF01"), "number"),
      jaspNg::jasp_col(dec_key, dec_lbl, "string")
    ),
    rows      = list(row),
    footnotes = fns
  )

  if (is_col_mode && !is.null(summary$summary_type)) {
    sum_id <- paste0(id_prefix, "_observed_summary")
    est_lbl <- if (.bf_observed_uses_std(s)) "SMD" else "Estimate"
    if (summary$summary_type == "binomial") {
      report$table(
        sum_id, "Summary Statistics",
        columns = list(
          jaspNg::jasp_col("variable", "Variable", "string"),
          jaspNg::jasp_col("successes", "Successes", "int"),
          jaspNg::jasp_col("trials", "Trials", "int"),
          jaspNg::jasp_col("proportion", "Proportion", "number")
        ),
        rows = list(list(variable = summary$variable, successes = summary$successes,
                         trials = summary$trials, proportion = summary$proportion))
      )
    } else if (summary$summary_type == "independent") {
      report$table(
        sum_id, "Summary Statistics",
        columns = list(
          jaspNg::jasp_col("group", "Group", "string"),
          jaspNg::jasp_col("n", "N", "int"),
          jaspNg::jasp_col("mean", "Mean", "number"),
          jaspNg::jasp_col("sd", "SD", "number")
        ),
        rows = data.frame(
          group = c(summary$group1, summary$group2),
          n     = as.integer(c(summary$n1, summary$n2)),
          mean  = c(summary$mean1, summary$mean2),
          sd    = c(summary$sd1, summary$sd2),
          stringsAsFactors = FALSE
        )
      )
    } else {
      is_p <- identical(summary$summary_type, "paired")
      m_key <- if (is_p) "meanDifference" else "mean"
      s_key <- if (is_p) "sdDifference" else "sd"
      rw <- list(variable = summary$variable, n = summary$n)
      rw[[m_key]] <- summary[[m_key]]; rw[[s_key]] <- summary[[s_key]]
      rw$estimate <- summary$estimate; rw$standardError <- summary$standardError
      report$table(
        sum_id, "Summary Statistics",
        columns = list(
          jaspNg::jasp_col("variable", "Variable", "string"),
          jaspNg::jasp_col("n", "N", "int"),
          jaspNg::jasp_col(m_key, if (is_p) "Mean Difference" else "Mean", "number"),
          jaspNg::jasp_col(s_key, if (is_p) "SD Difference" else "SD", "number"),
          jaspNg::jasp_col("estimate", est_lbl, "number"),
          jaspNg::jasp_col("standardError", "SE", "number")
        ),
        rows = list(rw)
      )
    }
  }
}

.bf_fmt_report_prob <- function(x) {
  if (length(x) == 0L || !isTRUE(is.finite(x[1L]))) return("= not available")
  p <- as.numeric(x[1L])
  if (p < 0.001) return("< 0.001")
  sprintf("= %s", .pwr_fmt_num3(p))
}
