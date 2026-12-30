# Analysis 2: Classical Group Sequential Design (`GroupSequentialDesign`) powered by `gsDesign`.
# Pure 0-input (`input_mode = "none"`) with BLAKE3 CAS step caching and native VL6 plots.
# NEVER calls `plot.gsDesign()`.

# ── Settings Resolution & gsDesign Engine Helpers ─────────────────────────────

.gsd_test_type <- function(design_type) {
  switch(
    design_type,
    oneSided                     = 1L,
    twoSidedSymmetric            = 2L,
    twoSidedAsymmetricBinding    = 3L,
    twoSidedAsymmetricNonBinding = 4L,
    stop(sprintf("Unsupported designType '%s'.", design_type))
  )
}

.gsd_design_type_label <- function(design_type) {
  switch(
    design_type,
    oneSided                     = "One-sided",
    twoSidedSymmetric            = "Two-sided symmetric",
    twoSidedAsymmetricBinding    = "Two-sided asymmetric \u03B2-spending (binding futility)",
    twoSidedAsymmetricNonBinding = "Two-sided asymmetric \u03B2-spending (non-binding futility)",
    design_type
  )
}

.gsd_effect_scale_label <- function(effect_scale) {
  switch(
    effect_scale,
    canonicalDelta                   = "Canonical effect (\u03B4)",
    oneSamplePairedSmd               = "Standardized mean difference (one sample / paired)",
    independentSamplesSmd            = "Standardized mean difference (independent samples)",
    meanDifferenceOneSamplePaired    = "Mean difference (one sample / paired)",
    meanDifferenceIndependentSamples = "Mean difference (independent samples)",
    twoSampleBinary                  = "Two-sample binary endpoint",
    survivalHazardRatio              = "Survival hazard ratio",
    effect_scale
  )
}

.gsd_planning_metric_label <- function(settings) {
  if (settings$sampleSizeMode == "generic") return("Information ratio")
  if (settings$sampleSizeMode == "fixedDesign") return("Fixed design value")
  .gsd_effect_scale_label(settings$effectScale)
}

.gsd_boundary_uses_param <- function(boundary) {
  boundary %in% c("wangTsiatis", "hwangShihDeCani", "kimDeMetsPower")
}

.gsd_boundary_label <- function(boundary, test_type = 1L) {
  if (test_type %in% c(3L, 4L)) {
    return(switch(
      boundary,
      obrienFleming   = "O'Brien-Fleming spending",
      pocock          = "Pocock spending",
      hwangShihDeCani = "Hwang-Shih-DeCani",
      kimDeMetsPower  = "Kim-DeMets power",
      boundary
    ))
  }
  switch(
    boundary,
    obrienFleming   = "O'Brien-Fleming",
    pocock          = "Pocock",
    wangTsiatis     = "Wang-Tsiatis",
    hwangShihDeCani = "Hwang-Shih-DeCani",
    kimDeMetsPower  = "Kim-DeMets power",
    boundary
  )
}

.gsd_spending_fn <- function(boundary, test_type) {
  if (test_type %in% c(3L, 4L)) {
    return(switch(
      boundary,
      obrienFleming   = gsDesign::sfLDOF,
      pocock          = gsDesign::sfLDPocock,
      hwangShihDeCani = gsDesign::sfHSD,
      kimDeMetsPower  = gsDesign::sfPower,
      stop(sprintf("Unsupported boundary '%s' for asymmetric design.", boundary))
    ))
  }
  switch(
    boundary,
    obrienFleming   = "OF",
    pocock          = "Pocock",
    wangTsiatis     = "WT",
    hwangShihDeCani = gsDesign::sfHSD,
    kimDeMetsPower  = gsDesign::sfPower,
    stop(sprintf("Unsupported boundary '%s'.", boundary))
  )
}

.gsd_spending_fn_r_str <- function(boundary, test_type) {
  if (test_type %in% c(3L, 4L)) {
    return(switch(
      boundary,
      obrienFleming   = "gsDesign::sfLDOF",
      pocock          = "gsDesign::sfLDPocock",
      hwangShihDeCani = "gsDesign::sfHSD",
      kimDeMetsPower  = "gsDesign::sfPower"
    ))
  }
  switch(
    boundary,
    obrienFleming   = "\"OF\"",
    pocock          = "\"Pocock\"",
    wangTsiatis     = "\"WT\"",
    hwangShihDeCani = "gsDesign::sfHSD",
    kimDeMetsPower  = "gsDesign::sfPower"
  )
}

.gsd_parse_timing <- function(timing_mode, number_of_looks, timing_text) {
  if (identical(timing_mode, "even")) return(1)
  vals <- unlist(strsplit(as.character(timing_text), "[,;[:space:]]+"))
  vals <- vals[nzchar(vals)]
  parsed <- suppressWarnings(as.numeric(vals))
  if (length(parsed) == 0L || any(!is.finite(parsed))) {
    stop("The information fraction schedule must contain only finite numeric values.")
  }
  k <- as.integer(number_of_looks)
  if (!(length(parsed) %in% c(k - 1L, k))) {
    stop("The information fraction schedule must contain K or K - 1 values.")
  }
  if (length(parsed) == k && !isTRUE(all.equal(utils::tail(parsed, 1L), 1))) {
    stop("When K information fractions are supplied, the final value must be 1.")
  }
  if (length(parsed) == (k - 1L) && any(parsed >= 1)) {
    stop("When K - 1 information fractions are supplied, all values must be less than 1.")
  }
  if (any(parsed <= 0) || any(parsed > 1)) {
    stop("Information fractions must be greater than 0 and no larger than 1.")
  }
  if (any(diff(parsed) <= 0)) {
    stop("Information fractions must be strictly increasing.")
  }
  parsed
}

.gsd_helper_sided <- function(test_type, alpha) {
  if (test_type == 2L) list(alpha = 2 * alpha, sided = 2L) else list(alpha = alpha, sided = 1L)
}

.gsd_study_duration <- function(s) s$survivalAccrualDuration + s$survivalMinimumFollowup

.gsd_binomial_rates <- function(s) {
  if (s$binaryInputMode == "eventRates") {
    p1 <- s$binaryEventRateGroup1
    p2 <- s$binaryEventRateGroup2
    if (!is.finite(p1) || p1 <= 0 || p1 >= 1) stop("The group 1 event probability must be in (0, 1).")
    if (!is.finite(p2) || p2 <= 0 || p2 >= 1) stop("The group 2 event probability must be in (0, 1).")
    return(list(p1 = p1, p2 = p2))
  }
  p1 <- s$binaryBaselineEventRate
  if (!is.finite(p1) || p1 <= 0 || p1 >= 1) stop("The baseline event probability must be in (0, 1).")
  eff <- s$binaryAlternativeEffect
  if (!is.finite(eff)) stop("The alternative binary effect must be finite.")
  if (s$binaryEffectScale %in% c("riskRatio", "oddsRatio") && eff <= 0) {
    stop("Alternative risk ratios and odds ratios must be greater than 0.")
  }
  p2 <- switch(
    s$binaryEffectScale,
    riskDifference = p1 - eff,
    riskRatio      = p1 / eff,
    oddsRatio      = {
      o2 <- (p1 / (1 - p1)) / eff
      o2 / (1 + o2)
    }
  )
  if (!is.finite(p2) || p2 <= 0 || p2 >= 1) {
    stop("The baseline event probability and alternative binary effect imply a group 2 event probability outside (0, 1).")
  }
  list(p1 = p1, p2 = p2)
}

.gsd_normal_fixed_args <- function(s) {
  h <- .gsd_helper_sided(s$testType, s$alpha)
  list(
    delta1 = if (s$effectScale == "independentSamplesSmd") s$effectSize else s$naturalEffectSize,
    sd     = if (s$effectScale == "independentSamplesSmd") 1 else s$effectStandardDeviation,
    alpha  = h$alpha,
    beta   = 1 - s$power,
    ratio  = s$sampleSizeAllocationRatio,
    sided  = h$sided
  )
}

.gsd_binomial_fixed_args <- function(s) {
  h <- .gsd_helper_sided(s$testType, s$alpha)
  rates <- .gsd_binomial_rates(s)
  list(
    p1     = rates$p1,
    p2     = rates$p2,
    alpha  = h$alpha,
    beta   = 1 - s$power,
    delta0 = switch(
      s$binaryEffectScale,
      riskDifference = s$binaryNullRiskDifference,
      riskRatio      = log(s$binaryNullRiskRatio),
      oddsRatio      = log(s$binaryNullOddsRatio)
    ),
    ratio  = s$sampleSizeAllocationRatio,
    sided  = h$sided,
    scale  = switch(
      s$binaryEffectScale,
      riskDifference = "Difference",
      riskRatio      = "RR",
      oddsRatio      = "OR"
    )
  )
}

.gsd_nevents_args <- function(s) {
  h <- .gsd_helper_sided(s$testType, s$alpha)
  list(
    hr    = s$hazardRatio,
    alpha = h$alpha,
    beta  = 1 - s$power,
    ratio = s$sampleSizeAllocationRatio,
    sided = h$sided,
    hr0   = s$nullHazardRatio
  )
}

.gsd_nsurvival_args <- function(s) {
  h <- .gsd_helper_sided(s$testType, s$alpha)
  list(
    lambda1 = s$survivalControlHazard,
    lambda2 = s$survivalControlHazard * s$hazardRatio,
    Ts      = .gsd_study_duration(s),
    Tr      = s$survivalAccrualDuration,
    eta     = s$survivalDropoutHazard,
    ratio   = s$sampleSizeAllocationRatio,
    alpha   = h$alpha,
    beta    = 1 - s$power,
    sided   = h$sided,
    approx  = FALSE,
    type    = "rr",
    entry   = s$survivalEntry,
    gamma   = if (s$survivalEntry == "expo") s$survivalEntryGamma else NA_real_
  )
}

.gsd_uses_gs_surv <- function(s) {
  identical(s$sampleSizeMode, "effectSize") &&
    identical(s$effectScale, "survivalHazardRatio") &&
    identical(s$survivalInformationMethod, "gsSurv")
}

.gsd_uses_gsdesign_surv <- function(s) {
  identical(s$sampleSizeMode, "effectSize") &&
    identical(s$effectScale, "survivalHazardRatio") &&
    !.gsd_uses_gs_surv(s)
}

.gsd_design_args <- function(s) {
  args <- list(
    k         = as.integer(s$numberOfLooks),
    test.type = as.integer(s$testType),
    alpha     = s$alpha,
    beta      = 1 - s$power,
    delta     = s$delta,
    n.fix     = s$nFix,
    timing    = s$timing_vec,
    r         = as.integer(s$gridPoints),
    sfu       = .gsd_spending_fn(s$upperBoundary, s$testType)
  )
  if (.gsd_boundary_uses_param(s$upperBoundary)) {
    args$sfupar <- s$upperBoundaryParameter
  }
  if (.gsd_uses_gsdesign_surv(s)) {
    args$endpoint <- "TTE"
    args$delta1   <- log(s$hazardRatio)
    args$delta0   <- log(s$nullHazardRatio)
    if (!is.null(s$nFixSurv)) args$nFixSurv <- s$nFixSurv
  }
  if (s$testType %in% c(3L, 4L)) {
    args$sfl <- .gsd_spending_fn(s$lowerBoundary, s$testType)
    if (.gsd_boundary_uses_param(s$lowerBoundary)) {
      args$sflpar <- s$lowerBoundaryParameter
    }
  }
  args
}

.gsd_gssurv_args <- function(s) {
  h <- .gsd_helper_sided(s$testType, s$alpha)
  args <- list(
    k         = as.integer(s$numberOfLooks),
    test.type = as.integer(s$testType),
    alpha     = h$alpha,
    sided     = h$sided,
    beta      = 1 - s$power,
    timing    = s$timing_vec,
    sfu       = .gsd_spending_fn(s$upperBoundary, s$testType),
    lambdaC   = s$survivalControlHazard,
    hr        = s$hazardRatio,
    hr0       = s$nullHazardRatio,
    eta       = s$survivalDropoutHazard,
    gamma     = s$survivalAccrualRate,
    R         = s$survivalAccrualDuration,
    T         = .gsd_study_duration(s),
    minfup    = s$survivalMinimumFollowup,
    ratio     = s$sampleSizeAllocationRatio,
    method    = s$survivalGsSurvMethod
  )
  if (.gsd_boundary_uses_param(s$upperBoundary)) {
    args$sfupar <- s$upperBoundaryParameter
  }
  if (s$testType %in% c(3L, 4L)) {
    args$sfl <- .gsd_spending_fn(s$lowerBoundary, s$testType)
    if (.gsd_boundary_uses_param(s$lowerBoundary)) {
      args$sflpar <- s$lowerBoundaryParameter
    }
  }
  args
}

.gsd_vec_or_na <- function(x, n) {
  if (is.null(x)) return(rep(NA_real_, n))
  as.numeric(x)
}

.gsd_expected_n <- function(design, theta) {
  idx <- which(vapply(design$theta, function(x) isTRUE(all.equal(x, theta)), logical(1L)))
  if (length(idx) == 0L) return(NA_real_)
  as.numeric(design$en[idx[1L]])
}

.gsd_mat_row_sums <- function(x) {
  if (is.null(x)) return(numeric(0))
  rowSums(as.matrix(x))
}

# ── Cached Compute Step ───────────────────────────────────────────────────────

gsd_compute_step <- jaspNg::jasp_step(cache = "auto") %jasp% function(params) {
  .pwr_with_null_device({
    s <- params
    s$testType <- .gsd_test_type(s$designType)
    if (!is.finite(s$alpha) || s$alpha <= 0 || s$alpha >= 1) stop("\u03B1 must be in (0, 1).")
    if (!is.finite(s$power) || s$power <= 0 || s$power >= 1) stop("Power must be in (0, 1).")
    if (s$testType == 2L && 2 * s$alpha >= 1) stop("2\u03B1 must be less than 1 for symmetric two-sided designs.")

    s$timing_vec <- .gsd_parse_timing(s$timingMode, s$numberOfLooks, s$timing)
    s$nFixSurv <- NULL
    s$usesGsSurv <- FALSE

    if (s$sampleSizeMode == "generic") {
      s$delta <- 0
      s$nFix  <- 1
    } else if (s$sampleSizeMode == "fixedDesign") {
      s$delta <- 0
      s$nFix  <- as.numeric(s$fixedSampleSize)
    } else {
      # effectSize mode
      es <- s$effectScale
      if (es %in% c("independentSamplesSmd", "meanDifferenceIndependentSamples")) {
        s$delta <- 0
        s$nFix  <- as.numeric(do.call(gsDesign::nNormal, .gsd_normal_fixed_args(s)))
      } else if (es == "twoSampleBinary") {
        s$delta <- 0
        s$nFix  <- as.numeric(do.call(gsDesign::nBinomial, .gsd_binomial_fixed_args(s)))
      } else if (es == "survivalHazardRatio") {
        s$delta <- 0
        if (isTRUE(all.equal(s$hazardRatio, s$nullHazardRatio))) {
          stop("The alternative hazard ratio must differ from the null hazard ratio.")
        }
        if (s$survivalInformationMethod == "gsSurv") {
          s$nFix <- 1
          s$usesGsSurv <- TRUE
        } else if (s$survivalInformationMethod == "nSurvival") {
          if (!isTRUE(all.equal(s$nullHazardRatio, 1))) {
            stop("The subjects + events survival calculation supports only a null hazard ratio of 1.")
          }
          fixed <- do.call(gsDesign::nSurvival, .gsd_nsurvival_args(s))
          if (!is.finite(fixed$nEvents) || !is.finite(fixed$n)) {
            stop("The subjects + events survival calculation returned no finite sample size.")
          }
          s$nFix     <- as.numeric(fixed$nEvents)
          s$nFixSurv <- as.numeric(fixed$n)
        } else {
          s$nFix <- as.numeric(do.call(gsDesign::nEvents, .gsd_nevents_args(s)))
        }
      } else if (es == "meanDifferenceOneSamplePaired") {
        s$delta <- s$naturalEffectSize / s$effectStandardDeviation
        s$nFix  <- 1
      } else {
        s$delta <- s$effectSize
        s$nFix  <- 1
      }
    }

    design <- if (isTRUE(s$usesGsSurv)) {
      do.call(gsDesign::gsSurv, .gsd_gssurv_args(s))
    } else {
      do.call(gsDesign::gsDesign, .gsd_design_args(s))
    }

    # Optional fixed survival benchmark for gsSurv planning details
    fixed_surv_n <- NA_real_
    fixed_surv_t <- NA_real_
    if (inherits(design, "gsSurv")) {
      h <- .gsd_helper_sided(s$testType, s$alpha)
      f_surv <- try(gsDesign::nSurv(
        lambdaC = s$survivalControlHazard,
        hr      = s$hazardRatio,
        hr0     = s$nullHazardRatio,
        eta     = s$survivalDropoutHazard,
        gamma   = s$survivalAccrualRate,
        R       = s$survivalAccrualDuration,
        T       = .gsd_study_duration(s),
        minfup  = s$survivalMinimumFollowup,
        ratio   = s$sampleSizeAllocationRatio,
        alpha   = h$alpha,
        beta    = 1 - s$power,
        sided   = h$sided,
        method  = s$survivalGsSurvMethod
      ), silent = TRUE)
      if (!inherits(f_surv, "try-error")) {
        if (!is.null(f_surv$n) && is.finite(f_surv$n[1L])) fixed_surv_n <- as.numeric(f_surv$n[1L])
        if (!is.null(f_surv$T) && is.finite(f_surv$T[1L])) fixed_surv_t <- as.numeric(f_surv$T[1L])
      }
    }

    # Extract plain serializable summary from gsDesign / gsSurv object (avoid env/function bloat in CAS)
    k <- as.integer(design$k)
    upper_bound <- .gsd_vec_or_na(design$upper$bound, k)
    lower_bound <- if (!is.null(design$lower) && !is.null(design$lower$bound)) {
      .gsd_vec_or_na(design$lower$bound, k)
    } else {
      rep(NA_real_, k)
    }
    upper_prob <- as.matrix(design$upper$prob)
    lower_prob <- if (!is.null(design$lower) && !is.null(design$lower$prob)) {
      as.matrix(design$lower$prob)
    } else {
      NULL
    }
    falseposnb <- .gsd_vec_or_na(design$falseposnb, k)

    theta <- as.numeric(design$theta)
    i_h0 <- which(vapply(theta, function(x) isTRUE(all.equal(x, 0)), logical(1L)))
    i_h1 <- which(vapply(theta, function(x) isTRUE(all.equal(x, design$delta)), logical(1L)))
    h0_idx <- if (length(i_h0) > 0L) i_h0[1L] else 1L
    h1_idx <- if (length(i_h1) > 0L) i_h1[1L] else min(2L, ncol(upper_prob))

    is_gssurv <- inherits(design, "gsSurv")
    surv_subjects_by_look <- if (is_gssurv) {
      .gsd_mat_row_sums(design$eNC) + .gsd_mat_row_sums(design$eNE)
    } else {
      numeric(0)
    }
    surv_events_by_look <- if (is_gssurv) {
      .gsd_mat_row_sums(design$eDC) + .gsd_mat_row_sums(design$eDE)
    } else {
      numeric(0)
    }
    surv_T_by_look <- if (is_gssurv && !is.null(design$T)) .gsd_vec_or_na(design$T, k) else numeric(0)

    list(
      settings             = s,
      k                    = k,
      test_type            = s$testType,
      delta                = as.numeric(design$delta),
      n_fix                = as.numeric(design$n.fix),
      n_I                  = as.numeric(design$n.I),
      timing               = as.numeric(design$timing),
      en_h0                = .gsd_expected_n(design, 0),
      en_h1                = .gsd_expected_n(design, design$delta),
      upper_bound          = upper_bound,
      lower_bound          = lower_bound,
      h0_upper             = as.numeric(upper_prob[, h0_idx]),
      h1_upper             = as.numeric(upper_prob[, h1_idx]),
      h0_lower             = if (!is.null(lower_prob)) as.numeric(lower_prob[, h0_idx]) else rep(NA_real_, k),
      h1_lower             = if (!is.null(lower_prob)) as.numeric(lower_prob[, h1_idx]) else rep(NA_real_, k),
      falseposnb           = falseposnb,
      is_gssurv            = is_gssurv,
      n_fix_surv           = if (is_gssurv) fixed_surv_n else if (!is.null(design$nFixSurv)) as.numeric(design$nFixSurv[1L]) else NA_real_,
      n_max_surv           = if (is_gssurv && length(surv_subjects_by_look) > 0L) utils::tail(surv_subjects_by_look, 1L)
                             else if (!is.null(design$nSurv) && is.finite(design$nSurv[1L])) as.numeric(design$nSurv[1L]) else NA_real_,
      fixed_surv_time      = if (is.finite(fixed_surv_t)) fixed_surv_t else .gsd_study_duration(s),
      surv_T_by_look       = surv_T_by_look,
      surv_subjects_by_look = surv_subjects_by_look,
      surv_events_by_look  = surv_events_by_look
    )
  })
}

# ── Formatting & R Code Helpers ───────────────────────────────────────────────

.gsd_info_labels <- function(s) {
  if (s$sampleSizeMode == "generic") {
    return(list(fixed = "Fixed Information Ratio", maximum = "Maximum Information Ratio",
                expected = "Expected Information Ratio", look = "Information Ratio", text = "information ratio"))
  }
  if (s$sampleSizeMode == "fixedDesign") {
    return(list(fixed = "Fixed Design Value", maximum = "Maximum Value",
                expected = "Expected Value", look = "Planned Value", text = "fixed-design value"))
  }
  if (s$effectScale %in% c("independentSamplesSmd", "meanDifferenceIndependentSamples", "twoSampleBinary")) {
    return(list(fixed = "Fixed Design Total Sample Size", maximum = "Maximum Total Sample Size",
                expected = "Expected Total Sample Size", look = "Total Sample Size", text = "total sample size"))
  }
  if (s$effectScale == "survivalHazardRatio") {
    return(list(fixed = "Fixed Design Events", maximum = "Maximum Events",
                expected = "Expected Events", look = "Events", text = "events"))
  }
  list(fixed = "Fixed Design Information Units", maximum = "Maximum Information Units",
       expected = "Expected Information Units", look = "Information Units", text = "information units")
}

.gsd_sample_size_footnote <- function(s) {
  if (s$sampleSizeMode == "generic") {
    return("In information-ratio mode, fixed design information and maximum information are relative information values, not observations or events.")
  }
  if (s$sampleSizeMode == "fixedDesign") {
    return("In fixed design value mode, the entered value defines the scale for the maximum and expected values.")
  }
  switch(
    s$effectScale,
    canonicalDelta = "Canonical \u03B4 is the information-scale effect; it is not generally Cohen's d. The table reports information units.",
    oneSamplePairedSmd = "For one-sample and paired normal designs, the standardized mean difference uses the outcome SD or SD of paired differences.",
    independentSamplesSmd = "For independent-samples normal designs, values labeled total sample size are total observations across both groups.",
    meanDifferenceOneSamplePaired = "For one-sample and paired mean-difference designs, \u03B4 is the mean difference divided by the relevant SD.",
    meanDifferenceIndependentSamples = "For independent-samples normal designs, values labeled total sample size are total observations across both groups.",
    twoSampleBinary = "For two-sample binary endpoints, values labeled total sample size are total observations across both groups.",
    survivalHazardRatio = switch(
      s$survivalInformationMethod,
      events = "For survival events-only mode, values labeled events are required event counts.",
      nSurvival = "For subjects + events survival mode, event counts and enrolled-subject counts follow the accrual assumptions.",
      gsSurv = "For group sequential accrual survival mode, values labeled events are event information and expected analysis time is measured from trial start."
    ),
    ""
  )
}

.gsd_format_code_args <- function(args, code_overrides) {
  vals <- character(length(args))
  names(vals) <- names(args)
  c_names <- intersect(names(code_overrides), names(args))
  v_names <- setdiff(names(args), c_names)
  if (length(v_names) > 0L) {
    vals[v_names] <- vapply(args[v_names], .pwr_format_r_value, character(1L))
  }
  if (length(c_names) > 0L) {
    vals[c_names] <- unlist(code_overrides[c_names], use.names = FALSE)
  }
  vals
}

.gsd_r_code <- function(s) {
  if (.gsd_uses_gs_surv(s)) {
    args <- .gsd_gssurv_args(s)
    overrides <- list(sfu = .gsd_spending_fn_r_str(s$upperBoundary, s$testType))
    if (s$testType %in% c(3L, 4L)) overrides$sfl <- .gsd_spending_fn_r_str(s$lowerBoundary, s$testType)
    vals <- .gsd_format_code_args(args, overrides)
    return(.pwr_format_r_call_values("gsDesign::gsSurv", vals))
  }

  fixed_code <- NULL
  nfix_expr <- NULL
  if (s$sampleSizeMode == "effectSize") {
    if (s$effectScale %in% c("independentSamplesSmd", "meanDifferenceIndependentSamples")) {
      fixed_code <- .pwr_format_r_call("gsDesign::nNormal", .gsd_normal_fixed_args(s))
      nfix_expr <- "fixedInformation"
    } else if (s$effectScale == "twoSampleBinary") {
      fixed_code <- .pwr_format_r_call("gsDesign::nBinomial", .gsd_binomial_fixed_args(s))
      nfix_expr <- "fixedInformation"
    } else if (s$effectScale == "survivalHazardRatio") {
      if (s$survivalInformationMethod == "nSurvival") {
        fixed_code <- .pwr_format_r_call("gsDesign::nSurvival", .gsd_nsurvival_args(s))
        nfix_expr <- "fixedInformation[[\"nEvents\"]]"
      } else if (s$survivalInformationMethod == "events") {
        fixed_code <- .pwr_format_r_call("gsDesign::nEvents", .gsd_nevents_args(s))
        nfix_expr <- "fixedInformation"
      }
    }
  }

  args <- .gsd_design_args(s)
  overrides <- list(sfu = .gsd_spending_fn_r_str(s$upperBoundary, s$testType))
  if (!is.null(nfix_expr)) overrides[["n.fix"]] <- nfix_expr
  if (.gsd_uses_gsdesign_surv(s) && identical(s$survivalInformationMethod, "nSurvival") && "nFixSurv" %in% names(args)) {
    overrides[["nFixSurv"]] <- "fixedInformation[[\"n\"]]"
  }
  if (s$testType %in% c(3L, 4L)) overrides$sfl <- .gsd_spending_fn_r_str(s$lowerBoundary, s$testType)
  vals <- .gsd_format_code_args(args, overrides)
  d_code <- .pwr_format_r_call_values("gsDesign::gsDesign", vals)
  if (!is.null(fixed_code)) paste(paste0("fixedInformation <- ", fixed_code), d_code, sep = "\n\n") else d_code
}

# ── Exported Analysis: GroupSequentialDesign ──────────────────────────────────

#' Classical Group Sequential Design (NEO R NG, powered by `gsDesign`).
#' @export
GroupSequentialDesign <- jaspNg::jasp_analysis(
  "GroupSequentialDesign",
  options    = GroupSequentialDesignOptions,
  input_mode = "none"
) %jasp% function(opts) {
  report <- jaspNg::jasp_report()

  # Extract ONLY compute-relevant parameters into the cached step (toggling display/plot/R-code hits CAS!)
  compute_params <- list(
    designType                = opts$design_type,
    numberOfLooks             = opts$number_of_looks,
    timingMode                = opts$timing_mode,
    timing                    = opts$timing,
    alpha                     = opts$alpha,
    power                     = opts$power,
    sampleSizeMode            = opts$sample_size_mode,
    fixedSampleSize           = opts$fixed_sample_size,
    effectScale               = opts$effect_scale,
    effectSize                = opts$effect_size,
    naturalEffectSize         = opts$natural_effect_size,
    effectStandardDeviation   = opts$effect_standard_deviation,
    sampleSizeAllocationRatio = opts$sample_size_allocation_ratio,
    binaryInputMode           = opts$binary_input_mode,
    binaryEventRateGroup1     = opts$binary_event_rate_group_1,
    binaryEventRateGroup2     = opts$binary_event_rate_group_2,
    binaryBaselineEventRate   = opts$binary_baseline_event_rate,
    binaryAlternativeEffect   = opts$binary_alternative_effect,
    binaryEffectScale         = opts$binary_effect_scale,
    binaryNullRiskDifference  = opts$binary_null_risk_difference,
    binaryNullRiskRatio       = opts$binary_null_risk_ratio,
    binaryNullOddsRatio       = opts$binary_null_odds_ratio,
    hazardRatio               = opts$hazard_ratio,
    nullHazardRatio           = opts$null_hazard_ratio,
    survivalInformationMethod = opts$survival_information_method,
    survivalControlHazard     = opts$survival_control_hazard,
    survivalDropoutHazard     = opts$survival_dropout_hazard,
    survivalAccrualDuration   = opts$survival_accrual_duration,
    survivalMinimumFollowup   = opts$survival_minimum_followup,
    survivalEntry             = opts$survival_entry,
    survivalEntryGamma        = opts$survival_entry_gamma,
    survivalAccrualRate       = opts$survival_accrual_rate,
    survivalGsSurvMethod      = opts$survival_gs_surv_method,
    upperBoundary             = opts$upper_boundary,
    upperBoundaryParameter    = opts$upper_boundary_parameter,
    lowerBoundary             = opts$lower_boundary,
    lowerBoundaryParameter    = opts$lower_boundary_parameter,
    gridPoints                = opts$grid_points
  )

  des <- tryCatch(gsd_compute_step(compute_params), error = function(e) e)
  if (inherits(des, "error")) {
    report$callout(
      "gsd_error",
      paste("Unable to compute classical group sequential design:", .pwr_clean_error(des)),
      level = "error",
      title = "Group Sequential Design"
    )
    return(report)
  }

  s <- des$settings
  k <- des$k
  has_lower <- (des$test_type != 1L)
  info_lbls <- .gsd_info_labels(s)
  max_n <- max(des$n_I, na.rm = TRUE)

  # 1. Design Summary + Effect Scale Conversions
  if (isTRUE(opts$design_summary)) {
    report$table(
      id      = "gsd_summary",
      title   = "Group Sequential Design",
      columns = list(
        jaspNg::jasp_col("design", "Design", "string"),
        jaspNg::jasp_col("looks", "Looks", "int"),
        jaspNg::jasp_col("alpha", "\u03B1", "number"),
        jaspNg::jasp_col("power", "Power (1 - \u03B2)", "number"),
        jaspNg::jasp_col("planningMetric", "Planning Metric", "string"),
        jaspNg::jasp_col("fixedN", info_lbls$fixed, "number"),
        jaspNg::jasp_col("maximumN", info_lbls$maximum, "number"),
        jaspNg::jasp_col("expectedH0", "Under H\u2080", "number", overtitle = info_lbls$expected),
        jaspNg::jasp_col("expectedH1", "Under H\u2081", "number", overtitle = info_lbls$expected),
        jaspNg::jasp_col("inflation", "Inflation Ratio", "number")
      ),
      rows = list(list(
        design         = .gsd_design_type_label(s$designType),
        looks          = k,
        alpha          = s$alpha,
        power          = s$power,
        planningMetric = .gsd_planning_metric_label(s),
        fixedN         = des$n_fix,
        maximumN       = max_n,
        expectedH0     = des$en_h0,
        expectedH1     = des$en_h1,
        inflation      = max_n / des$n_fix
      )),
      footnotes = c(
        "\u03B1 is the one-sided Type I error rate. For symmetric two-sided designs, the total Type I error rate is 2\u03B1.",
        .gsd_sample_size_footnote(s)
      )
    )

    # Effect Scale Conversions table (when effectSize mode & non-canonical scale)
    if (s$sampleSizeMode == "effectSize" && s$effectScale != "canonicalDelta") {
      conv_rows <- list(list(
        quantity    = "Canonical \u03B4 under H\u2081",
        value       = .pwr_r_number(des$delta),
        description = "Information-scale effect derived for the selected endpoint."
      ))
      if (s$effectScale %in% c("meanDifferenceOneSamplePaired", "meanDifferenceIndependentSamples")) {
        conv_rows[[length(conv_rows) + 1L]] <- list(
          quantity    = "Standardized mean difference",
          value       = .pwr_r_number(s$naturalEffectSize / s$effectStandardDeviation),
          description = "Mean difference divided by the standard deviation."
        )
      }
      if (s$effectScale == "twoSampleBinary") {
        rates <- .gsd_binomial_rates(s)
        conv_rows[[length(conv_rows) + 1L]] <- list(
          quantity = "Group 1 event probability", value = .pwr_r_number(rates$p1),
          description = "Event probability in group 1 under H\u2081."
        )
        conv_rows[[length(conv_rows) + 1L]] <- list(
          quantity = "Group 2 event probability", value = .pwr_r_number(rates$p2),
          description = "Event probability in group 2 under H\u2081."
        )
      }
      report$table(
        id      = "gsd_effect_conversions",
        title   = "Effect Scale Conversions",
        columns = list(
          jaspNg::jasp_col("quantity", "Quantity", "string"),
          jaspNg::jasp_col("value", "Value", "string"),
          jaspNg::jasp_col("description", "Description", "string")
        ),
        rows    = conv_rows
      )
    }
  }

  # 2. Sample Size / Event Details
  if (isTRUE(opts$sample_size_summary) && s$sampleSizeMode == "effectSize") {
    detail_rows <- list()
    detail_fns <- character(0)
    has_two_grp <- s$effectScale %in% c("independentSamplesSmd", "meanDifferenceIndependentSamples", "twoSampleBinary")
    has_surv_det <- (s$effectScale == "survivalHazardRatio") && (s$survivalInformationMethod %in% c("nSurvival", "gsSurv"))

    if (has_two_grp) {
      r <- s$sampleSizeAllocationRatio
      f1 <- 1 / (1 + r); f2 <- r / (1 + r)
      detail_rows[[length(detail_rows) + 1L]] <- list(
        quantity = "Group 1 sample size", fixedDesign = des$n_fix * f1, maximum = max_n * f1,
        expectedH0 = des$en_h0 * f1, expectedH1 = des$en_h1 * f1
      )
      detail_rows[[length(detail_rows) + 1L]] <- list(
        quantity = "Group 2 sample size", fixedDesign = des$n_fix * f2, maximum = max_n * f2,
        expectedH0 = des$en_h0 * f2, expectedH1 = des$en_h1 * f2
      )
      detail_fns <- c(detail_fns, "Group sample sizes are split from the total sample size using the allocation ratio N\u2082/N\u2081.")
    }

    if (has_surv_det) {
      if (is.finite(des$n_fix_surv) || is.finite(des$n_max_surv)) {
        detail_rows[[length(detail_rows) + 1L]] <- list(
          quantity = "Enrolled subjects", fixedDesign = des$n_fix_surv, maximum = des$n_max_surv,
          expectedH0 = NA_real_, expectedH1 = NA_real_
        )
      }
      if (isTRUE(des$is_gssurv) && length(des$surv_T_by_look) > 0L) {
        detail_rows[[length(detail_rows) + 1L]] <- list(
          quantity = "Expected analysis time", fixedDesign = des$fixed_surv_time,
          maximum = utils::tail(des$surv_T_by_look, 1L), expectedH0 = NA_real_, expectedH1 = NA_real_
        )
      }
      if (s$survivalInformationMethod == "nSurvival") {
        dur <- .gsd_study_duration(s)
        detail_rows[[length(detail_rows) + 1L]] <- list(
          quantity = "Study duration", fixedDesign = dur, maximum = dur,
          expectedH0 = NA_real_, expectedH1 = NA_real_
        )
      }
      detail_fns <- c(detail_fns, "Survival subject and analysis-time quantities are derived from the accrual assumptions.")
    }

    if (length(detail_rows) > 0L) {
      incl_exp <- any(vapply(detail_rows, function(rw) is.finite(rw$expectedH0) || is.finite(rw$expectedH1), logical(1L)))
      cols <- list(
        jaspNg::jasp_col("quantity", "Quantity", "string"),
        jaspNg::jasp_col("fixedDesign", "Fixed Design", "number"),
        jaspNg::jasp_col("maximum", "Maximum / Final", "number")
      )
      if (incl_exp) {
        cols[[4L]] <- jaspNg::jasp_col("expectedH0", "Under H\u2080", "number", overtitle = "Expected")
        cols[[5L]] <- jaspNg::jasp_col("expectedH1", "Under H\u2081", "number", overtitle = "Expected")
      } else {
        detail_rows <- lapply(detail_rows, function(rw) rw[c("quantity", "fixedDesign", "maximum")])
      }
      report$table("gsd_planning_details", "Sample Size / Event Details", columns = cols, rows = detail_rows, footnotes = detail_fns)
    }
  }

  # Cumulative crossing vectors (reused by tables and plot)
  h0_up_cum <- cumsum(des$h0_upper)
  h1_up_cum <- cumsum(des$h1_upper)
  h0_lo_cum <- if (has_lower) cumsum(des$h0_lower) else rep(NA_real_, k)
  h1_lo_cum <- if (has_lower) cumsum(des$h1_lower) else rep(NA_real_, k)
  no_cross <- function(lo, up) pmax(0, 1 - ifelse(is.finite(lo), lo, 0) - ifelse(is.finite(up), up, 0))
  lower_cross_lbl <- if (des$test_type == 2L) "Cross Lower Efficacy Bound" else "Cross Futility Bound"

  # 3. Final Crossing Probabilities
  if (isTRUE(opts$crossing_probabilities_table)) {
    fc_cols <- list(jaspNg::jasp_col("under", "Assumption", "string"))
    if (has_lower) fc_cols[[length(fc_cols) + 1L]] <- jaspNg::jasp_col("lower", lower_cross_lbl, "number")
    fc_cols[[length(fc_cols) + 1L]] <- jaspNg::jasp_col("upper", "Cross Efficacy Bound", "number")
    fc_cols[[length(fc_cols) + 1L]] <- jaspNg::jasp_col("noCrossing", "No Boundary Crossing", "number")

    mk_fc_row <- function(lbl, lo, up) {
      rw <- list(under = lbl)
      if (has_lower) rw$lower <- lo
      rw$upper <- up
      rw$noCrossing <- no_cross(lo, up)
      rw
    }
    report$table(
      id        = "gsd_final_crossing",
      title     = "Final Boundary Crossing Probabilities",
      columns   = fc_cols,
      rows      = list(
        mk_fc_row("H\u2080", h0_lo_cum[k], h0_up_cum[k]),
        mk_fc_row("H\u2081", h1_lo_cum[k], h1_up_cum[k])
      ),
      footnotes = "Probabilities are cumulative through the final planned look."
    )
  }

  # 4. Look Schedule & Stopping Boundaries
  if (isTRUE(opts$stopping_boundaries_table)) {
    has_cal <- isTRUE(des$is_gssurv) && length(des$surv_T_by_look) == k
    ls_cols <- list(
      jaspNg::jasp_col("look", "Look", "int"),
      jaspNg::jasp_col("timing", "Information Fraction", "number"),
      jaspNg::jasp_col("information", info_lbls$look, "number")
    )
    if (has_cal) {
      ls_cols[[4L]] <- jaspNg::jasp_col("analysisTime", "Expected Analysis Time", "number")
      ls_cols[[5L]] <- jaspNg::jasp_col("expectedSubjects", "Expected Enrolled Subjects", "number")
      ls_cols[[6L]] <- jaspNg::jasp_col("expectedEvents", "Expected Accrued Events", "number")
    }
    ls_rows <- lapply(seq_len(k), function(i) {
      rw <- list(look = i, timing = des$timing[i], information = des$n_I[i])
      if (has_cal) {
        rw$analysisTime <- des$surv_T_by_look[i]
        rw$expectedSubjects <- des$surv_subjects_by_look[i]
        rw$expectedEvents <- des$surv_events_by_look[i]
      }
      rw
    })
    report$table("gsd_look_schedule", "Look Schedule", columns = ls_cols, rows = ls_rows,
                 footnotes = .gsd_sample_size_footnote(s))

    up_ot <- if (des$test_type == 1L) "Efficacy Bound" else "Upper Efficacy Bound"
    lo_ot <- if (des$test_type == 2L) "Lower Efficacy Bound" else "Futility Bound"
    b_cols <- list(
      jaspNg::jasp_col("look", "Look", "int"),
      jaspNg::jasp_col("timing", "Information Fraction", "number"),
      jaspNg::jasp_col("upperZ", "Z", "number", overtitle = up_ot),
      jaspNg::jasp_col("upperP", "Upper-tail p", "pvalue", overtitle = up_ot)
    )
    if (has_lower) {
      b_cols[[5L]] <- jaspNg::jasp_col("lowerZ", "Z", "number", overtitle = lo_ot)
      b_cols[[6L]] <- jaspNg::jasp_col("lowerP", "Lower-tail p", "pvalue", overtitle = lo_ot)
    }
    b_rows <- lapply(seq_len(k), function(i) {
      rw <- list(
        look   = i,
        timing = des$timing[i],
        upperZ = des$upper_bound[i],
        upperP = stats::pnorm(des$upper_bound[i], lower.tail = FALSE)
      )
      if (has_lower) {
        rw$lowerZ <- des$lower_bound[i]
        rw$lowerP <- stats::pnorm(des$lower_bound[i])
      }
      rw
    })
    b_fns <- c(
      "Nominal p values are one-sided tail areas for crossing the displayed Z-boundary.",
      sprintf("Upper boundary family: %s.", .gsd_boundary_label(s$upperBoundary, des$test_type))
    )
    if (des$test_type %in% c(3L, 4L)) {
      b_fns <- c(b_fns, sprintf("Lower futility boundary family: %s.", .gsd_boundary_label(s$lowerBoundary, des$test_type)))
    }
    report$table("gsd_stopping_boundaries", "Stopping Boundaries", columns = b_cols, rows = b_rows, footnotes = b_fns)
  }

  # 5. Look-by-Look Crossing Probabilities
  if (isTRUE(opts$crossing_probabilities_table)) {
    cc_cols <- list(jaspNg::jasp_col("look", "Look", "int"))
    if (has_lower) cc_cols[[length(cc_cols) + 1L]] <- jaspNg::jasp_col("h0LowerCumulative", lower_cross_lbl, "number", overtitle = "Under H\u2080")
    cc_cols[[length(cc_cols) + 1L]] <- jaspNg::jasp_col("h0UpperCumulative", "Cross Efficacy Bound", "number", overtitle = "Under H\u2080")
    cc_cols[[length(cc_cols) + 1L]] <- jaspNg::jasp_col("h0NoCrossing", "No Boundary Crossing Yet", "number", overtitle = "Under H\u2080")
    if (has_lower) cc_cols[[length(cc_cols) + 1L]] <- jaspNg::jasp_col("h1LowerCumulative", lower_cross_lbl, "number", overtitle = "Under H\u2081")
    cc_cols[[length(cc_cols) + 1L]] <- jaspNg::jasp_col("h1UpperCumulative", "Cross Efficacy Bound", "number", overtitle = "Under H\u2081")
    cc_cols[[length(cc_cols) + 1L]] <- jaspNg::jasp_col("h1NoCrossing", "No Boundary Crossing Yet", "number", overtitle = "Under H\u2081")

    cc_rows <- lapply(seq_len(k), function(i) {
      rw <- list(look = i)
      if (has_lower) rw$h0LowerCumulative <- h0_lo_cum[i]
      rw$h0UpperCumulative <- h0_up_cum[i]
      rw$h0NoCrossing <- no_cross(h0_lo_cum[i], h0_up_cum[i])
      if (has_lower) rw$h1LowerCumulative <- h1_lo_cum[i]
      rw$h1UpperCumulative <- h1_up_cum[i]
      rw$h1NoCrossing <- no_cross(h1_lo_cum[i], h1_up_cum[i])
      rw
    })
    report$table(
      "gsd_cumulative_crossing",
      "Cumulative Boundary Crossing Probabilities by Look",
      columns   = cc_cols,
      rows      = cc_rows,
      footnotes = "Cumulative probabilities show the probability that a boundary has been crossed by each look."
    )

    sc_cols <- list(jaspNg::jasp_col("look", "Look", "int"))
    if (has_lower) sc_cols[[length(sc_cols) + 1L]] <- jaspNg::jasp_col("h0Lower", lower_cross_lbl, "number", overtitle = "Under H\u2080")
    sc_cols[[length(sc_cols) + 1L]] <- jaspNg::jasp_col("h0Upper", "Cross Efficacy Bound", "number", overtitle = "Under H\u2080")
    if (has_lower) sc_cols[[length(sc_cols) + 1L]] <- jaspNg::jasp_col("h1Lower", lower_cross_lbl, "number", overtitle = "Under H\u2081")
    sc_cols[[length(sc_cols) + 1L]] <- jaspNg::jasp_col("h1Upper", "Cross Efficacy Bound", "number", overtitle = "Under H\u2081")
    sc_rows <- lapply(seq_len(k), function(i) {
      rw <- list(look = i)
      if (has_lower) rw$h0Lower <- des$h0_lower[i]
      rw$h0Upper <- des$h0_upper[i]
      if (has_lower) rw$h1Lower <- des$h1_lower[i]
      rw$h1Upper <- des$h1_upper[i]
      rw
    })
    report$table(
      "gsd_stagewise_crossing",
      "New Boundary Crossings by Look",
      columns   = sc_cols,
      rows      = sc_rows,
      footnotes = "New crossing probabilities isolate boundary crossings that first occur at the given look."
    )

    if (des$test_type == 4L && any(is.finite(des$falseposnb))) {
      nb_cum <- cumsum(des$falseposnb)
      nb_rows <- lapply(seq_len(k), function(i) {
        list(look = i, upperNonBinding = des$falseposnb[i], upperNonBindingCumulative = nb_cum[i])
      })
      report$table(
        "gsd_nonbinding_type1",
        "Non-Binding Type I Error Accounting",
        columns = list(
          jaspNg::jasp_col("look", "Look", "int"),
          jaspNg::jasp_col("upperNonBinding", "Stagewise Efficacy Crossing", "number"),
          jaspNg::jasp_col("upperNonBindingCumulative", "Cumulative Efficacy Crossing", "number")
        ),
        rows = nb_rows,
        footnotes = "These probabilities evaluate Type I error for the efficacy rule when crossing the futility bound does not force stopping."
      )
    }
  }

  # 6. Explanation Text
  if (isTRUE(opts$text)) {
    report$text(
      "gsd_explanation",
      sprintf(
        "This is a %s classical group sequential design with %d planned looks, including the final analysis.\n\nMaximum %s: %s (corresponding fixed design: %s).",
        tolower(.gsd_design_type_label(s$designType)), k, info_lbls$text,
        .pwr_fmt_num3(max_n), .pwr_fmt_num3(des$n_fix)
      ),
      title = "Explanation"
    )
  }

  # 7. Native Vega-Lite v6 Plots
  dims <- .pwr_plot_dims(opts$plot_width, opts$plot_height, 520L, 350L)

  if (isTRUE(opts$boundaries_plot)) {
    bdf <- rbind(
      data.frame(timing = des$timing, z = des$lower_bound, boundary = "Lower", stringsAsFactors = FALSE),
      data.frame(timing = des$timing, z = des$upper_bound, boundary = "Upper", stringsAsFactors = FALSE)
    )
    bdf <- bdf[is.finite(bdf$z), , drop = FALSE]
    if (nrow(bdf) > 0L) {
      report$plot(
        "gsd_boundaries_plot",
        "Stopping Boundaries",
        .gsd_plot_boundaries(bdf, legend_pos = opts$legend_position, palette = opts$color_palette,
                             width = dims$width, height = dims$height),
        width = dims$width, height = dims$height
      )
    }
  }

  if (isTRUE(opts$crossing_probabilities_plot)) {
    looks <- seq_len(k)
    cdf_parts <- list(
      data.frame(look = looks, probability = h0_up_cum, boundary = "Upper", under = "H\u2080", stringsAsFactors = FALSE),
      data.frame(look = looks, probability = h1_up_cum, boundary = "Upper", under = "H\u2081", stringsAsFactors = FALSE)
    )
    if (has_lower) {
      cdf_parts[[length(cdf_parts) + 1L]] <- data.frame(look = looks, probability = h0_lo_cum, boundary = "Lower", under = "H\u2080", stringsAsFactors = FALSE)
      cdf_parts[[length(cdf_parts) + 1L]] <- data.frame(look = looks, probability = h1_lo_cum, boundary = "Lower", under = "H\u2081", stringsAsFactors = FALSE)
    }
    if (des$test_type == 4L && any(is.finite(des$falseposnb))) {
      cdf_parts[[length(cdf_parts) + 1L]] <- data.frame(
        look = looks, probability = cumsum(des$falseposnb),
        boundary = "Upper (non-binding)", under = "H\u2080", stringsAsFactors = FALSE
      )
    }
    cdf <- do.call(rbind, cdf_parts)
    cdf <- cdf[is.finite(cdf$probability), , drop = FALSE]
    if (nrow(cdf) > 0L) {
      report$plot(
        "gsd_crossing_plot",
        "Boundary Crossing Probabilities",
        .gsd_plot_crossing(cdf, looks = looks, legend_pos = opts$legend_position, palette = opts$color_palette,
                           width = dims$width, height = dims$height),
        width = dims$width, height = dims$height
      )
    }
  }

  # 8. Copyable R Code
  if (isTRUE(opts$generate_r_code)) {
    report$code("gsd_r_code", .gsd_r_code(s), language = "r", title = "R Code")
  }

  report
}
