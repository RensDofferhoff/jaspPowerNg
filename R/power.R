# Analysis 1: Classical Power Analysis (`Power`) using `pwr` + exact Classic formulas.
# Pure 0-input (`input_mode = "none"`) with automatic BLAKE3 step caching and
# NEO workspace dataset export via `report$output_dataset()` (zero host disk I/O).

# ── Exact Classic Statistical Engines ─────────────────────────────────────────

.pwr_alt_r <- function(alternative) {
  switch(
    as.character(alternative)[1L],
    twoSided    = "two.sided",
    "two.sided" = "two.sided",
    less        = "less",
    greater     = "greater",
    "two.sided"
  )
}

.pwr_alt_label <- function(alt) {
  alt <- .pwr_alt_r(alt)
  switch(
    alt,
    "two.sided" = "Two-sided",
    less        = "Less (One-sided)",
    greater     = "Greater (One-sided)",
    alt
  )
}

.pwr_cohen_h <- function(p1, p0) {
  2.0 * (asin(sqrt(p1)) - asin(sqrt(p0)))
}

.pwr_t2n_test <- function(n1 = NULL, n2 = NULL, d = NULL, sig.level = 0.05, power = NULL,
                          alternative = c("two.sided", "less", "greater")) {
  alternative <- match.arg(alternative)
  if (!is.null(power) && any(power >= 1)) stop("Power cannot be 1.")
  if (is.null(d)) {
    if (power < sig.level) stop("power < alpha")
    x <- try(
      pwr::pwr.t2n.test(n1 = n1, n2 = n2, d = d, sig.level = sig.level, power = power, alternative = alternative),
      silent = TRUE
    )
    if (inherits(x, "try-error")) {
      effN <- n1 * n2 / (n1 + n2)
      df <- n1 + n2 - 2
      if (alternative == "two.sided") {
        crit <- stats::qt(1 - sig.level / 2, df)
        es <- stats::uniroot(function(xv) {
          dv <- exp(log(xv) - log1p(-xv))
          ncp <- dv * sqrt(effN)
          pw <- stats::pt(-crit, df, ncp) + 1 - stats::pt(crit, df, ncp)
          log(pw) - log(power)
        }, interval = c(1e-12, 1 - 1e-12))$root
        d <- exp(log(es) - log1p(-es))
      } else {
        crit <- stats::qt(1 - sig.level, df)
        es <- stats::uniroot(function(xv) {
          dv <- exp(log(xv) - log1p(-xv))
          ncp <- dv * sqrt(effN)
          pw <- 1 - stats::pt(crit, df, ncp)
          log(pw) - log(power)
        }, interval = c(1e-12, 1 - 1e-12))$root
        d <- exp(log(es) - log1p(-es))
        if (alternative == "less") d <- -d
      }
      return(structure(
        list(n1 = n1, n2 = n2, d = d, sig.level = sig.level, power = power,
             alternative = alternative, method = "t test power calculation"),
        class = "power.htest"
      ))
    }
    return(x)
  }
  pwr::pwr.t2n.test(n1 = n1, n2 = n2, d = d, sig.level = sig.level, power = power, alternative = alternative)
}

.pwr_t2n_ratio <- function(n_ratio = 1, d, sig.level, power, alternative) {
  if (power >= 1) stop("Power cannot be 1.")
  fn <- function(n1) {
    vapply(n1, function(ni) {
      effN <- ni * n_ratio / (1 + n_ratio)
      df <- ni * (1 + n_ratio) - 2
      ncp <- sqrt(effN) * d
      if (alternative == "two.sided") {
        if (d == 0) stop("Effect size can't be 0 with a two-sided alternative hypothesis.")
        critt <- stats::qt(sig.level / 2, df)
        pw <- stats::pt(critt, df, ncp) + 1 - stats::pt(-critt, df, ncp)
      } else if (alternative == "less") {
        if (d >= 0) stop("Effect size has to be lower than 0 with an alternative of less.")
        critt <- stats::qt(sig.level, df)
        pw <- stats::pt(critt, df, ncp)
      } else if (alternative == "greater") {
        if (d <= 0) stop("Effect size has to be greater than 0 with an alternative of greater.")
        critt <- stats::qt(1 - sig.level, df)
        pw <- 1 - stats::pt(critt, df, ncp)
      } else {
        stop("Invalid alternative.")
      }
      log(pw) - log(power)
    }, numeric(1L))
  }
  lo <- max(2, ceiling(3 / (1 + n_ratio)))
  if (fn(lo) >= 0) return(as.integer(lo))
  rt <- stats::uniroot(fn, c(lo, 1e+09))$root
  as.integer(ceiling(rt))
}

.pwr_p_test <- function(p0 = NULL, p = NULL, n = NULL, sig.level = 0.05, power = NULL,
                        alternative = c("two.sided", "less", "greater")) {
  alternative <- match.arg(alternative)
  if (is.null(p0)) stop("p0 is required.")
  tside <- switch(alternative, less = 1L, two.sided = 2L, greater = 3L)

  eval_power <- function(pv, nv, sl) {
    h <- 2 * (asin(sqrt(pv)) - asin(sqrt(p0)))
    if (tside == 2L) {
      1 - stats::pnorm(h * sqrt(nv) + stats::qnorm(sl / 2, lower.tail = FALSE)) +
        stats::pnorm(h * sqrt(nv) - stats::qnorm(sl / 2, lower.tail = FALSE))
    } else if (tside == 3L) {
      stats::pnorm(h * sqrt(nv) - stats::qnorm(sl, lower.tail = FALSE))
    } else {
      1 - stats::pnorm(h * sqrt(nv) + stats::qnorm(sl, lower.tail = FALSE))
    }
  }

  if (is.null(power)) {
    power <- eval_power(p, n, sig.level)
  } else if (is.null(p)) {
    if (tside == 3L) {
      p <- stats::uniroot(function(pv) eval_power(pv, n, sig.level) - power, c(p0, 1 - 1e-10))$root
    } else if (tside == 1L) {
      p <- stats::uniroot(function(pv) eval_power(pv, n, sig.level) - power, c(1e-10, p0))$root
    } else {
      p1 <- try(stats::uniroot(function(pv) eval_power(pv, n, sig.level) - power, c(p0, 1 - 1e-10))$root, silent = TRUE)
      p2 <- try(stats::uniroot(function(pv) eval_power(pv, n, sig.level) - power, c(1e-10, p0))$root, silent = TRUE)
      if (inherits(p1, "try-error") && inherits(p2, "try-error")) stop("No solution found.")
      p <- c(if (inherits(p1, "try-error")) NA_real_ else p1, if (inherits(p2, "try-error")) NA_real_ else p2)
    }
  } else if (is.null(n)) {
    n <- stats::uniroot(function(nv) eval_power(p, nv, sig.level) - power, c(1e-10, 1e+09))$root
  } else if (is.null(sig.level)) {
    sig.level <- stats::uniroot(function(sl) eval_power(p, n, sl) - power, c(1e-10, 1 - 1e-10))$root
  }

  structure(
    list(p = p, n = n, sig.level = sig.level, power = power, alternative = alternative,
         method = "proportion power calculation for binomial distribution (arcsine transformation)"),
    class = "power.htest"
  )
}

.pwr_2p2n_test <- function(p0 = NULL, p1 = NULL, n = NULL, n.ratio = 1, sig.level = 0.05, power = NULL,
                           alternative = c("two.sided", "less", "greater")) {
  alternative <- match.arg(alternative)
  tside <- switch(alternative, less = 1L, two.sided = 2L, greater = 3L)

  eval_power <- function(p1v, nv, nr, sl) {
    eff <- sqrt((nv * (nv * nr)) / (nv + (nv * nr)))
    h <- 2 * (asin(sqrt(p1v)) - asin(sqrt(p0)))
    if (tside == 3L) {
      stats::pnorm(stats::qnorm(sl, lower.tail = FALSE) - h * eff, lower.tail = FALSE)
    } else if (tside == 1L) {
      stats::pnorm(stats::qnorm(sl, lower.tail = TRUE) - h * eff, lower.tail = TRUE)
    } else {
      ah <- abs(h)
      stats::pnorm(stats::qnorm(sl / 2, lower.tail = FALSE) - ah * eff, lower.tail = FALSE) +
        stats::pnorm(stats::qnorm(sl / 2, lower.tail = TRUE) - ah * eff, lower.tail = TRUE)
    }
  }

  if (is.null(power)) {
    power <- eval_power(p1, n, n.ratio, sig.level)
  } else if (is.null(p1)) {
    if (tside == 2L) {
      r1 <- try(stats::uniroot(function(pv) eval_power(pv, n, n.ratio, sig.level) - power, c(p0, 1 - 1e-10))$root, silent = TRUE)
      r2 <- try(stats::uniroot(function(pv) eval_power(pv, n, n.ratio, sig.level) - power, c(1e-10, p0))$root, silent = TRUE)
      if (inherits(r1, "try-error") && inherits(r2, "try-error")) stop("No solution found.")
      p1 <- c(if (inherits(r1, "try-error")) NA_real_ else r1, if (inherits(r2, "try-error")) NA_real_ else r2)
    } else {
      p1 <- stats::uniroot(function(pv) eval_power(pv, n, n.ratio, sig.level) - power, c(1e-10, 1 - 1e-10))$root
    }
  } else if (is.null(n)) {
    lo <- if (n.ratio >= 1) 2 + 1e-10 else (2 / n.ratio)
    if (eval_power(p1, lo, n.ratio, sig.level) >= power) {
      n <- lo
    } else {
      n <- stats::uniroot(function(nv) eval_power(p1, nv, n.ratio, sig.level) - power, c(lo, 1e+09))$root
    }
  } else if (is.null(sig.level)) {
    sig.level <- stats::uniroot(function(sl) eval_power(p1, n, n.ratio, sl) - power, c(1e-10, 1 - 1e-10))$root
  }

  structure(
    list(p0 = p0, p1 = p1, n = n, n.ratio = n.ratio, sig.level = sig.level,
         power = power, alternative = alternative,
         method = "difference of proportion power calculation for binomial distribution (arcsine transformation)"),
    class = "power.htest"
  )
}

.pwr_var_test <- function(rho = NULL, n = NULL, sig.level = 0.05, power = NULL,
                          alternative = c("two.sided", "less", "greater")) {
  alternative <- match.arg(alternative)
  tside <- switch(alternative, less = 1L, two.sided = 2L, greater = 3L)

  eval_power <- function(rv, nv, sl) {
    df <- nv - 1
    if (tside == 3L) {
      1 - stats::pchisq(stats::qchisq(sl, df = df, lower.tail = FALSE) / rv, df = df)
    } else if (tside == 1L) {
      stats::pchisq(stats::qchisq(sl, df = df, lower.tail = TRUE) / rv, df = df)
    } else {
      1 - stats::pchisq(stats::qchisq(sl / 2, df = df, lower.tail = FALSE) / rv, df = df) +
        stats::pchisq(stats::qchisq(sl / 2, df = df, lower.tail = TRUE) / rv, df = df)
    }
  }

  if (is.null(power)) {
    power <- eval_power(rho, n, sig.level)
  } else if (is.null(rho)) {
    if (tside == 2L) {
      r1 <- try(stats::uniroot(function(rv) eval_power(rv, n, sig.level) - power, c(1 + 1e-10, 1e+09))$root, silent = TRUE)
      r2 <- try(stats::uniroot(function(rv) eval_power(rv, n, sig.level) - power, c(1e-10, 1 - 1e-10))$root, silent = TRUE)
      if (inherits(r1, "try-error") && inherits(r2, "try-error")) stop("No solution found.")
      rho <- c(if (inherits(r1, "try-error")) NA_real_ else r1, if (inherits(r2, "try-error")) NA_real_ else r2)
    } else if (tside == 1L) {
      rho <- stats::uniroot(function(rv) eval_power(rv, n, sig.level) - power, c(1e-10, 1 - 1e-10))$root
    } else {
      rho <- stats::uniroot(function(rv) eval_power(rv, n, sig.level) - power, c(1 + 1e-10, 1e+09))$root
    }
  } else if (is.null(n)) {
    lo <- 2 + 1e-10
    if (eval_power(rho, lo, sig.level) >= power) {
      n <- lo
    } else {
      n <- stats::uniroot(function(nv) eval_power(rho, nv, sig.level) - power, c(lo, 1e+09))$root
    }
  } else if (is.null(sig.level)) {
    sig.level <- stats::uniroot(function(sl) eval_power(rho, n, sl) - power, c(1e-10, 1 - 1e-10))$root
  }

  structure(
    list(rho = rho, n = n, sig.level = sig.level, power = power,
         alternative = alternative, method = "variance ratio power calculation"),
    class = "power.htest"
  )
}

.pwr_2var2n_test <- function(rho = NULL, n = NULL, n.ratio = 1, sig.level = 0.05, power = NULL,
                             alternative = c("two.sided", "less", "greater")) {
  alternative <- match.arg(alternative)
  tside <- switch(alternative, less = 1L, two.sided = 2L, greater = 3L)

  eval_power <- function(rv, nv, nr, sl) {
    df1 <- nv - 1
    df2 <- (nv * nr) - 1
    if (tside == 3L) {
      1 - stats::pf(stats::qf(1 - sl, df1 = df1, df2 = df2) / rv, df1 = df1, df2 = df2)
    } else if (tside == 1L) {
      stats::pf(stats::qf(sl, df1 = df1, df2 = df2) / rv, df1 = df1, df2 = df2)
    } else {
      1 - stats::pf(stats::qf(1 - sl / 2, df1 = df1, df2 = df2) / rv, df1 = df1, df2 = df2) +
        stats::pf(stats::qf(sl / 2, df1 = df1, df2 = df2) / rv, df1 = df1, df2 = df2)
    }
  }

  if (is.null(power)) {
    power <- eval_power(rho, n, n.ratio, sig.level)
  } else if (is.null(rho)) {
    if (tside == 2L) {
      r1 <- try(stats::uniroot(function(rv) eval_power(rv, n, n.ratio, sig.level) - power, c(1 + 1e-10, 1e+09))$root, silent = TRUE)
      r2 <- try(stats::uniroot(function(rv) eval_power(rv, n, n.ratio, sig.level) - power, c(1e-10, 1 - 1e-10))$root, silent = TRUE)
      if (inherits(r1, "try-error") && inherits(r2, "try-error")) stop("No solution found.")
      rho <- c(if (inherits(r1, "try-error")) NA_real_ else r1, if (inherits(r2, "try-error")) NA_real_ else r2)
    } else if (tside == 1L) {
      rho <- stats::uniroot(function(rv) eval_power(rv, n, n.ratio, sig.level) - power, c(1e-10, 1 - 1e-10))$root
    } else {
      rho <- stats::uniroot(function(rv) eval_power(rv, n, n.ratio, sig.level) - power, c(1 + 1e-10, 1e+09))$root
    }
  } else if (is.null(n)) {
    lo <- if (n.ratio >= 1) 2 + 1e-10 else (2 / n.ratio)
    if (eval_power(rho, lo, n.ratio, sig.level) >= power) {
      n <- lo
    } else {
      n <- stats::uniroot(function(nv) eval_power(rho, nv, n.ratio, sig.level) - power, c(lo, 1e+09))$root
    }
  } else if (is.null(sig.level)) {
    sig.level <- stats::uniroot(function(sl) eval_power(rho, n, n.ratio, sl) - power, c(1e-10, 1 - 1e-10))$root
  }

  structure(
    list(rho = rho, n = n, n.ratio = n.ratio, sig.level = sig.level,
         power = power, alternative = alternative, method = "variance ratio power calculation"),
    class = "power.htest"
  )
}

# ── Unified Dispatch Helpers for All 8 Tests ──────────────────────────────────

.pwr_validate_inputs <- function(opts) {
  test <- opts$test
  calc <- opts$calculation
  alt <- opts$alternative
  alpha <- opts$alpha
  pw <- opts$power
  n <- opts$sample_size
  nr <- opts$sample_size_ratio

  if (identical(test, "anova")) {
    return("ANOVA power analysis is not available in this test form.")
  }
  if (!is.finite(alpha) || alpha <= 0 || alpha >= 1) {
    return("Type I error rate (\u03B1) must be strictly between 0 and 1.")
  }
  if (calc != "power" && (!is.finite(pw) || pw <= 0 || pw >= 1)) {
    return("Power must be strictly between 0 and 1.")
  }
  if (calc != "sampleSize" && (!is.finite(n) || n < 2)) {
    return("Sample size must be at least 2.")
  }
  if (.pwr_is_two_sample_test(test) && (!is.finite(nr) || nr <= 0)) {
    return("Sample size ratio (N\u2082/N\u2081) must be positive.")
  }

  if (test %in% c("independentSamplesTTest", "pairedSamplesTTest", "oneSampleTTest", "oneSampleZTest")) {
    if (calc != "effectSize" && (!is.finite(opts$effect_size) || opts$effect_size == 0)) {
      return("Effect size can't be 0.")
    }
  } else if (test %in% c("oneSampleProportion", "twoSamplesProportion")) {
    p0 <- opts$baseline_proportion
    p1 <- opts$comparison_proportion
    if (!is.finite(p0) || p0 <= 0 || p0 >= 1) {
      return("Baseline / hypothesized proportion must be strictly between 0 and 1.")
    }
    if (calc != "effectSize") {
      if (!is.finite(p1) || p1 <= 0 || p1 >= 1) {
        return("Comparison proportion must be strictly between 0 and 1.")
      }
      if (alt == "twoSided" && p1 == p0) {
        return("The comparison proportion can't be equal to the baseline proportion with a 'Two-sided' alternative hypothesis.")
      }
      if (alt == "less" && p1 >= p0) {
        return("The comparison proportion has to be less than the baseline proportion with an alternative hypothesis of 'Less'.")
      }
      if (alt == "greater" && p1 <= p0) {
        return("The comparison proportion has to be greater than the baseline proportion with an alternative hypothesis of 'Greater'.")
      }
    }
  } else if (test %in% c("oneSampleVarianceRatio", "twoSamplesVarianceRatio")) {
    rho <- opts$variance_ratio
    if (calc != "effectSize") {
      if (!is.finite(rho) || rho <= 0) {
        return("The variance ratio must be positive.")
      }
      if (alt == "twoSided" && rho == 1) {
        return("The variance ratio can't be 1 with a 'Two-sided' alternative hypothesis.")
      }
      if (alt == "less" && rho >= 1) {
        return("The variance ratio has to be less than 1 with an alternative hypothesis 'Less'.")
      }
      if (alt == "greater" && rho <= 1) {
        return("The variance ratio has to be greater than 1 with an alternative hypothesis of 'Greater'.")
      }
    }
  }
  NULL
}

.pwr_eval_power_vec <- function(test, n1, n_ratio, es, p0, p1, alpha, alt) {
  n1 <- as.numeric(n1)
  n2 <- ceiling(n1 * n_ratio)
  switch(
    test,
    independentSamplesTTest = .pwr_t2n_test(n1 = n1, n2 = n2, d = es, sig.level = alpha, alternative = alt)$power,
    pairedSamplesTTest      = pwr::pwr.t.test(n = n1, d = es, sig.level = alpha, alternative = alt, type = "paired")$power,
    oneSampleTTest          = pwr::pwr.t.test(n = n1, d = es, sig.level = alpha, alternative = alt, type = "one.sample")$power,
    oneSampleZTest          = pwr::pwr.norm.test(n = n1, d = es, sig.level = alpha, alternative = alt)$power,
    oneSampleProportion     = .pwr_p_test(n = n1, p0 = p0, p = p1, sig.level = alpha, alternative = alt)$power,
    twoSamplesProportion    = .pwr_2p2n_test(n = n1, n.ratio = n_ratio, p0 = p0, p1 = p1, sig.level = alpha, alternative = alt)$power,
    oneSampleVarianceRatio  = .pwr_var_test(n = n1, rho = es, sig.level = alpha, alternative = alt)$power,
    twoSamplesVarianceRatio = .pwr_2var2n_test(n = n1, n.ratio = n_ratio, rho = es, sig.level = alpha, alternative = alt)$power,
    .pwr_2var2n_test(n = n1, n.ratio = n_ratio, rho = es, sig.level = alpha, alternative = alt)$power
  )
}

.pwr_eval_power_from_h <- function(test, n1, n_ratio, h_vec, alpha, alt) {
  # For proportion curves on |h| axis: map |h| cleanly to exact arcsine power
  n1 <- as.numeric(n1)
  eff <- if (test == "twoSamplesProportion") {
    n2 <- ceiling(n1 * n_ratio)
    sqrt((n1 * n2) / (n1 + n2))
  } else {
    sqrt(n1)
  }
  ah <- abs(as.numeric(h_vec))
  if (alt == "two.sided") {
    stats::pnorm(stats::qnorm(alpha / 2, lower.tail = FALSE) - ah * eff, lower.tail = FALSE) +
      stats::pnorm(stats::qnorm(alpha / 2, lower.tail = TRUE) - ah * eff, lower.tail = TRUE)
  } else {
    stats::pnorm(stats::qnorm(alpha, lower.tail = FALSE) - ah * eff, lower.tail = FALSE)
  }
}

.pwr_solve_n1 <- function(test, n_ratio, es, p0, p1, alpha, power, alt) {
  switch(
    test,
    independentSamplesTTest = .pwr_t2n_ratio(n_ratio = n_ratio, d = es, sig.level = alpha, power = power, alternative = alt),
    pairedSamplesTTest      = as.integer(ceiling(pwr::pwr.t.test(d = es, sig.level = alpha, power = power, alternative = alt, type = "paired")$n)),
    oneSampleTTest          = as.integer(ceiling(pwr::pwr.t.test(d = es, sig.level = alpha, power = power, alternative = alt, type = "one.sample")$n)),
    oneSampleZTest          = as.integer(ceiling(pwr::pwr.norm.test(d = es, sig.level = alpha, power = power, alternative = alt)$n)),
    oneSampleProportion     = as.integer(ceiling(.pwr_p_test(p0 = p0, p = p1, sig.level = alpha, power = power, alternative = alt)$n)),
    twoSamplesProportion    = as.integer(ceiling(.pwr_2p2n_test(n.ratio = n_ratio, p0 = p0, p1 = p1, sig.level = alpha, power = power, alternative = alt)$n)),
    oneSampleVarianceRatio  = as.integer(ceiling(.pwr_var_test(rho = es, sig.level = alpha, power = power, alternative = alt)$n)),
    twoSamplesVarianceRatio = as.integer(ceiling(.pwr_2var2n_test(n.ratio = n_ratio, rho = es, sig.level = alpha, power = power, alternative = alt)$n)),
    as.integer(ceiling(.pwr_2var2n_test(n.ratio = n_ratio, rho = es, sig.level = alpha, power = power, alternative = alt)$n))
  )
}

.pwr_solve_es <- function(test, n1, n_ratio, p0, alpha, power, alt, effect_direction = "greater") {
  n2 <- as.integer(ceiling(n1 * n_ratio))
  pick_two_sided <- function(sol) {
    if (length(sol) >= 2L) {
      if (identical(effect_direction, "less")) sol[2L] else sol[1L]
    } else {
      sol[1L]
    }
  }
  switch(
    test,
    independentSamplesTTest = .pwr_t2n_test(n1 = n1, n2 = n2, power = power, sig.level = alpha, alternative = alt)$d,
    pairedSamplesTTest      = pwr::pwr.t.test(n = n1, power = power, sig.level = alpha, alternative = alt, type = "paired")$d,
    oneSampleTTest          = pwr::pwr.t.test(n = n1, power = power, sig.level = alpha, alternative = alt, type = "one.sample")$d,
    oneSampleZTest          = pwr::pwr.norm.test(n = n1, power = power, sig.level = alpha, alternative = alt)$d,
    oneSampleProportion     = pick_two_sided(.pwr_p_test(n = n1, p0 = p0, power = power, sig.level = alpha, alternative = alt)$p),
    twoSamplesProportion    = pick_two_sided(.pwr_2p2n_test(n = n1, n.ratio = n_ratio, p0 = p0, power = power, sig.level = alpha, alternative = alt)$p1),
    oneSampleVarianceRatio  = pick_two_sided(.pwr_var_test(n = n1, power = power, sig.level = alpha, alternative = alt)$rho),
    twoSamplesVarianceRatio = pick_two_sided(.pwr_2var2n_test(n = n1, n.ratio = n_ratio, power = power, sig.level = alpha, alternative = alt)$rho),
    pick_two_sided(.pwr_2var2n_test(n = n1, n.ratio = n_ratio, power = power, sig.level = alpha, alternative = alt)$rho)
  )
}

# ── Cached Compute Steps (CAS) ────────────────────────────────────────────────

pwr_core_step <- jaspNg::jasp_step(cache = "auto") %jasp% function(
  test, calculation, effect_size, variance_ratio, baseline_proportion,
  comparison_proportion, power, alpha, sample_size, sample_size_ratio,
  alternative, effect_direction
) {
  .pwr_with_null_device({
    alt <- .pwr_alt_r(alternative)
    is_two <- .pwr_is_two_sample_test(test)
    is_prop <- test %in% c("oneSampleProportion", "twoSamplesProportion")
    is_var <- .pwr_is_var_test(test)

    es_in <- if (is_var) variance_ratio else effect_size
    p0 <- baseline_proportion
    p1_in <- comparison_proportion
    n1_in <- as.integer(sample_size)
    n2_in <- if (is_two) as.integer(ceiling(n1_in * sample_size_ratio)) else NA_integer_

    if (calculation == "sampleSize") {
      n1 <- .pwr_solve_n1(test, sample_size_ratio, es_in, p0, p1_in, alpha, power, alt)
      n2 <- if (is_two) as.integer(ceiling(n1 * sample_size_ratio)) else NA_integer_
      p1 <- p1_in
      es <- if (is_prop) abs(.pwr_cohen_h(p1, p0)) else es_in
      actual_power <- as.numeric(.pwr_eval_power_vec(test, n1, sample_size_ratio, es_in, p0, p1, alpha, alt))
      target_power <- power
    } else if (calculation == "effectSize") {
      n1 <- n1_in
      n2 <- n2_in
      sol <- .pwr_solve_es(test, n1, sample_size_ratio, p0, alpha, power, alt, effect_direction)
      if (!is.finite(sol)) stop("Unable to compute effect size for the specified parameters.")
      if (is_prop) {
        p1 <- as.numeric(sol)
        es <- abs(.pwr_cohen_h(p1, p0))
      } else {
        p1 <- p1_in
        es <- as.numeric(sol)
      }
      actual_power <- power
      target_power <- power
    } else {
      # calculation == "power"
      n1 <- n1_in
      n2 <- n2_in
      p1 <- p1_in
      es <- if (is_prop) abs(.pwr_cohen_h(p1, p0)) else es_in
      actual_power <- as.numeric(.pwr_eval_power_vec(test, n1, sample_size_ratio, es_in, p0, p1, alpha, alt))
      target_power <- actual_power
    }

    # Sensitivity table thresholds (50%, 80%, 95%)
    dir_for_es <- if (is_var && es < 1) "less" else if (is_prop && p1 < p0) "less" else effect_direction
    probs <- c(0.5, 0.8, 0.95)
    probs_es <- tryCatch(
      vapply(probs, function(pr) {
        sol <- .pwr_solve_es(test, n1, sample_size_ratio, p0, alpha, pr, alt, dir_for_es)
        if (is_prop) abs(.pwr_cohen_h(sol, p0)) else as.numeric(sol)
      }, numeric(1L)),
      error = function(e) rep(NA_real_, 3L)
    )

    list(
      test         = test,
      calculation  = calculation,
      alt          = alt,
      is_two       = is_two,
      is_prop      = is_prop,
      is_var       = is_var,
      n1           = as.integer(n1),
      n2           = if (is_two) as.integer(n2) else NA_integer_,
      n_ratio      = as.numeric(sample_size_ratio),
      p0           = as.numeric(p0),
      p1           = as.numeric(p1),
      es           = as.numeric(es),
      alpha        = as.numeric(alpha),
      target_power = as.numeric(target_power),
      actual_power = as.numeric(actual_power),
      probs_es     = probs_es
    )
  })
}

pwr_contour_step <- jaspNg::jasp_step(cache = "auto") %jasp% function(core) {
  .pwr_with_null_device({
    test <- core$test
    n1 <- core$n1
    n_ratio <- core$n_ratio
    d <- core$es
    alpha <- core$alpha
    alt <- core$alt
    pw <- core$actual_power

    minn <- if (core$is_two) {
      if (n_ratio < 1) max(ceiling(3 / (1 + n_ratio)), ceiling(2 / n_ratio), 2) else max(ceiling(3 / (1 + n_ratio)), 2)
    } else {
      2
    }
    maxn <- tryCatch(
      .pwr_solve_n1(test, n_ratio, d, core$p0, core$p1, alpha, max(0.99, min(0.9999, pw)), alt),
      error = function(e) max(100L, as.integer(ceiling(n1 * 1.5)))
    )
    if (!is.finite(maxn) || maxn <= minn) maxn <- max(100L, as.integer(ceiling(n1 * 1.5)))
    if (n1 >= maxn && n1 >= 100) {
      maxn <- ceiling(n1 * 1.5)
    } else if (maxn < 100) {
      maxn <- if ((100 - n1) < 20) 150 else 100
    }
    maxn <- max(maxn, ceiling(n1 * 1.15), minn + 10)

    if (core$is_var) {
      if (d < 1) {
        d_min <- max(0.05, min(0.2, d * 0.5))
        d_max <- 1.0
      } else {
        d_min <- 1.0
        d_max <- max(3.0, d * 1.35)
      }
    } else if (core$is_prop) {
      d_min <- 0.0
      d_max <- min(pi, max(1.2, abs(d) * 1.4))
    } else {
      d_min <- 0.0
      d_max <- max(2.0, abs(d) * 1.25)
    }

    nx <- 24L
    ny <- 24L
    n_edges <- exp(seq(log(minn), log(maxn), length.out = nx + 1L))
    d_edges <- seq(d_min, d_max, length.out = ny + 1L)

    x1_v <- numeric(nx * ny)
    x2_v <- numeric(nx * ny)
    y1_v <- numeric(nx * ny)
    y2_v <- numeric(nx * ny)
    pw_v <- numeric(nx * ny)

    idx <- 0L
    for (j in seq_len(ny)) {
      d_mid <- 0.5 * (d_edges[j] + d_edges[j + 1L])
      n_mids <- pmax(2, round(sqrt(n_edges[seq_len(nx)] * n_edges[seq_len(nx) + 1L])))
      p_row <- if (core$is_prop) {
        .pwr_eval_power_from_h(test, n_mids, n_ratio, rep(d_mid, nx), alpha, alt)
      } else {
        tryCatch(
          .pwr_eval_power_vec(test, n_mids, n_ratio, d_mid, core$p0, core$p1, alpha, alt),
          error = function(e) rep(NA_real_, nx)
        )
      }
      p_row <- .pwr_clamp_prob(p_row)
      p_row[is.na(p_row)] <- 0.0
      rng <- (idx + 1L):(idx + nx)
      x1_v[rng] <- n_edges[seq_len(nx)]
      x2_v[rng] <- n_edges[seq_len(nx) + 1L]
      y1_v[rng] <- rep(d_edges[j], nx)
      y2_v[rng] <- rep(d_edges[j + 1L], nx)
      pw_v[rng] <- p_row
      idx <- idx + nx
    }

    list(
      x1 = x1_v, x2 = x2_v, y1 = y1_v, y2 = y2_v, power = pw_v,
      n_min = minn, n_max = maxn, d_min = d_min, d_max = d_max,
      design_n = as.numeric(n1), design_d = if (core$is_var) d else abs(d)
    )
  })
}

pwr_curve_es_step <- jaspNg::jasp_step(cache = "auto") %jasp% function(core) {
  .pwr_with_null_device({
    test <- core$test
    n1 <- core$n1
    n_ratio <- core$n_ratio
    d <- core$es
    alpha <- core$alpha
    alt <- core$alt
    pw <- core$actual_power

    if (core$is_var) {
      if (d < 1) {
        dir_use <- "less"
        d_lo <- tryCatch(.pwr_solve_es(test, n1, n_ratio, core$p0, alpha, max(0.995, pw), alt, dir_use),
                         error = function(e) d * 0.5)
        d_min <- max(0.02, min(d_lo, d * 0.7))
        d_max <- 1.0
      } else {
        dir_use <- "greater"
        d_hi <- tryCatch(.pwr_solve_es(test, n1, n_ratio, core$p0, alpha, max(0.995, pw), alt, dir_use),
                         error = function(e) d * 1.5)
        d_min <- 1.0
        d_max <- max(d_hi, d * 1.25, 2.0)
      }
      xx <- seq(d_min, d_max, length.out = 128L)
      yy <- .pwr_clamp_prob(.pwr_eval_power_vec(test, n1, n_ratio, xx, core$p0, core$p1, alpha, alt))
      design_d <- d
    } else if (core$is_prop) {
      d_min <- 0.0
      dir_use <- if (core$p1 < core$p0) "less" else "greater"
      p_hi <- tryCatch(.pwr_solve_es(test, n1, n_ratio, core$p0, alpha, max(0.995, pw), alt, dir_use),
                       error = function(e) NA_real_)
      h_hi <- if (is.finite(p_hi)) abs(.pwr_cohen_h(p_hi, core$p0)) else abs(d) * 1.5
      d_max <- min(pi, max(h_hi, abs(d) * 1.25, 0.5))
      xx <- seq(d_min, d_max, length.out = 128L)
      yy <- .pwr_clamp_prob(.pwr_eval_power_from_h(test, n1, n_ratio, xx, alpha, alt))
      design_d <- abs(d)
    } else {
      d_min <- 0.0
      d_hi <- tryCatch(abs(.pwr_solve_es(test, n1, n_ratio, core$p0, alpha, max(0.995, pw), alt, "greater")),
                       error = function(e) abs(d) * 1.5)
      d_max <- max(d_hi, abs(d) * 1.25, 0.5)
      xx <- seq(d_min, d_max, length.out = 128L)
      yy <- .pwr_clamp_prob(.pwr_eval_power_vec(test, n1, n_ratio, xx, core$p0, core$p1, alpha, alt))
      design_d <- abs(d)
    }

    keep <- is.finite(xx) & is.finite(yy)
    list(
      x = xx[keep], y = yy[keep],
      d_min = d_min, d_max = d_max,
      design_d = design_d, design_power = pw
    )
  })
}

pwr_curve_n_step <- jaspNg::jasp_step(cache = "auto") %jasp% function(core) {
  .pwr_with_null_device({
    test <- core$test
    n1 <- core$n1
    n_ratio <- core$n_ratio
    d <- core$es
    alpha <- core$alpha
    alt <- core$alt
    pw <- core$actual_power

    minn <- if (core$is_two) {
      if (n_ratio < 1) max(ceiling(3 / (1 + n_ratio)), ceiling(2 / n_ratio), 2) else max(ceiling(3 / (1 + n_ratio)), 2)
    } else {
      2
    }
    maxn <- tryCatch(
      .pwr_solve_n1(test, n_ratio, d, core$p0, core$p1, alpha, max(0.999, min(0.99999, pw)), alt),
      error = function(e) max(100L, as.integer(ceiling(n1 * 2)))
    )
    if (!is.finite(maxn) || maxn <= minn) maxn <- max(100L, as.integer(ceiling(n1 * 2)))
    if (n1 >= maxn) maxn <- as.integer(ceiling(n1 * 1.5))
    maxn <- max(maxn, minn + 10)

    if ((maxn - minn) <= 250) {
      nn <- seq.int(as.integer(minn), as.integer(maxn))
    } else {
      nn <- unique(as.integer(round(c(
        exp(seq(log(minn), log(maxn), length.out = 200L)),
        n1
      ))))
      nn <- sort(nn[nn >= minn & nn <= maxn])
    }
    yy <- .pwr_clamp_prob(.pwr_eval_power_vec(test, nn, n_ratio, d, core$p0, core$p1, alpha, alt))
    keep <- is.finite(nn) & is.finite(yy)

    list(
      x = as.numeric(nn[keep]), y = as.numeric(yy[keep]),
      n_min = as.numeric(minn), n_max = as.numeric(maxn),
      design_n = as.numeric(n1), design_power = pw
    )
  })
}

pwr_demo_step <- jaspNg::jasp_step(cache = "auto") %jasp% function(core) {
  .pwr_with_null_device({
    test <- core$test
    n1 <- core$n1
    n2 <- core$n2
    d <- core$es
    alpha <- core$alpha
    alt <- core$alt
    n_pts <- 320L
    es_sym <- .pwr_es_symbol(test)

    if (test %in% c("independentSamplesTTest", "pairedSamplesTTest", "oneSampleTTest")) {
      effN <- if (test == "independentSamplesTTest") (n1 * n2) / (n1 + n2) else n1
      df <- if (test == "independentSamplesTTest") n1 + n2 - 2 else n1 - 1
      d_pos <- abs(d)
      ncp <- sqrt(effN) * d_pos
      if (alt == "two.sided") {
        c_hi <- stats::qt(1 - alpha / 2, df) / sqrt(effN)
        c_lo <- -c_hi
      } else {
        c_hi <- stats::qt(1 - alpha, df) / sqrt(effN)
        c_lo <- -Inf
      }
      x_lo <- min(suppressWarnings(stats::qt(0.001, df)), -3.5) / sqrt(effN)
      x_hi <- max(suppressWarnings(stats::qt(0.999, df, ncp = ncp)), ncp + 3.5) / sqrt(effN)
      xx <- seq(x_lo, x_hi, length.out = n_pts)
      y0 <- suppressWarnings(stats::dt(xx * sqrt(effN), df)) * sqrt(effN)
      y1 <- suppressWarnings(stats::dt(xx * sqrt(effN), df, ncp = ncp)) * sqrt(effN)
    } else if (test == "oneSampleZTest" || core$is_prop) {
      effN <- if (test == "twoSamplesProportion") (n1 * n2) / (n1 + n2) else n1
      d_pos <- abs(d)
      ncp <- sqrt(effN) * d_pos
      if (alt == "two.sided") {
        c_hi <- stats::qnorm(1 - alpha / 2) / sqrt(effN)
        c_lo <- -c_hi
      } else {
        c_hi <- stats::qnorm(1 - alpha) / sqrt(effN)
        c_lo <- -Inf
      }
      x_lo <- stats::qnorm(0.001) / sqrt(effN)
      x_hi <- stats::qnorm(0.999, mean = ncp) / sqrt(effN)
      xx <- seq(x_lo, x_hi, length.out = n_pts)
      y0 <- stats::dnorm(xx * sqrt(effN)) * sqrt(effN)
      y1 <- stats::dnorm(xx * sqrt(effN), mean = ncp) * sqrt(effN)
    } else if (test == "oneSampleVarianceRatio") {
      df <- n1 - 1
      rho <- d
      if (alt == "two.sided") {
        c_lo <- stats::qchisq(alpha / 2, df) / df
        c_hi <- stats::qchisq(1 - alpha / 2, df) / df
      } else if (alt == "greater") {
        c_lo <- 0.0
        c_hi <- stats::qchisq(1 - alpha, df) / df
      } else {
        c_lo <- stats::qchisq(alpha, df) / df
        c_hi <- Inf
      }
      x_lo <- max(1e-4, min(stats::qchisq(0.001, df) / df, rho * stats::qchisq(0.001, df) / df))
      x_hi <- max(stats::qchisq(0.999, df) / df, rho * stats::qchisq(0.999, df) / df)
      xx <- seq(x_lo, x_hi, length.out = n_pts)
      y0 <- stats::dchisq(xx * df, df) * df
      y1 <- stats::dchisq(xx * df / rho, df) * (df / rho)
    } else {
      # twoSamplesVarianceRatio
      df1 <- n1 - 1
      df2 <- n2 - 1
      rho <- d
      if (rho < 1) es_sym <- "\u03C1"
      if (alt == "two.sided") {
        c_lo <- stats::qf(alpha / 2, df1, df2)
        c_hi <- stats::qf(1 - alpha / 2, df1, df2)
      } else if (alt == "greater") {
        c_lo <- 0.0
        c_hi <- stats::qf(1 - alpha, df1, df2)
      } else {
        c_lo <- stats::qf(alpha, df1, df2)
        c_hi <- Inf
      }
      x_lo <- max(1e-4, min(stats::qf(0.002, df1, df2), rho * stats::qf(0.002, df1, df2)))
      x_hi <- max(stats::qf(0.998, df1, df2), rho * stats::qf(0.998, df1, df2))
      xx <- seq(x_lo, x_hi, length.out = n_pts)
      y0 <- stats::df(xx, df1, df2)
      y1 <- stats::df(xx / rho, df1, df2) / rho
    }

    ok0 <- is.finite(xx) & is.finite(y0)
    ok1 <- is.finite(xx) & is.finite(y1)
    x0 <- xx[ok0]; d0 <- y0[ok0]
    x1 <- xx[ok1]; d1 <- y1[ok1]
    y_max <- max(c(d0, d1, 1e-6), na.rm = TRUE) * 1.12
    x_min <- min(xx, na.rm = TRUE)
    x_max <- max(xx, na.rm = TRUE)

    rect_lo <- if (is.finite(c_lo)) max(x_min, c_lo) else x_min
    rect_hi <- if (is.finite(c_hi)) min(x_max, c_hi) else x_max
    crit_lines <- numeric(0)
    if (is.finite(c_lo) && c_lo >= x_min && c_lo <= x_max) crit_lines <- c(crit_lines, c_lo)
    if (is.finite(c_hi) && c_hi >= x_min && c_hi <= x_max) crit_lines <- c(crit_lines, c_hi)

    list(
      x0 = x0, y0 = d0, x1 = x1, y1 = d1,
      x_min = x_min, x_max = x_max, y_max = y_max,
      rect_lo = rect_lo, rect_hi = rect_hi,
      crit_lines = crit_lines, es_symbol = es_sym
    )
  })
}

pwr_synthetic_dataset_step <- jaspNg::jasp_step(cache = "auto") %jasp% function(
  core, first_group_mean, second_group_mean, test_value,
  first_group_sd, population_sd, second_group_sd,
  effect_direction_synthetic, set_seed, seed
) {
  run_gen <- function() {
    test <- core$test
    n1 <- core$n1
    n2 <- core$n2
    d <- core$es
    alt_eff <- core$alt

    exact_std <- function(n, target_mean, target_sd) {
      z <- stats::rnorm(n, mean = 0, sd = 1)
      z <- z - mean(z)
      s <- stats::sd(z)
      if (is.finite(s) && s > 0) z <- z * (target_sd / s)
      z + target_mean
    }

    if (test == "independentSamplesTTest") {
      df <- n1 + n2 - 2
      sd1 <- first_group_sd
      sd2 <- second_group_sd
      m2 <- second_group_mean
      sp <- sqrt(((n1 - 1) * sd1^2 + (n2 - 1) * sd2^2) / df)
      if (effect_direction_synthetic == "less") {
        m1 <- m2 - d * sp
        if (alt_eff == "greater") alt_eff <- "less"
      } else {
        m1 <- m2 + d * sp
      }
      g1 <- exact_std(n1, m1, sd1)
      g2 <- exact_std(n2, m2, sd2)
      ds <- data.frame(
        id        = seq_len(n1 + n2),
        dependent = c(g1, g2),
        group     = factor(c(rep("1", n1), rep("2", n2)), levels = c("1", "2")),
        stringsAsFactors = FALSE
      )
      return(list(
        dataset      = ds,
        column_types = list(id = "nominal", dependent = "scale", group = "nominal"),
        char_cols    = list(
          jaspNg::jasp_col("n1", "N\u2081", "int"),
          jaspNg::jasp_col("n2", "N\u2082", "int"),
          jaspNg::jasp_col("mean1", "\u0078\u0305\u2081", "number"),
          jaspNg::jasp_col("mean2", "\u0078\u0305\u2082", "number"),
          jaspNg::jasp_col("s1", "s\u2081", "number"),
          jaspNg::jasp_col("s2", "s\u2082", "number")
        ),
        char_row     = list(n1 = n1, n2 = n2, mean1 = m1, mean2 = m2, s1 = sd1, s2 = sd2),
        alt_eff      = alt_eff,
        es_out       = d,
        power_out    = core$actual_power
      ))
    }

    if (test == "pairedSamplesTTest") {
      sd1 <- first_group_sd
      sd2 <- second_group_sd
      m2 <- second_group_mean
      g1_0 <- exact_std(n1, 0, sd1)
      g2 <- exact_std(n1, m2, sd2)
      sd_diff <- stats::sd(g2 - g1_0)
      if (effect_direction_synthetic == "less") {
        m1 <- mean(g2) - d * sd_diff
        if (alt_eff == "greater") alt_eff <- "less"
      } else {
        m1 <- mean(g2) + d * sd_diff
      }
      g1 <- g1_0 + m1
      ds <- data.frame(
        id           = seq_len(n1),
        dependent_t1 = g1,
        dependent_t2 = g2,
        stringsAsFactors = FALSE
      )
      return(list(
        dataset      = ds,
        column_types = list(id = "nominal", dependent_t1 = "scale", dependent_t2 = "scale"),
        char_cols    = list(
          jaspNg::jasp_col("n", "N", "int"),
          jaspNg::jasp_col("mean1", "\u0078\u0305\u2081", "number"),
          jaspNg::jasp_col("mean2", "\u0078\u0305\u2082", "number"),
          jaspNg::jasp_col("s1", "s\u2081", "number"),
          jaspNg::jasp_col("s2", "s\u2082", "number")
        ),
        char_row     = list(n = n1, mean1 = m1, mean2 = m2, s1 = sd1, s2 = sd2),
        alt_eff      = alt_eff,
        es_out       = d,
        power_out    = core$actual_power
      ))
    }

    if (test %in% c("oneSampleTTest", "oneSampleZTest")) {
      sd1 <- if (test == "oneSampleZTest") population_sd else first_group_sd
      if (effect_direction_synthetic == "less") {
        m1 <- test_value - d * sd1
        if (alt_eff == "greater") alt_eff <- "less"
      } else {
        m1 <- test_value + d * sd1
      }
      g1 <- exact_std(n1, m1, sd1)
      ds <- data.frame(id = seq_len(n1), dependent = g1, stringsAsFactors = FALSE)
      sd_lbl <- if (test == "oneSampleZTest") "\u03C3" else "s"
      return(list(
        dataset      = ds,
        column_types = list(id = "nominal", dependent = "scale"),
        char_cols    = list(
          jaspNg::jasp_col("n", "N", "int"),
          jaspNg::jasp_col("mean", "\u0078\u0305", "number"),
          jaspNg::jasp_col("testValue", "\u03BC\u2080", "number"),
          jaspNg::jasp_col("s", sd_lbl, "number")
        ),
        char_row     = list(n = n1, mean = m1, testValue = test_value, s = sd1),
        alt_eff      = alt_eff,
        es_out       = d,
        power_out    = core$actual_power
      ))
    }

    if (test == "oneSampleProportion") {
      p0 <- core$p0
      p1 <- core$p1
      k1 <- if (p1 < p0) floor(p1 * n1) else ceiling(p1 * n1)
      k1 <- max(0L, min(n1, as.integer(k1)))
      p1_real <- k1 / n1
      dep <- integer(n1)
      if (k1 > 0L) dep[sample.int(n1, size = k1, replace = FALSE)] <- 1L
      ds <- data.frame(id = seq_len(n1), dependent = dep, stringsAsFactors = FALSE)
      pw_real <- tryCatch(.pwr_p_test(n = n1, p0 = p0, p = p1_real, sig.level = core$alpha, alternative = alt_eff)$power,
                          error = function(e) core$actual_power)
      return(list(
        dataset      = ds,
        column_types = list(id = "nominal", dependent = "nominal"),
        char_cols    = list(
          jaspNg::jasp_col("n", "N", "int"),
          jaspNg::jasp_col("p1", "p\u2081", "number"),
          jaspNg::jasp_col("p0", "p\u2080", "number")
        ),
        char_row     = list(n = n1, p1 = p1_real, p0 = p0),
        alt_eff      = alt_eff,
        es_out       = abs(.pwr_cohen_h(p1_real, p0)),
        power_out    = pw_real
      ))
    }

    if (test == "twoSamplesProportion") {
      p0 <- core$p0
      p1 <- core$p1
      if (p1 < p0) {
        k1 <- floor(p1 * n1); k2 <- ceiling(p0 * n2)
      } else {
        k1 <- ceiling(p1 * n1); k2 <- floor(p0 * n2)
      }
      k1 <- max(0L, min(n1, as.integer(k1)))
      k2 <- max(0L, min(n2, as.integer(k2)))
      p1_real <- k1 / n1
      p2_real <- k2 / n2
      g1 <- integer(n1); if (k1 > 0L) g1[sample.int(n1, k1, replace = FALSE)] <- 1L
      g2 <- integer(n2); if (k2 > 0L) g2[sample.int(n2, k2, replace = FALSE)] <- 1L
      ds <- data.frame(
        id        = seq_len(n1 + n2),
        dependent = c(g1, g2),
        group     = factor(c(rep("1", n1), rep("2", n2)), levels = c("1", "2")),
        stringsAsFactors = FALSE
      )
      pw_real <- tryCatch(.pwr_2p2n_test(n = n1, n.ratio = core$n_ratio, p0 = p2_real, p1 = p1_real,
                                         sig.level = core$alpha, alternative = alt_eff)$power,
                          error = function(e) core$actual_power)
      return(list(
        dataset      = ds,
        column_types = list(id = "nominal", dependent = "nominal", group = "nominal"),
        char_cols    = list(
          jaspNg::jasp_col("n1", "N\u2081", "int"),
          jaspNg::jasp_col("n2", "N\u2082", "int"),
          jaspNg::jasp_col("p1", "p\u2081", "number"),
          jaspNg::jasp_col("p2", "p\u2082", "number")
        ),
        char_row     = list(n1 = n1, n2 = n2, p1 = p1_real, p2 = p2_real),
        alt_eff      = alt_eff,
        es_out       = abs(.pwr_cohen_h(p1_real, p2_real)),
        power_out    = pw_real
      ))
    }

    if (test == "oneSampleVarianceRatio") {
      sd0 <- population_sd
      sd1 <- sqrt(sd0^2 * d)
      g1 <- exact_std(n1, first_group_mean, sd1)
      ds <- data.frame(id = seq_len(n1), dependent = g1, stringsAsFactors = FALSE)
      return(list(
        dataset      = ds,
        column_types = list(id = "nominal", dependent = "scale"),
        char_cols    = list(
          jaspNg::jasp_col("n", "N", "int"),
          jaspNg::jasp_col("mean", "\u0078\u0305", "number"),
          jaspNg::jasp_col("s", "s", "number"),
          jaspNg::jasp_col("s0", "\u03C3\u2080", "number")
        ),
        char_row     = list(n = n1, mean = first_group_mean, s = sd1, s0 = sd0),
        alt_eff      = alt_eff,
        es_out       = d,
        power_out    = core$actual_power
      ))
    }

    # twoSamplesVarianceRatio
    sd2 <- second_group_sd
    sd1 <- sqrt(sd2^2 * d)
    g1 <- exact_std(n1, first_group_mean, sd1)
    g2 <- exact_std(n2, second_group_mean, sd2)
    ds <- data.frame(
      id        = seq_len(n1 + n2),
      dependent = c(g1, g2),
      group     = factor(c(rep("1", n1), rep("2", n2)), levels = c("1", "2")),
      stringsAsFactors = FALSE
    )
    list(
      dataset      = ds,
      column_types = list(id = "nominal", dependent = "scale", group = "nominal"),
      char_cols    = list(
        jaspNg::jasp_col("n1", "N\u2081", "int"),
        jaspNg::jasp_col("n2", "N\u2082", "int"),
        jaspNg::jasp_col("mean1", "\u0078\u0305\u2081", "number"),
        jaspNg::jasp_col("mean2", "\u0078\u0305\u2082", "number"),
        jaspNg::jasp_col("s1", "s\u2081", "number"),
        jaspNg::jasp_col("s2", "s\u2082", "number")
      ),
      char_row     = list(n1 = n1, n2 = n2, mean1 = first_group_mean, mean2 = second_group_mean, s1 = sd1, s2 = sd2),
      alt_eff      = alt_eff,
      es_out       = d,
      power_out    = core$actual_power
    )
  }

  eff_seed <- if (isTRUE(set_seed)) as.integer(seed) else 1L
  if (isTRUE(set_seed)) {
    jaspNg::jasp_with_seed(eff_seed, run_gen())
  } else {
    run_gen()
  }
}

# ── Formatting Helpers for Power Tables & Text ───────────────────────────────

.pwr_intro_markdown <- function(test, calc) {
  test_names <- c(
    independentSamplesTTest = "an independent samples t-test",
    pairedSamplesTTest      = "a paired samples t-test",
    oneSampleTTest          = "a one sample t-test",
    oneSampleZTest          = "a one sample z-test",
    oneSampleProportion     = "a one sample proportions test",
    twoSamplesProportion    = "a two samples proportions test",
    oneSampleVarianceRatio  = "a one sample variance test",
    twoSamplesVarianceRatio = "a two samples variance test",
    oneSamplePoisson        = "a one sample Poisson rate test",
    twoSamplesPoisson       = "a two samples Poisson rate test"
  )
  mid <- switch(
    calc,
    sampleSize = "You have chosen to calculate the minimum sample size needed to have an experiment sensitive enough to consistently detect the specified hypothetical effect size",
    effectSize = "You have chosen to calculate the minimum hypothetical effect size for which the chosen design will have the specified sensitivity",
    power      = "You have chosen to calculate the sensitivity of the chosen design for detecting the specified effect size",
    ""
  )
  sprintf(
    "The purpose of a *power analysis* is to evaluate the sensitivity of a design and test. %s when using *%s*.",
    mid, test_names[[test]] %||% test
  )
}

.pwr_build_main_table <- function(report, core) {
  calc <- core$calculation
  footnotes <- character(0)

  if (calc == "sampleSize") {
    p_str <- if (round(core$actual_power, 3L) >= 1) ">0.999" else .pwr_fmt_num3(core$actual_power)
    footnotes <- c(footnotes, sprintf(
      "Due to the rounding of the sample size, the actual power can deviate from the target power. Actual power: %s",
      p_str
    ))
  }

  if (core$is_prop) {
    p0_lbl <- if (core$is_two) "p\u2082" else "p\u2080"
    if (core$is_two) {
      all_cols <- list(
        n1    = jaspNg::jasp_col("n1", "N\u2081", "int"),
        n2    = jaspNg::jasp_col("n2", "N\u2082", "int"),
        p1    = jaspNg::jasp_col("p1", "p\u2081", "number"),
        p0    = jaspNg::jasp_col("p0", p0_lbl, "number"),
        es    = jaspNg::jasp_col("effectSize", "Cohen's |h|", "number"),
        power = jaspNg::jasp_col("power", "Power", "number"),
        alpha = jaspNg::jasp_col("alpha", "\u03B1", "number")
      )
      ord <- switch(calc,
        sampleSize = c("n1", "n2", "p1", "p0", "es", "power", "alpha"),
        effectSize = c("p1", "es", "n1", "n2", "p0", "power", "alpha"),
        c("power", "n1", "n2", "p1", "p0", "es", "alpha")
      )
      computed_n <- if (calc %in% c("sampleSize", "effectSize")) 2L else 1L
      row <- list(n1 = core$n1, n2 = core$n2, p1 = core$p1, p0 = core$p0,
                  effectSize = core$es, power = core$target_power, alpha = core$alpha)
    } else {
      all_cols <- list(
        n     = jaspNg::jasp_col("sampleSize", "N", "int"),
        p1    = jaspNg::jasp_col("p1", "p\u2081", "number"),
        p0    = jaspNg::jasp_col("p0", p0_lbl, "number"),
        es    = jaspNg::jasp_col("effectSize", "Cohen's |h|", "number"),
        power = jaspNg::jasp_col("power", "Power", "number"),
        alpha = jaspNg::jasp_col("alpha", "\u03B1", "number")
      )
      ord <- switch(calc,
        sampleSize = c("n", "p1", "p0", "es", "power", "alpha"),
        effectSize = c("p1", "es", "n", "p0", "power", "alpha"),
        c("power", "n", "p1", "p0", "es", "alpha")
      )
      computed_n <- if (calc == "effectSize") 2L else 1L
      row <- list(sampleSize = core$n1, p1 = core$p1, p0 = core$p0,
                  effectSize = core$es, power = core$target_power, alpha = core$alpha)
    }
  } else {
    es_lbl <- if (core$is_var) "Variance ratio (\u03C1)" else "Cohen's |\u03B4|"
    if (core$is_two) {
      all_cols <- list(
        n1    = jaspNg::jasp_col("n1", "N\u2081", "int"),
        n2    = jaspNg::jasp_col("n2", "N\u2082", "int"),
        es    = jaspNg::jasp_col("effectSize", es_lbl, "number"),
        power = jaspNg::jasp_col("power", "Power", "number"),
        alpha = jaspNg::jasp_col("alpha", "\u03B1", "number")
      )
      ord <- switch(calc,
        sampleSize = c("n1", "n2", "es", "power", "alpha"),
        effectSize = c("es", "n1", "n2", "power", "alpha"),
        c("power", "n1", "n2", "es", "alpha")
      )
      computed_n <- if (calc == "sampleSize") 2L else 1L
      row <- list(n1 = core$n1, n2 = core$n2, effectSize = core$es,
                  power = core$target_power, alpha = core$alpha)
    } else {
      all_cols <- list(
        n     = jaspNg::jasp_col("sampleSize", "N", "int"),
        es    = jaspNg::jasp_col("effectSize", es_lbl, "number"),
        power = jaspNg::jasp_col("power", "Power", "number"),
        alpha = jaspNg::jasp_col("alpha", "\u03B1", "number")
      )
      ord <- switch(calc,
        sampleSize = c("n", "es", "power", "alpha"),
        effectSize = c("es", "n", "power", "alpha"),
        c("power", "n", "es", "alpha")
      )
      computed_n <- 1L
      row <- list(sampleSize = core$n1, effectSize = core$es,
                  power = core$target_power, alpha = core$alpha)
    }
  }

  cols <- lapply(seq_along(ord), function(i) {
    col <- all_cols[[ord[i]]]
    if (i > computed_n) col$overtitle <- "User Defined"
    col
  })

  report$table(
    id        = "a_priori_power",
    title     = "A Priori Power Analysis",
    columns   = cols,
    rows      = list(row),
    footnotes = footnotes
  )
}

.pwr_build_sensitivity_table <- function(report, core) {
  pe <- core$probs_es
  if (length(pe) != 3L || any(!is.finite(pe))) return(invisible(NULL))

  sym <- .pwr_es_symbol(core$test)
  if (core$is_var) {
    less_dir <- (core$alt == "less") || (core$alt == "two.sided" && core$es < 1)
    s1 <- if (less_dir) ">" else "<"
    s2 <- if (less_dir) "\u2265" else "\u2264"
    s3 <- if (less_dir) "\u2264" else "\u2265"
    es_txt <- c(
      sprintf("1 %s %s %s %s", s1, sym, s2, .pwr_fmt_num3(pe[1L])),
      sprintf("%s %s %s %s %s", .pwr_fmt_num3(pe[1L]), s1, sym, s2, .pwr_fmt_num3(pe[2L])),
      sprintf("%s %s %s %s %s", .pwr_fmt_num3(pe[2L]), s1, sym, s2, .pwr_fmt_num3(pe[3L])),
      sprintf("%s %s %s", sym, s3, .pwr_fmt_num3(pe[3L]))
    )
    tbl_title <- "Power by Variance Ratio"
    col_title <- sprintf("True variance ratio (%s)", sym)
  } else {
    es_txt <- c(
      sprintf("0 < %s \u2264 %s", sym, .pwr_fmt_num3(pe[1L])),
      sprintf("%s < %s \u2264 %s", .pwr_fmt_num3(pe[1L]), sym, .pwr_fmt_num3(pe[2L])),
      sprintf("%s < %s \u2264 %s", .pwr_fmt_num3(pe[2L]), sym, .pwr_fmt_num3(pe[3L])),
      sprintf("%s \u2265 %s", sym, .pwr_fmt_num3(pe[3L]))
    )
    tbl_title <- "Power by Effect Size"
    col_title <- "True effect size"
  }

  pows <- c("\u226450%", "50% \u2013 80%", "80% \u2013 95%", "\u226595%")
  descs <- c("Likely miss", "Good chance of missing", "Probably detect", "Almost surely detect")
  rows <- lapply(seq_len(4L), function(i) list(es = es_txt[i], power = pows[i], desc = descs[i]))

  report$table(
    id      = "power_by_effect_size_table",
    title   = tbl_title,
    columns = list(
      jaspNg::jasp_col("es", col_title, "string"),
      jaspNg::jasp_col("power", "Power to detect", "string"),
      jaspNg::jasp_col("desc", "Description", "string")
    ),
    rows    = rows
  )
}

# ── Exported Analysis: Power ──────────────────────────────────────────────────

#' Classical Power Analysis (NEO R NG, powered by `pwr`).
#' @export
Power <- jaspNg::jasp_analysis(
  "Power",
  options    = PowerOptions,
  input_mode = "none"
) %jasp% function(opts) {
  report <- jaspNg::jasp_report()

  err <- .pwr_validate_inputs(opts)
  if (!is.null(err)) {
    report$callout("power_validation_error", err, level = "error", title = "Invalid Input")
    return(report)
  }

  if (isTRUE(opts$text)) {
    report$text("power_intro", .pwr_intro_markdown(opts$test, opts$calculation), title = "Introduction")
  }

  core <- tryCatch(
    pwr_core_step(
      test                  = opts$test,
      calculation           = opts$calculation,
      effect_size           = opts$effect_size,
      variance_ratio        = opts$variance_ratio,
      baseline_proportion   = opts$baseline_proportion,
      comparison_proportion = opts$comparison_proportion,
      power                 = opts$power,
      alpha                 = opts$alpha,
      sample_size           = opts$sample_size,
      sample_size_ratio     = opts$sample_size_ratio,
      alternative           = opts$alternative,
      effect_direction      = opts$effect_direction
    ),
    error = function(e) e
  )

  if (inherits(core, "error")) {
    report$callout(
      "power_compute_error",
      paste("Unable to compute the power results:", .pwr_clean_error(core)),
      level = "error",
      title = "Power Computation Failed"
    )
    return(report)
  }

  .pwr_build_main_table(report, core)

  if (isTRUE(opts$text)) {
    .pwr_build_sensitivity_table(report, core)
  }

  dims <- .pwr_plot_dims(opts$plot_width, opts$plot_height, 480L, 350L)

  if (isTRUE(opts$power_contour)) {
    grid <- tryCatch(pwr_contour_step(core), error = function(e) e)
    if (inherits(grid, "error")) {
      report$callout("power_contour_error", .pwr_clean_error(grid), level = "warning", title = "Power Contour")
    } else {
      report$plot(
        "power_contour",
        "Power Contour",
        .pwr_plot_contour(grid, opts$test, width = dims$width, height = dims$height),
        width = dims$width, height = dims$height
      )
      if (isTRUE(opts$text)) {
        report$text(
          "power_contour_text",
          "The power contour plot shows how the sensitivity of the test changes with the hypothetical effect size and the sample sizes in the design. The dashed lines and point mark the specified design."
        )
      }
    }
  }

  if (isTRUE(opts$power_by_effect_size)) {
    ces <- tryCatch(pwr_curve_es_step(core), error = function(e) e)
    if (inherits(ces, "error")) {
      report$callout("power_curve_es_error", .pwr_clean_error(ces), level = "warning", title = "Power Curve by Effect Size")
    } else {
      report$plot(
        "power_curve_es",
        "Power Curve by Effect Size",
        .pwr_plot_curve_es(ces, opts$test, width = dims$width, height = dims$height),
        width = dims$width, height = dims$height
      )
      if (isTRUE(opts$text)) {
        report$text(
          "power_curve_es_text",
          sprintf(
            "The power curve shows how statistical power increases with effect size (%s = %s achieves power %s at \u03B1 = %s).",
            .pwr_es_symbol(opts$test), .pwr_fmt_num3(core$es), .pwr_fmt_num3(core$actual_power), .pwr_fmt_sig4(core$alpha)
          )
        )
      }
    }
  }

  if (isTRUE(opts$power_by_sample_size)) {
    cn <- tryCatch(pwr_curve_n_step(core), error = function(e) e)
    if (inherits(cn, "error")) {
      report$callout("power_curve_n_error", .pwr_clean_error(cn), level = "warning", title = "Power Curve by N")
    } else {
      report$plot(
        "power_curve_n",
        "Power Curve by N",
        .pwr_plot_curve_n(cn, opts$test, log_x = isTRUE(opts$log_sample_size), width = dims$width, height = dims$height),
        width = dims$width, height = dims$height
      )
      if (isTRUE(opts$text)) {
        report$text(
          "power_curve_n_text",
          sprintf(
            "The power curve by sample size illustrates how sensitivity increases with N (N = %d achieves power %s).",
            core$n1, .pwr_fmt_num3(core$actual_power)
          )
        )
      }
    }
  }

  if (isTRUE(opts$power_demonstration)) {
    demo <- tryCatch(pwr_demo_step(core), error = function(e) e)
    if (inherits(demo, "error")) {
      report$callout("power_demo_error", .pwr_clean_error(demo), level = "warning", title = "Power Demonstration")
    } else {
      report$plot(
        "power_demonstration",
        "Power Demonstration",
        .pwr_plot_demonstration(demo, opts$test, width = dims$width, height = min(dims$height, 320L)),
        width = dims$width, height = min(dims$height, 320L)
      )
      if (isTRUE(opts$text)) {
        report$text(
          "power_demonstration_text",
          sprintf(
            "The figure shows the sampling distributions under the null hypothesis (H\u2080) and the alternative hypothesis (H\u2081) with vertical dashed critical thresholds at \u03B1 = %s (power = %s).",
            .pwr_fmt_sig4(core$alpha), .pwr_fmt_num3(core$actual_power)
          )
        )
      }
    }
  }

  if (isTRUE(opts$save_dataset)) {
    syn <- tryCatch(
      pwr_synthetic_dataset_step(
        core                       = core,
        first_group_mean           = opts$first_group_mean,
        second_group_mean          = opts$second_group_mean,
        test_value                 = opts$test_value,
        first_group_sd             = opts$first_group_sd,
        population_sd              = opts$population_sd,
        second_group_sd            = opts$second_group_sd,
        effect_direction_synthetic = opts$effect_direction_synthetic_dataset,
        set_seed                   = opts$set_seed,
        seed                       = opts$seed
      ),
      error = function(e) e
    )
    if (inherits(syn, "error")) {
      report$callout("synthetic_dataset_error", .pwr_clean_error(syn), level = "warning", title = "Synthetic Dataset")
    } else {
      ds_title <- trimws(as.character(opts$save_path %||% "")[1L])
      if (!nzchar(ds_title)) ds_title <- "Synthetic Power Dataset"

      report$output_dataset(
        key          = "synthetic_dataset",
        title        = ds_title,
        data         = syn$dataset,
        description  = sprintf("Synthetic dataset generated by Power (%s, N = %d)", opts$test, nrow(syn$dataset)),
        column_types = syn$column_types
      )

      report$table(
        id        = "synthetic_characteristics",
        title     = "Synthetic Dataset Characteristics",
        columns   = syn$char_cols,
        rows      = list(syn$char_row),
        footnotes = sprintf("Generated as workspace dataset '%s'.", ds_title)
      )

      es_lbl <- if (core$is_var) "Variance ratio (\u03C1)" else if (core$is_prop) "Cohen's |h|" else "Cohen's |\u03B4|"
      report$table(
        id      = "synthetic_posthoc_power",
        title   = "Post Hoc Power Analysis",
        columns = list(
          jaspNg::jasp_col("es", es_lbl, "number"),
          jaspNg::jasp_col("alt", "Alternative hypothesis", "string"),
          jaspNg::jasp_col("power", "Power", "number"),
          jaspNg::jasp_col("alpha", "\u03B1", "number")
        ),
        rows    = list(list(
          es    = syn$es_out,
          alt   = .pwr_alt_label(syn$alt_eff),
          power = syn$power_out,
          alpha = core$alpha
        ))
      )
    }
  }

  report
}
