# Analysis 3: Fixed Bayes Factor Design (`BayesFactorDesign`) powered by `bfpwr (>= 0.3)`.
# Hybrid `input_mode = "multi"`: runs with 0 datasets (`dataset_ids = []`) AND with an
# open D11 `_end` dataset for Observed Data Analysis!
# NEVER calls `plot.power.bftest()`.

# ── bfpwr Fixed-Design Primitives ─────────────────────────────────────────────

.bfd_smallest_n <- function(s) {
  min_n <- if (s$isBinomial) 1L else 2L
  if (s$isIndependentSamples && s$isTTest) {
    while (.bf_n2(s, min_n) <= 1L) min_n <- min_n + 1L
  }
  as.integer(min_n)
}

.bfd_min_search_n <- function(s) {
  as.integer(max(ceiling(s$minimumSampleSize), .bfd_smallest_n(s)))
}

.bfd_eval_prob <- function(s, n1, target, under = "h1", design_mean = NULL, design_sd = NULL) {
  k <- .bf_event_k(s, target)
  lt <- .bf_lower_tail(target)

  if (s$isBinomial) {
    d_args <- if (is.null(design_mean)) .bf_bin_design_args(s, under = under) else list(dp = design_mean)
    return(do.call(
      bfpwr::pbinbf01,
      c(list(k = k, n = n1, p0 = s$nullProportion, type = s$binomialTestType,
             a = s$analysisPriorSuccesses, b = s$analysisPriorFailures, lower.tail = lt),
        d_args)
    ))
  }

  if (is.null(design_mean)) {
    dp <- .bf_cont_design_prior(s, under)
    design_mean <- dp$mean
    design_sd <- dp$sd
  } else if (is.null(design_sd)) {
    design_sd <- .bf_cont_design_prior(s, under)$sd
  }

  if (s$isZTest) {
    usd <- .bf_z_usd(s)
    if (s$analysisPriorDistribution %in% c("point", "normal")) {
      return(bfpwr::pbf01(
        k = k, n = n1, usd = usd, null = s$nullValue,
        pm = .bf_z_pm(s), psd = .bf_z_psd(s),
        dpm = design_mean, dpsd = design_sd,
        lower.tail = lt, alternative = .bf_z_alt(s)
      ))
    }
    return(bfpwr::pnmbf01(
      k = k, n = n1, usd = usd, null = s$nullValue,
      psd = .bf_moment_spread(s),
      dpm = design_mean, dpsd = design_sd,
      lower.tail = lt, alternative = .bf_z_alt(s)
    ))
  }

  args <- list(
    k = k, null = s$nullValue, plocation = s$tPriorLocation, pscale = s$tPriorScale,
    pdf = .bf_t_df(s), dpm = design_mean, dpsd = design_sd,
    type = s$testType, alternative = s$alternative,
    lower.tail = lt, drange = .bf_t_search_range(s)
  )
  if (s$isIndependentSamples) {
    args$n1 <- n1; args$n2 <- .bf_n2(s, n1)
  } else {
    args$n <- n1
  }
  do.call(bfpwr::ptbf01, args)
}

.bfd_find_n <- function(s, target, under) {
  min_n <- .bfd_min_search_n(s)
  max_n <- as.integer(ceiling(s$maximumSampleSize))
  tp <- .bf_target_power(s, target)
  not_reached <- "Target conclusive evidence probability is not reached within the selected sample-size range."

  if (.bfd_eval_prob(s, min_n, target = target, under = under) >= tp) {
    if (!s$isBinomial) return(min_n)
    ns <- seq.int(min_n, min(min_n + 10L, max_n))
    ps <- vapply(ns, function(ni) .bfd_eval_prob(s, ni, target = target, under = under), numeric(1L))
    below <- ns[ps < tp]
    if (length(below) == 0L) return(min_n)
    min_n <- max(below)
  }

  nrange <- c(min_n, max_n)
  k <- .bf_event_k(s, target)
  lt <- .bf_lower_tail(target)

  n_sol <- try({
    if (s$isBinomial) {
      do.call(
        bfpwr::nbinbf01,
        c(list(k = k, power = tp, p0 = s$nullProportion, type = s$binomialTestType,
               a = s$analysisPriorSuccesses, b = s$analysisPriorFailures,
               lower.tail = lt, nrange = nrange),
          .bf_bin_design_args(s, under = under))
      )
    } else if (s$isZTest && s$analysisPriorDistribution %in% c("point", "normal")) {
      dp <- .bf_cont_design_prior(s, under)
      bfpwr::nbf01(
        k = k, power = tp, usd = .bf_z_usd(s), null = s$nullValue,
        pm = .bf_z_pm(s), psd = .bf_z_psd(s), dpm = dp$mean, dpsd = dp$sd,
        nrange = nrange, lower.tail = lt, analytical = FALSE, alternative = .bf_z_alt(s)
      )
    } else if (s$isZTest) {
      dp <- .bf_cont_design_prior(s, under)
      bfpwr::nnmbf01(
        k = k, power = tp, usd = .bf_z_usd(s), null = s$nullValue,
        psd = .bf_moment_spread(s), dpm = dp$mean, dpsd = dp$sd,
        nrange = nrange, lower.tail = lt, alternative = .bf_z_alt(s)
      )
    } else {
      dp <- .bf_cont_design_prior(s, under)
      bfpwr::ntbf01(
        k = k, power = tp, null = s$nullValue, plocation = s$tPriorLocation,
        pscale = s$tPriorScale, pdf = .bf_t_df(s), type = s$testType,
        alternative = s$alternative, dpm = dp$mean, dpsd = dp$sd,
        lower.tail = lt, nrange = nrange,
        ratio = if (s$isIndependentSamples) s$sampleSizeAllocationRatio else 1.0,
        drange = .bf_t_search_range(s)
      )
    }
  }, silent = TRUE)

  if (inherits(n_sol, "try-error") || length(n_sol) != 1L || !is.finite(n_sol) || n_sol > max_n) {
    if (.bfd_eval_prob(s, max_n, target = target, under = under) < tp || !inherits(n_sol, "try-error")) {
      stop(not_reached)
    }
    stop(.pwr_clean_error(n_sol))
  }
  as.integer(max(ceiling(n_sol), min_n))
}

.bfd_outcome_at_n <- function(s, n1, under) {
  alt_p <- .bfd_eval_prob(s, n1 = n1, target = "h1", under = under)
  null_p <- .bfd_eval_prob(s, n1 = n1, target = "h0", under = under)
  c(
    null        = .pwr_clamp_prob(null_p),
    undecided   = .pwr_clamp_prob(1.0 - alt_p - null_p),
    alternative = .pwr_clamp_prob(alt_p)
  )
}

# ── Cached Compute Steps ──────────────────────────────────────────────────────

bfd_core_step <- jaspNg::jasp_step(cache = "auto") %jasp% function(s) {
  .pwr_with_null_device({
    targets <- c("h1", "h0")
    res_list <- lapply(targets, function(tgt) {
      out <- try({
        n1 <- if (s$calculationTarget == "sampleSize") .bfd_find_n(s, tgt, tgt) else as.integer(s$sampleSize)
        if (s$isIndependentSamples && s$isTTest && .bf_n2(s, n1) <= 1L) {
          stop("The sample-size ratio leads to a second-group sample size smaller than 2.")
        }
        list(
          under       = tgt,
          target      = tgt,
          n1          = as.integer(n1),
          n2          = .bf_n2(s, n1),
          probability = as.numeric(.bfd_eval_prob(s, n1, target = tgt, under = tgt)),
          error       = ""
        )
      }, silent = TRUE)
      if (inherits(out, "try-error")) {
        list(under = tgt, target = tgt, n1 = NA_integer_, n2 = NA_integer_,
             probability = NA_real_, error = .pwr_clean_error(out))
      } else {
        out
      }
    })
    names(res_list) <- targets

    n1_h1 <- res_list$h1$n1
    n1_h0 <- res_list$h0$n1
    errs <- vapply(res_list, `[[`, character(1L), "error")
    errs <- errs[nzchar(errs)]
    comb_ok <- !(identical(s$calculationTarget, "sampleSize") && length(errs) > 0L) &&
      (!is.na(n1_h1) || !is.na(n1_h0))
    comb_n1 <- if (comb_ok) as.integer(max(c(n1_h1, n1_h0), na.rm = TRUE)) else NA_integer_

    # Pre-evaluate outcomes at all distinct candidate sample sizes so toggling sampleSizeBasis hits CAS!
    cand_ns <- unique(na.omit(c(n1_h1, n1_h0, comb_n1)))
    outcomes_by_n <- list()
    for (nv in cand_ns) {
      key <- as.character(nv)
      outcomes_by_n[[key]] <- list(
        h1 = tryCatch(.bfd_outcome_at_n(s, nv, "h1"), error = function(e) c(null = NA_real_, undecided = NA_real_, alternative = NA_real_)),
        h0 = tryCatch(.bfd_outcome_at_n(s, nv, "h0"), error = function(e) c(null = NA_real_, undecided = NA_real_, alternative = NA_real_))
      )
    }

    list(
      n1            = comb_n1,
      n2            = if (is.na(comb_n1)) NA_integer_ else .bf_n2(s, comb_n1),
      h1            = res_list$h1,
      h0            = res_list$h0,
      targetErrors  = errs,
      outcomes_by_n = outcomes_by_n
    )
  })
}

bfd_sample_size_curve_step <- jaspNg::jasp_step(cache = "auto") %jasp% function(s, core, curve_points, log_axis) {
  .pwr_with_null_device({
    min_n <- if (identical(s$calculationTarget, "sampleSize")) .bfd_min_search_n(s) else .bfd_smallest_n(s)
    cand <- c(core$h1$n1, core$h0$n1)
    max_n <- if (identical(s$calculationTarget, "sampleSize")) {
      min(s$maximumSampleSize, max(c(cand * 2, min_n + 20, 50), na.rm = TRUE))
    } else {
      max(s$sampleSize * 2, min_n + 20, 50)
    }
    pts <- max(10L, min(200L, as.integer(curve_points)))
    n_vals <- if (isTRUE(log_axis)) {
      unique(as.integer(ceiling(exp(seq(log(min_n), log(max_n), length.out = pts)))))
    } else {
      unique(as.integer(ceiling(seq(min_n, max_n, length.out = pts))))
    }
    n_vals <- n_vals[n_vals >= min_n]

    rows <- list()
    for (u in c("h1", "h0")) {
      jaspNg::jasp_check_cancelled()
      p_conc <- .bfd_eval_prob(s, n_vals, target = u, under = u)
      other <- if (u == "h1") "h0" else "h1"
      p_misl <- .bfd_eval_prob(s, n_vals, target = other, under = u)
      rows[[length(rows) + 1L]] <- data.frame(
        n = n_vals, probability = .pwr_clamp_prob(p_conc),
        under = .bf_under_label(u), outcome = "Conclusive", stringsAsFactors = FALSE
      )
      rows[[length(rows) + 1L]] <- data.frame(
        n = n_vals, probability = .pwr_clamp_prob(p_misl),
        under = .bf_under_label(u), outcome = "Misleading", stringsAsFactors = FALSE
      )
    }
    list(
      data   = do.call(rbind, rows),
      xLabel = if (s$isIndependentSamples) "Sample size (group 1)" else "Sample size"
    )
  })
}

bfd_effect_size_curve_step <- jaspNg::jasp_step(cache = "auto") %jasp% function(s, n1_h1, n1_h0, curve_points) {
  .pwr_with_null_device({
    pts <- max(10L, min(200L, as.integer(curve_points)))
    if (s$isBinomial) {
      grid_x <- seq(0.01, 0.99, length.out = pts)
      x_field <- "proportion"
      x_label <- "Design proportion"
      x_dom <- c(0.0, 1.0)
    } else {
      d0 <- .bf_cont_design_prior(s, "h0")
      d1 <- .bf_cont_design_prior(s, "h1")
      anchors <- c(s$nullValue, d0$mean, d1$mean)
      if (s$isZTest && s$analysisPriorDistribution == "point") {
        anchors <- c(anchors, .bf_z_pm(s))
        sp <- max(d0$sd, d1$sd, abs(diff(range(anchors))), 0.25)
      } else if (s$isZTest && s$analysisPriorDistribution == "normal") {
        anchors <- c(anchors, .bf_z_pm(s))
        sp <- max(.bf_z_psd(s), d0$sd, d1$sd, abs(diff(range(anchors))), 0.25)
      } else if (s$isZTest) {
        anchors <- c(anchors, s$nullValue + c(-1, 1) * .bf_moment_mode(s))
        sp <- max(.bf_moment_spread(s), d0$sd, d1$sd, abs(diff(range(anchors))), 0.25)
      } else {
        anchors <- c(anchors, s$tPriorLocation)
        sp <- max(s$tPriorScale, d0$sd, d1$sd, abs(diff(range(anchors))), 0.25)
      }
      x_dom <- c(min(anchors) - 1.5 * sp, max(anchors) + 1.5 * sp)
      grid_x <- seq(x_dom[1L], x_dom[2L], length.out = pts)
      x_field <- "effect"
      x_label <- if (d1$distribution == "point") "Design prior location" else "Design prior mean"
    }

    n_map <- list(h1 = n1_h1, h0 = n1_h0)
    rows <- list()
    for (u in c("h1", "h0")) {
      nv <- n_map[[u]]
      if (length(nv) != 1L || !is.finite(nv)) next
      jaspNg::jasp_check_cancelled()
      other <- if (u == "h1") "h0" else "h1"
      p_conc <- .bfd_eval_prob(s, n1 = nv, target = u, under = u, design_mean = grid_x)
      p_misl <- .bfd_eval_prob(s, n1 = nv, target = other, under = u, design_mean = grid_x)
      df1 <- data.frame(probability = .pwr_clamp_prob(p_conc), under = .bf_under_label(u), outcome = "Conclusive", stringsAsFactors = FALSE)
      df1[[x_field]] <- grid_x
      df2 <- data.frame(probability = .pwr_clamp_prob(p_misl), under = .bf_under_label(u), outcome = "Misleading", stringsAsFactors = FALSE)
      df2[[x_field]] <- grid_x
      rows[[length(rows) + 1L]] <- df1
      rows[[length(rows) + 1L]] <- df2
    }

    list(
      data    = if (length(rows) > 0L) do.call(rbind, rows) else NULL,
      xField  = x_field,
      xLabel  = x_label,
      xDomain = x_dom
    )
  })
}

# ── R Code & Report Builders ──────────────────────────────────────────────────

.bfd_build_r_code <- function(s) {
  calls <- vapply(c("h1", "h0"), function(tgt) {
    pref <- if (tgt == "h1") "# Plan for evidence for H1" else "# Plan for evidence for H0"
    k <- .bf_event_k(s, tgt)
    lt <- .bf_lower_tail(tgt)
    is_ss <- identical(s$calculationTarget, "sampleSize")
    nrange <- c(.bfd_min_search_n(s), as.integer(ceiling(s$maximumSampleSize)))

    call_txt <- if (s$isBinomial) {
      d_args <- .bf_bin_design_args(s, tgt)
      if (is_ss) {
        .pwr_format_r_call("bfpwr::nbinbf01", c(
          list(k = k, power = .bf_target_power(s, tgt), p0 = s$nullProportion, type = s$binomialTestType,
               a = s$analysisPriorSuccesses, b = s$analysisPriorFailures, lower.tail = lt, nrange = nrange),
          d_args
        ))
      } else {
        .pwr_format_r_call("bfpwr::pbinbf01", c(
          list(k = k, n = s$sampleSize, p0 = s$nullProportion, type = s$binomialTestType,
               a = s$analysisPriorSuccesses, b = s$analysisPriorFailures, lower.tail = lt),
          d_args
        ))
      }
    } else if (s$isZTest) {
      dp <- .bf_cont_design_prior(s, tgt)
      if (s$analysisPriorDistribution %in% c("point", "normal")) {
        if (is_ss) {
          .pwr_format_r_call("bfpwr::nbf01", list(
            k = k, power = .bf_target_power(s, tgt), usd = .bf_z_usd(s), null = s$nullValue,
            pm = .bf_z_pm(s), psd = .bf_z_psd(s), dpm = dp$mean, dpsd = dp$sd,
            nrange = nrange, lower.tail = lt, analytical = FALSE, alternative = .bf_z_alt(s)
          ))
        } else {
          .pwr_format_r_call("bfpwr::pbf01", list(
            k = k, n = s$sampleSize, usd = .bf_z_usd(s), null = s$nullValue,
            pm = .bf_z_pm(s), psd = .bf_z_psd(s), dpm = dp$mean, dpsd = dp$sd,
            lower.tail = lt, alternative = .bf_z_alt(s)
          ))
        }
      } else if (is_ss) {
        .pwr_format_r_call("bfpwr::nnmbf01", list(
          k = k, power = .bf_target_power(s, tgt), usd = .bf_z_usd(s), null = s$nullValue,
          psd = .bf_moment_spread(s), dpm = dp$mean, dpsd = dp$sd,
          nrange = nrange, lower.tail = lt, alternative = .bf_z_alt(s)
        ))
      } else {
        .pwr_format_r_call("bfpwr::pnmbf01", list(
          k = k, n = s$sampleSize, usd = .bf_z_usd(s), null = s$nullValue,
          psd = .bf_moment_spread(s), dpm = dp$mean, dpsd = dp$sd,
          lower.tail = lt, alternative = .bf_z_alt(s)
        ))
      }
    } else {
      dp <- .bf_cont_design_prior(s, tgt)
      if (is_ss) {
        .pwr_format_r_call("bfpwr::ntbf01", list(
          k = k, power = .bf_target_power(s, tgt), null = s$nullValue,
          plocation = s$tPriorLocation, pscale = s$tPriorScale, pdf = .bf_t_df(s),
          type = s$testType, alternative = s$alternative, dpm = dp$mean, dpsd = dp$sd,
          lower.tail = lt, nrange = nrange,
          ratio = if (s$isIndependentSamples) s$sampleSizeAllocationRatio else 1.0,
          drange = .bf_t_search_range(s)
        ))
      } else {
        n_args <- if (s$isIndependentSamples) list(n1 = s$sampleSize, n2 = .bf_n2(s, s$sampleSize)) else list(n = s$sampleSize)
        .pwr_format_r_call("bfpwr::ptbf01", c(
          list(k = k), n_args,
          list(null = s$nullValue, plocation = s$tPriorLocation, pscale = s$tPriorScale,
               pdf = .bf_t_df(s), dpm = dp$mean, dpsd = dp$sd, type = s$testType,
               alternative = s$alternative, lower.tail = lt, drange = .bf_t_search_range(s))
        ))
      }
    }
    paste(pref, call_txt, sep = "\n")
  }, character(1L))
  paste(calls, collapse = "\n\n")
}

.bfd_resolve_n1_for_basis <- function(s, core, basis, under) {
  if (!identical(s$calculationTarget, "sampleSize")) return(core$n1)
  bt <- .bf_basis_target(basis, under)
  if (is.null(bt)) return(core$n1)
  core[[bt]]$n1
}

# ── Exported Analysis: BayesFactorDesign ──────────────────────────────────────

#' Fixed Bayes Factor Design Analysis (NEO R NG, powered by `bfpwr >= 0.3`).
#' @export
BayesFactorDesign <- jaspNg::jasp_analysis(
  "BayesFactorDesign",
  options    = BayesFactorDesignOptions,
  input_mode = "multi"
) %jasp% function(datasets, opts) {
  report <- jaspNg::jasp_report()
  data <- .pwr_first_dataset(datasets)

  s <- .bf_prepare_base_settings(opts, sequential = FALSE)
  s$sampleSize        <- as.integer(opts$sample_size)
  s$minimumSampleSize <- as.integer(opts$minimum_sample_size)
  s$maximumSampleSize <- as.integer(opts$maximum_sample_size)
  s$n1                <- s$sampleSize

  core <- tryCatch(bfd_core_step(s), error = function(e) e)
  if (inherits(core, "error")) {
    report$callout("bfd_error", paste("Unable to compute Bayes factor design:", .pwr_clean_error(core)),
                   level = "error", title = "Bayes Factor Design")
    return(report)
  }

  basis <- opts$sample_size_basis
  n1_h1 <- .bfd_resolve_n1_for_basis(s, core, basis, "h1")
  n1_h0 <- .bfd_resolve_n1_for_basis(s, core, basis, "h0")
  out_h1 <- if (is.finite(n1_h1)) core$outcomes_by_n[[as.character(n1_h1)]]$h1 else c(null = NA_real_, undecided = NA_real_, alternative = NA_real_)
  out_h0 <- if (is.finite(n1_h0)) core$outcomes_by_n[[as.character(n1_h0)]]$h0 else c(null = NA_real_, undecided = NA_real_, alternative = NA_real_)

  # 1. Design Summary Table
  if (isTRUE(opts$design_summary)) {
    is_ss <- identical(s$calculationTarget, "sampleSize")
    cols <- list(
      jaspNg::jasp_col("under", "Design Prior", "string"),
      jaspNg::jasp_col("evidenceThreshold", "Evidence Threshold", "string", overtitle = "User Defined")
    )
    if (is_ss) cols[[length(cols) + 1L]] <- jaspNg::jasp_col("targetProbability", "Target Probability", "number", overtitle = "User Defined")
    ot_n <- if (is_ss) "Computed" else "User Defined"
    if (s$isIndependentSamples) {
      cols[[length(cols) + 1L]] <- jaspNg::jasp_col("n1", "N\u2081", "int", overtitle = ot_n)
      cols[[length(cols) + 1L]] <- jaspNg::jasp_col("n2", "N\u2082", "int", overtitle = ot_n)
    } else {
      cols[[length(cols) + 1L]] <- jaspNg::jasp_col("n", "N", "int", overtitle = ot_n)
    }
    cols[[length(cols) + 1L]] <- jaspNg::jasp_col("probability", "Achieved Probability", "number", overtitle = "Computed")

    mk_row <- function(u, nv, ach_p) {
      rw <- list(under = .bf_under_label(u), evidenceThreshold = .bf_threshold_label(s, u))
      if (is_ss) rw$targetProbability <- .bf_target_power(s, u)
      if (s$isIndependentSamples) {
        rw$n1 <- if (is.finite(nv)) as.integer(nv) else NA_integer_
        rw$n2 <- if (is.finite(nv)) .bf_n2(s, nv) else NA_integer_
      } else {
        rw$n <- if (is.finite(nv)) as.integer(nv) else NA_integer_
      }
      rw$probability <- ach_p
      rw
    }

    fns <- character(0)
    if (length(core$targetErrors) > 0L) {
      for (nm in names(core$targetErrors)) {
        fns <- c(fns, sprintf("%s: %s", .bf_under_label(nm), core$targetErrors[[nm]]))
      }
    }
    if (is_ss) {
      fns <- c(fns, "Due to rounding of the sample size, Pr(Conclusive Evidence) can deviate from the target probability.")
      if (is.finite(core$n1)) {
        fns <- c(fns, if (s$isIndependentSamples) {
          sprintf("To satisfy both design priors in a single fixed design, use N\u2081 = %d and N\u2082 = %d (total N = %d).",
                  core$n1, core$n2, core$n1 + core$n2)
        } else {
          sprintf("To satisfy both design priors in a single fixed design, use N = %d.", core$n1)
        })
      }
    }
    if (isTRUE(opts$explanatory_text)) {
      fns <- c(fns, "Achieved probabilities give the probability of obtaining conclusive evidence when data are generated under the corresponding design prior.")
    }

    report$table(
      id        = "bfd_design_summary",
      title     = "Bayes Factor Design",
      columns   = cols,
      rows      = list(
        mk_row("h1", n1_h1, unname(out_h1[["alternative"]])),
        mk_row("h0", n1_h0, unname(out_h0[["null"]]))
      ),
      footnotes = fns
    )
  }

  # 2. Evidence Probabilities Table
  if (isTRUE(opts$evidence_probabilities)) {
    ev_fns <- character(0)
    if (isTRUE(opts$explanatory_text)) {
      ev_fns <- c(ev_fns, "Rows condition on the design prior. Diagonal cells give conclusive evidence for the true hypothesis, off-diagonal cells give misleading evidence, and the middle column gives inconclusive evidence.")
    }
    report$table(
      id      = "bfd_evidence_probabilities",
      title   = "Bayes Factor Evidence Probabilities",
      columns = list(
        jaspNg::jasp_col("under", "Design Prior", "string"),
        jaspNg::jasp_col("null", "Evidence for H\u2080", "number"),
        jaspNg::jasp_col("undecided", "Inconclusive", "number"),
        jaspNg::jasp_col("alternative", "Evidence for H\u2081", "number")
      ),
      rows = list(
        list(under = "Under H\u2081", null = unname(out_h1[["null"]]), undecided = unname(out_h1[["undecided"]]), alternative = unname(out_h1[["alternative"]])),
        list(under = "Under H\u2080", null = unname(out_h0[["null"]]), undecided = unname(out_h0[["undecided"]]), alternative = unname(out_h0[["alternative"]]))
      ),
      footnotes = ev_fns
    )
  }

  # 3. Design Specification Table
  if (isTRUE(opts$design_specification)) {
    .bf_emit_specification_table(report, s, "bfd_design_specification", explanatory_text = opts$explanatory_text)
  }

  # 4. Prior Distribution Plots
  .bf_emit_prior_plots(report, s, opts, id_prefix = "bfd")

  # 5. Evidence Probabilities by Effect Size / Proportion Plot
  dims <- .pwr_plot_dims(opts$plot_width, opts$plot_height, 520L, 350L)
  if (isTRUE(opts$evidence_probabilities_by_effect_size)) {
    ec <- tryCatch(bfd_effect_size_curve_step(s, n1_h1, n1_h0, opts$curve_points), error = function(e) e)
    base_title <- if (s$isBinomial) "Evidence Probabilities by Proportion" else "Evidence Probabilities by Effect Size"
    if (inherits(ec, "error") || is.null(ec$data) || nrow(ec$data) == 0L) {
      report$callout("bfd_effect_curve_error", "Unable to compute evidence probability curve by effect size.",
                     level = "warning", title = base_title)
    } else if (isTRUE(opts$combine_h1_h0_figures)) {
      tlines <- if (s$calculationTarget == "sampleSize") c(.bf_target_power(s, "h1"), .bf_target_power(s, "h0")) else numeric(0)
      spec <- .bfd_plot_evidence_curve(
        ec$data, x_field = ec$xField, x_label = ec$xLabel, y_label = "Probability",
        log_x = FALSE, target_lines = tlines, show_points = FALSE, x_domain = ec$xDomain,
        legend_pos = opts$legend_position, palette = opts$color_palette,
        width = dims$width, height = dims$height
      )
      report$plot("bfd_evidence_by_effect", base_title, spec, width = dims$width, height = dims$height)
    } else {
      for (u in c("h1", "h0")) {
        sub_df <- ec$data[ec$data$under == .bf_under_label(u), , drop = FALSE]
        if (nrow(sub_df) == 0L) next
        tlines <- if (s$calculationTarget == "sampleSize") .bf_target_power(s, u) else numeric(0)
        spec <- .bfd_plot_evidence_curve(
          sub_df, x_field = ec$xField, x_label = ec$xLabel, y_label = "Probability",
          log_x = FALSE, target_lines = tlines, show_points = FALSE, x_domain = ec$xDomain,
          legend_pos = opts$legend_position, palette = opts$color_palette,
          width = dims$width, height = dims$height
        )
        report$plot(paste0("bfd_evidence_by_effect_", u),
                    sprintf("%s: %s", base_title, .bf_design_prior_under_label(u)),
                    spec, width = dims$width, height = dims$height)
      }
    }
  }

  # 6. Evidence Probabilities by Sample Size Plot
  if (isTRUE(opts$evidence_probabilities_by_sample_size)) {
    sc <- tryCatch(bfd_sample_size_curve_step(s, core, opts$curve_points, opts$log_sample_size_axis), error = function(e) e)
    base_title <- "Evidence Probabilities by Sample Size"
    if (inherits(sc, "error") || is.null(sc$data) || nrow(sc$data) == 0L) {
      report$callout("bfd_n_curve_error", "Unable to compute evidence probability curve by sample size.",
                     level = "warning", title = base_title)
    } else if (isTRUE(opts$combine_h1_h0_figures)) {
      tlines <- if (s$calculationTarget == "sampleSize") c(.bf_target_power(s, "h1"), .bf_target_power(s, "h0")) else numeric(0)
      spec <- .bfd_plot_evidence_curve(
        sc$data, x_field = "n", x_label = sc$xLabel, y_label = "Probability",
        log_x = isTRUE(opts$log_sample_size_axis), target_lines = tlines, show_points = FALSE,
        legend_pos = opts$legend_position, palette = opts$color_palette,
        width = dims$width, height = dims$height
      )
      report$plot("bfd_evidence_by_n", base_title, spec, width = dims$width, height = dims$height)
    } else {
      for (u in c("h1", "h0")) {
        sub_df <- sc$data[sc$data$under == .bf_under_label(u), , drop = FALSE]
        if (nrow(sub_df) == 0L) next
        tlines <- if (s$calculationTarget == "sampleSize") .bf_target_power(s, u) else numeric(0)
        spec <- .bfd_plot_evidence_curve(
          sub_df, x_field = "n", x_label = sc$xLabel, y_label = "Probability",
          log_x = isTRUE(opts$log_sample_size_axis), target_lines = tlines, show_points = FALSE,
          legend_pos = opts$legend_position, palette = opts$color_palette,
          width = dims$width, height = dims$height
        )
        report$plot(paste0("bfd_evidence_by_n_", u),
                    sprintf("%s: %s", base_title, .bf_design_prior_under_label(u)),
                    spec, width = dims$width, height = dims$height)
      }
    }
  }

  # 7. Observed Data Analysis (Summary Stats or D11 Dataset Columns)
  .bf_emit_observed_analysis(report, data, opts, s, id_prefix = "bfd", sequential = FALSE)

  # 8. Report Text
  if (isTRUE(opts$generate_report)) {
    latex <- isTRUE(opts$generate_report_latex_formatted_output)
    bf10_s <- if (latex) "$\\mathrm{BF}_{10}$" else "BF\u2081\u2080"
    bf01_s <- if (latex) "$\\mathrm{BF}_{01}$" else "BF\u2080\u2081"
    h1_s <- if (latex) "$H_1$" else "H\u2081"
    h0_s <- if (latex) "$H_0$" else "H\u2080"
    txt <- sprintf(
      "We performed a fixed Bayes factor design calculation for a %s using the bfpwr package. The evidence threshold for %s was %s >= %s and for %s was %s >= %s. Evaluated sample sizes were N = %s (%s) and N = %s (%s), achieving conclusive evidence probabilities Pr(%s | %s) %s and Pr(%s | %s) %s.",
      .bf_test_label(s$statisticalTest),
      h1_s, bf10_s, .pwr_fmt_sig4(s$conclusiveEvidenceThresholdH1),
      h0_s, bf01_s, .pwr_fmt_sig4(s$conclusiveEvidenceThresholdH0),
      if (is.finite(n1_h1)) as.character(n1_h1) else "NA", h1_s,
      if (is.finite(n1_h0)) as.character(n1_h0) else "NA", h0_s,
      .bf_threshold_label(s, "h1"), h1_s, .bf_fmt_report_prob(out_h1[["alternative"]]),
      .bf_threshold_label(s, "h0"), h0_s, .bf_fmt_report_prob(out_h0[["null"]])
    )
    report$text("bfd_report", txt, title = "Report", format = if (latex) "plain" else "markdown")
  }

  # 9. Copyable R Code
  if (isTRUE(opts$generate_r_code)) {
    report$code("bfd_r_code", .bfd_build_r_code(s), language = "r", title = "R Code")
  }

  report
}
