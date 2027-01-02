# Comprehensive Layers 0-3 verification suite for `jaspPowerNg` (NEO R NG SDK):
#   Layer 0: Static manifest/QML check (`jasp_check`), recursive qml_components check,
#            zero active `FileSelector` controls, zero forbidden legacy deps/calls.
#   Layer 1: Direct numerical parity vs `pwr::pwr.*`, `gsDesign::gsDesign`/`gsSurv`,
#            and `bfpwr::powerbf01`/`powertbf01`/`powerbinbf01`/`powerbf01seq`/`powertbf01seq`.
#   Layer 2: `jasp_local_disk_cas` warm hits when toggling display/plot/report options.
#   Layer 3: Empty-dataset + open D11 `_end` encoded dataset + QML `{types, value}`
#            envelopes + `expect_valid_document()` + `expect_no_leaked_tokens(check_ids = TRUE)`
#            + strict Node `vega-lite@6.5.0` + `vega.parse()` compile check on ALL emitted plots.

# ── Shared Spec Collector for Strict Node VL6 Compilation ─────────────────────

.vl6_collected_specs <- new.env(parent = emptyenv())
.vl6_collected_specs$items <- list()

.collect_plots <- function(res, analysis_name) {
  collect_nodes <- function(nodes) {
    for (n in unclass(nodes)) {
      if (identical(n$type, "plot") && is.list(n$spec)) {
        idx <- length(.vl6_collected_specs$items) + 1L
        .vl6_collected_specs$items[[idx]] <- list(
          analysis = analysis_name,
          id       = n$id,
          title    = n$title,
          spec     = n$spec
        )
      } else if (identical(n$type, "section") && is.list(n$children)) {
        collect_nodes(n$children)
      }
    }
  }
  if (is.list(res$document) && is.list(res$document$nodes)) {
    collect_nodes(res$document$nodes)
  }
  invisible(res)
}

.pkg_root <- function() {
  p <- tryCatch(getNamespaceInfo("jaspPowerNg", "path"), error = function(e) "")
  if (nzchar(p) && dir.exists(file.path(p, "inst"))) return(p)
  normalizePath(file.path(testthat::test_path(), "..", ".."), winslash = "/", mustWork = TRUE)
}

.find_vl6_node_modules <- function(pkg_root) {
  repo_root <- normalizePath(file.path(pkg_root, "..", "..", ".."), winslash = "/", mustWork = FALSE)
  pnpm_dir <- file.path(repo_root, "web", "node_modules", ".pnpm")
  if (dir.exists(pnpm_dir)) {
    cands <- list.dirs(pnpm_dir, full.names = TRUE, recursive = FALSE)
    vl6 <- cands[grepl("^vega-lite@6\\.", basename(cands))]
    if (length(vl6) > 0L) {
      nm <- file.path(vl6[1L], "node_modules")
      if (dir.exists(file.path(nm, "vega-lite"))) return(nm)
    }
  }
  NULL
}

# ── LAYER 0: Static Package Hygiene, QML Controls, Zero FileSelector / Forbidden Deps ──

testthat::test_that("Layer 0: jasp_check, recursive QML components, zero FileSelector, zero forbidden calls", {
  warns <- jaspNg::jasp_check(jaspPowerNg::MODULE, check_qml_options = TRUE)
  testthat::expect_identical(warns, character(0))

  root <- .pkg_root()
  qml_dir <- file.path(root, "inst", "qml")
  all_qml <- list.files(qml_dir, pattern = "\\.qml$", recursive = TRUE, full.names = TRUE)
  testthat::expect_gt(length(all_qml), 4L)

  # Zero active FileSelector controls across all QML files
  for (f in all_qml) {
    lines <- readLines(f, warn = FALSE)
    active <- lines[!grepl("^\\s*//", lines)]
    testthat::expect_false(
      any(grepl("\\bFileSelector\\b", active)),
      info = paste("Active FileSelector found in", basename(f))
    )
  }

  # Recursive control coverage across QML + qml_components
  extract_names <- function(files) {
    out <- character(0)
    for (f in files) {
      txt <- paste(readLines(f, warn = FALSE), collapse = "\n")
      txt <- gsub("\\bAvailableVariablesList\\s*\\{[^}]*\\}", "", txt, perl = TRUE)
      m <- gregexpr('\\bname\\s*:\\s*"([^"]+)"', txt, perl = TRUE)
      hits <- regmatches(txt, m)[[1L]]
      if (length(hits) > 0L) out <- c(out, sub('^.*name\\s*:\\s*"([^"]+)".*$', "\\1", hits, perl = TRUE))
    }
    unique(out)
  }
  comp <- function(x) file.path(qml_dir, "qml_components", x)
  qml_sets <- list(
    Power = c(file.path(qml_dir, "Power.qml")),
    GroupSequentialDesign = c(
      file.path(qml_dir, "GroupSequentialDesign.qml"),
      comp("GroupSequentialParameterControls.qml"),
      comp("GroupSequentialBoundaryControls.qml"),
      comp("BayesFactorPlotSettings.qml")
    ),
    BayesFactorDesign = c(
      file.path(qml_dir, "BayesFactorDesign.qml"),
      comp("BayesFactorCalculationControls.qml"),
      comp("BayesFactorAnalysisPriorSection.qml"),
      comp("BayesFactorDesignPriorSection.qml"),
      comp("BayesFactorPriorPlot.qml"),
      comp("BayesFactorPlotSettings.qml"),
      comp("BayesFactorAnalysisSection.qml"),
      comp("BayesFactorTSearchRangeControls.qml")
    ),
    BayesFactorSequentialDesign = c(
      file.path(qml_dir, "BayesFactorSequentialDesign.qml"),
      comp("BayesFactorSequentialParameterControls.qml"),
      comp("BayesFactorCalculationControls.qml"),
      comp("BayesFactorAnalysisPriorSection.qml"),
      comp("BayesFactorDesignPriorSection.qml"),
      comp("BayesFactorPriorPlot.qml"),
      comp("BayesFactorPlotSettings.qml"),
      comp("BayesFactorAnalysisSection.qml"),
      comp("BayesFactorSequentialSearchBounds.qml"),
      comp("BayesFactorTSearchRangeControls.qml")
    )
  )
  for (an in names(qml_sets)) {
    fn <- jaspPowerNg::MODULE$analyses[[an]]
    acc <- jaspNg:::options_accepted_names(attr(fn, "jasp_analysis")$options)
    qn <- extract_names(qml_sets[[an]])
    testthat::expect_identical(setdiff(qn, acc), character(0), info = paste("Missing controls in", an))
  }

  # Zero forbidden legacy packages, plot methods, host file I/O, or JMP references in R/ & DESCRIPTION
  r_files <- list.files(file.path(root, "R"), pattern = "\\.R$", full.names = TRUE)
  desc_text <- paste(readLines(file.path(root, "DESCRIPTION"), warn = FALSE), collapse = "\n")
  forbidden_desc_rx <- "\\b(jaspBase|jaspGraphs|ggplot2|viridis|svglite|gridExtra|jaspResults|jaspbayes|JMP)\\b"
  forbidden_code_rx <- paste(
    c(
      "\\bjaspBase\\b", "\\bjaspGraphs\\b", "\\bggplot2\\b", "viridis::", "library\\(viridis\\)",
      "\\bsvglite\\b", "\\bgridExtra\\b", "\\bjaspResults\\b", "jaspbayes",
      "plot\\.gsDesign", "plot\\.power\\.bftest", "plot\\.bfseqdesign",
      "\\bwrite\\.csv\\b", "\\bread\\.csv\\b", "\\bJMP\\b", "jasp_zoom"
    ),
    collapse = "|"
  )
  testthat::expect_false(grepl(forbidden_desc_rx, desc_text))
  for (rf in r_files) {
    lines <- readLines(rf, warn = FALSE)
    code_only <- lines[!grepl("^\\s*#", lines)]
    testthat::expect_false(
      grepl(forbidden_code_rx, paste(code_only, collapse = "\n")),
      info = paste("Forbidden reference in", basename(rf))
    )
  }
})

# ── LAYER 1A: Numerical Parity for Power (all 8 tests x 3 calculations + synthetic dataset) ──

testthat::test_that("Layer 1: Power numerical parity vs pwr across all 8 tests", {
  # 1. Independent samples t-test (equal & unequal ratio, all 3 calculations + all 4 plots)
  r_is_n <- jaspNg::jasp_test_run(jaspPowerNg::Power, data = NULL, options = list(
    test = "independentSamplesTTest", calculation = "sampleSize",
    effectSize = 0.5, power = 0.8, alpha = 0.05, sampleSizeRatio = 1, alternative = "twoSided",
    powerContour = TRUE, powerByEffectSize = TRUE, powerBySampleSize = TRUE, powerDemonstration = TRUE
  ))
  .collect_plots(r_is_n, "Power")
  ref_is_n <- ceiling(pwr::pwr.t.test(d = 0.5, sig.level = 0.05, power = 0.8, type = "two.sample", alternative = "two.sided")$n)
  testthat::expect_equal(r_is_n$table("a_priori_power")$rows[[1]]$n1, ref_is_n)
  testthat::expect_equal(r_is_n$table("a_priori_power")$rows[[1]]$n2, ref_is_n)

  r_is_p <- jaspNg::jasp_test_run(jaspPowerNg::Power, data = NULL, options = list(
    test = "independentSamplesTTest", calculation = "power",
    effectSize = 0.5, sampleSize = 30L, sampleSizeRatio = 2, alpha = 0.05, alternative = "greater",
    powerContour = FALSE, powerByEffectSize = FALSE
  ))
  ref_is_p <- pwr::pwr.t2n.test(n1 = 30, n2 = 60, d = 0.5, sig.level = 0.05, alternative = "greater")$power
  testthat::expect_equal(r_is_p$table("a_priori_power")$rows[[1]]$power, ref_is_p, tolerance = 1e-6)

  r_is_es <- jaspNg::jasp_test_run(jaspPowerNg::Power, data = NULL, options = list(
    test = "independentSamplesTTest", calculation = "effectSize",
    sampleSize = 25L, sampleSizeRatio = 1, power = 0.8, alpha = 0.05, alternative = "twoSided",
    powerContour = FALSE, powerByEffectSize = FALSE
  ))
  ref_is_es <- pwr::pwr.t2n.test(n1 = 25, n2 = 25, power = 0.8, sig.level = 0.05, alternative = "two.sided")$d
  testthat::expect_equal(r_is_es$table("a_priori_power")$rows[[1]]$effectSize, ref_is_es, tolerance = 1e-6)

  # 2. Paired samples t-test
  r_ps <- jaspNg::jasp_test_run(jaspPowerNg::Power, data = NULL, options = list(
    test = "pairedSamplesTTest", calculation = "sampleSize", effectSize = 0.6, power = 0.9, alpha = 0.05,
    powerContour = FALSE, powerByEffectSize = FALSE, powerDemonstration = TRUE
  ))
  .collect_plots(r_ps, "Power")
  ref_ps <- ceiling(pwr::pwr.t.test(d = 0.6, sig.level = 0.05, power = 0.9, type = "paired", alternative = "two.sided")$n)
  testthat::expect_equal(r_ps$table("a_priori_power")$rows[[1]]$sampleSize, ref_ps)

  # 3. One sample t-test
  r_os <- jaspNg::jasp_test_run(jaspPowerNg::Power, data = NULL, options = list(
    test = "oneSampleTTest", calculation = "power", effectSize = 0.4, sampleSize = 40L, alpha = 0.05,
    powerContour = FALSE, powerByEffectSize = FALSE
  ))
  ref_os <- pwr::pwr.t.test(n = 40, d = 0.4, sig.level = 0.05, type = "one.sample", alternative = "two.sided")$power
  testthat::expect_equal(r_os$table("a_priori_power")$rows[[1]]$power, ref_os, tolerance = 1e-6)

  # 4. One sample z-test
  r_z <- jaspNg::jasp_test_run(jaspPowerNg::Power, data = NULL, options = list(
    test = "oneSampleZTest", calculation = "sampleSize", effectSize = 0.5, power = 0.85, alpha = 0.05,
    powerContour = FALSE, powerByEffectSize = FALSE, powerBySampleSize = TRUE, logSampleSize = FALSE,
    powerDemonstration = TRUE
  ))
  .collect_plots(r_z, "Power")
  ref_z <- ceiling(pwr::pwr.norm.test(d = 0.5, sig.level = 0.05, power = 0.85, alternative = "two.sided")$n)
  testthat::expect_equal(r_z$table("a_priori_power")$rows[[1]]$sampleSize, ref_z)

  # 5. One sample proportion test
  r_1p <- jaspNg::jasp_test_run(jaspPowerNg::Power, data = NULL, options = list(
    test = "oneSampleProportion", calculation = "power",
    baselineProportion = 0.5, comparisonProportion = 0.65, sampleSize = 100L, alpha = 0.05, alternative = "greater",
    powerContour = TRUE, powerByEffectSize = TRUE, powerDemonstration = TRUE
  ))
  .collect_plots(r_1p, "Power")
  ref_1p <- pwr::pwr.p.test(h = pwr::ES.h(0.65, 0.5), n = 100, sig.level = 0.05, alternative = "greater")$power
  testthat::expect_equal(r_1p$table("a_priori_power")$rows[[1]]$power, ref_1p, tolerance = 1e-6)

  # 6. Two samples proportion test
  r_2p <- jaspNg::jasp_test_run(jaspPowerNg::Power, data = NULL, options = list(
    test = "twoSamplesProportion", calculation = "power",
    baselineProportion = 0.4, comparisonProportion = 0.6, sampleSize = 60L, sampleSizeRatio = 1.5,
    alpha = 0.05, alternative = "twoSided", powerContour = FALSE, powerByEffectSize = FALSE
  ))
  ref_2p <- pwr::pwr.2p2n.test(h = pwr::ES.h(0.6, 0.4), n1 = 60, n2 = 90, sig.level = 0.05, alternative = "two.sided")$power
  testthat::expect_equal(r_2p$table("a_priori_power")$rows[[1]]$power, ref_2p, tolerance = 1e-6)

  # 7. One sample variance ratio test (rho > 1 and rho < 1)
  r_1v <- jaspNg::jasp_test_run(jaspPowerNg::Power, data = NULL, options = list(
    test = "oneSampleVarianceRatio", calculation = "power",
    varianceRatio = 2.0, sampleSize = 30L, alpha = 0.05, alternative = "greater",
    powerContour = TRUE, powerByEffectSize = TRUE, powerDemonstration = TRUE
  ))
  .collect_plots(r_1v, "Power")
  ref_1v <- 1 - stats::pchisq(stats::qchisq(0.05, df = 29, lower.tail = FALSE) / 2.0, df = 29)
  testthat::expect_equal(r_1v$table("a_priori_power")$rows[[1]]$power, ref_1v, tolerance = 1e-6)

  r_1v_less <- jaspNg::jasp_test_run(jaspPowerNg::Power, data = NULL, options = list(
    test = "oneSampleVarianceRatio", calculation = "effectSize",
    sampleSize = 40L, power = 0.8, alpha = 0.05, alternative = "twoSided", effectDirection = "less",
    powerContour = FALSE, powerByEffectSize = TRUE
  ))
  .collect_plots(r_1v_less, "Power")
  testthat::expect_lt(r_1v_less$table("a_priori_power")$rows[[1]]$effectSize, 1.0)

  # 8. Two samples variance ratio test
  r_2v <- jaspNg::jasp_test_run(jaspPowerNg::Power, data = NULL, options = list(
    test = "twoSamplesVarianceRatio", calculation = "power",
    varianceRatio = 2.2, sampleSize = 25L, sampleSizeRatio = 1, alpha = 0.05, alternative = "twoSided",
    powerContour = FALSE, powerByEffectSize = FALSE, powerDemonstration = TRUE
  ))
  .collect_plots(r_2v, "Power")
  ref_2v <- 1 - stats::pf(stats::qf(0.975, 24, 24) / 2.2, 24, 24) + stats::pf(stats::qf(0.025, 24, 24) / 2.2, 24, 24)
  testthat::expect_equal(r_2v$table("a_priori_power")$rows[[1]]$power, ref_2v, tolerance = 1e-6)

  # 9. Synthetic dataset generation via NEO output_dataset (zero host disk write!)
  r_syn <- jaspNg::jasp_test_run(jaspPowerNg::Power, data = NULL, options = list(
    test = "independentSamplesTTest", calculation = "sampleSize", effectSize = 0.5, power = 0.8, alpha = 0.05,
    powerContour = FALSE, powerByEffectSize = FALSE,
    saveDataset = TRUE, savePath = "Power Demo Data", setSeed = TRUE, seed = 123L,
    firstGroupSd = 2.0, secondGroupSd = 2.0, secondGroupMean = 10.0
  ))
  syn_df <- r_syn$output_dataset("synthetic_dataset")
  testthat::expect_equal(nrow(syn_df), 128L)
  testthat::expect_true(all(c("id", "dependent", "group") %in% names(syn_df)))
  g1 <- syn_df$dependent[as.character(syn_df$group) == "1"]
  g2 <- syn_df$dependent[as.character(syn_df$group) == "2"]
  testthat::expect_equal(mean(g2), 10.0, tolerance = 1e-6)
  testthat::expect_equal(mean(g1) - mean(g2), 1.0, tolerance = 1e-6)

  # One-sample synthetic dataset
  r_syn_1s <- jaspNg::jasp_test_run(jaspPowerNg::Power, data = NULL, options = list(
    test = "oneSampleTTest", calculation = "power", effectSize = 0.5, sampleSize = 25L,
    powerContour = FALSE, powerByEffectSize = FALSE,
    saveDataset = TRUE, savePath = "", setSeed = TRUE, seed = 7L,
    testValue = 5.0, firstGroupSd = 2.0
  ))
  syn_1s <- r_syn_1s$output_dataset("synthetic_dataset")
  testthat::expect_equal(nrow(syn_1s), 25L)
  testthat::expect_equal(mean(syn_1s$dependent), 6.0, tolerance = 1e-6)

  # Validation error callout
  r_bad <- jaspNg::jasp_test_run(jaspPowerNg::Power, data = NULL, options = list(
    test = "independentSamplesTTest", effectSize = 0.0
  ))
  testthat::expect_true("power_validation_error" %in% r_bad$node_ids)
})

# ── LAYER 1B: Numerical Parity for GroupSequentialDesign vs gsDesign ──────────

testthat::test_that("Layer 1: GroupSequentialDesign numerical parity vs gsDesign", {
  # 1. One-sided O'Brien-Fleming (tests 1-element VL6 color scale!)
  r_os <- jaspNg::jasp_test_run(jaspPowerNg::GroupSequentialDesign, data = NULL, options = list(
    designType = "oneSided", numberOfLooks = 3L, alpha = 0.025, power = 0.9,
    upperBoundary = "obrienFleming",
    crossingProbabilitiesTable = TRUE, boundariesPlot = TRUE, crossingProbabilitiesPlot = TRUE,
    generateRCode = TRUE
  ))
  .collect_plots(r_os, "GroupSequentialDesign")
  ref_os <- gsDesign::gsDesign(k = 3L, test.type = 1L, alpha = 0.025, beta = 0.1, sfu = "OF")
  b_rows <- r_os$table("gsd_stopping_boundaries")$rows
  testthat::expect_equal(vapply(b_rows, `[[`, numeric(1L), "upperZ"), as.numeric(ref_os$upper$bound), tolerance = 1e-6)
  testthat::expect_equal(r_os$table("gsd_summary")$rows[[1]]$maximumN, max(ref_os$n.I), tolerance = 1e-6)

  # 2. Asymmetric non-binding beta-spending (Lan-DeMets OF + HSD) + custom timing
  r_nb <- jaspNg::jasp_test_run(jaspPowerNg::GroupSequentialDesign, data = NULL, options = list(
    designType = "twoSidedAsymmetricNonBinding", numberOfLooks = 3L,
    timingMode = "custom", timing = "0.25, 0.6, 1",
    alpha = 0.025, power = 0.9,
    upperBoundary = "obrienFleming", lowerBoundary = "hwangShihDeCani", lowerBoundaryParameter = -2,
    crossingProbabilitiesTable = TRUE, boundariesPlot = TRUE, crossingProbabilitiesPlot = TRUE,
    legendPosition = "rightInside", generateRCode = TRUE
  ))
  .collect_plots(r_nb, "GroupSequentialDesign")
  ref_nb <- gsDesign::gsDesign(
    k = 3L, test.type = 4L, alpha = 0.025, beta = 0.1, timing = c(0.25, 0.6, 1),
    sfu = gsDesign::sfLDOF, sfl = gsDesign::sfHSD, sflpar = -2
  )
  b_nb <- r_nb$table("gsd_stopping_boundaries")$rows
  testthat::expect_equal(vapply(b_nb, `[[`, numeric(1L), "upperZ"), as.numeric(ref_nb$upper$bound), tolerance = 1e-6)
  testthat::expect_equal(vapply(b_nb, `[[`, numeric(1L), "lowerZ"), as.numeric(ref_nb$lower$bound), tolerance = 1e-6)
  testthat::expect_true("gsd_nonbinding_type1" %in% r_nb$node_ids)
  code_txt <- r_nb$node("gsd_r_code")$content
  testthat::expect_true(grepl("gsDesign::gsDesign", code_txt, fixed = TRUE))
  testthat::expect_no_error(parse(text = code_txt))

  # 3. Effect-size endpoints: independentSamplesSmd (nNormal), twoSampleBinary (nBinomial), survival (gsSurv)
  r_ind <- jaspNg::jasp_test_run(jaspPowerNg::GroupSequentialDesign, data = NULL, options = list(
    designType = "twoSidedSymmetric", numberOfLooks = 3L, alpha = 0.025, power = 0.9,
    sampleSizeMode = "effectSize", effectScale = "independentSamplesSmd", effectSize = 0.4,
    sampleSizeAllocationRatio = 2, boundariesPlot = FALSE
  ))
  ref_nfix <- gsDesign::nNormal(delta1 = 0.4, sd = 1, alpha = 0.05, beta = 0.1, ratio = 2, sided = 2L)
  ref_ind <- gsDesign::gsDesign(k = 3L, test.type = 2L, alpha = 0.025, beta = 0.1, n.fix = ref_nfix, sfu = "OF")
  testthat::expect_equal(r_ind$table("gsd_summary")$rows[[1]]$maximumN, max(ref_ind$n.I), tolerance = 1e-6)
  testthat::expect_true("gsd_planning_details" %in% r_ind$node_ids)

  r_bin <- jaspNg::jasp_test_run(jaspPowerNg::GroupSequentialDesign, data = NULL, options = list(
    designType = "oneSided", numberOfLooks = 3L, alpha = 0.025, power = 0.8,
    sampleSizeMode = "effectSize", effectScale = "twoSampleBinary",
    binaryInputMode = "eventRates", binaryEventRateGroup1 = 0.5, binaryEventRateGroup2 = 0.35,
    boundariesPlot = FALSE
  ))
  ref_bin_n <- gsDesign::nBinomial(p1 = 0.5, p2 = 0.35, alpha = 0.025, beta = 0.2, delta0 = 0, ratio = 1, sided = 1L, scale = "Difference")
  testthat::expect_equal(r_bin$table("gsd_summary")$rows[[1]]$fixedN, as.numeric(ref_bin_n), tolerance = 1e-6)

  r_surv <- jaspNg::jasp_test_run(jaspPowerNg::GroupSequentialDesign, data = NULL, options = list(
    designType = "oneSided", numberOfLooks = 3L, alpha = 0.025, power = 0.9,
    sampleSizeMode = "effectSize", effectScale = "survivalHazardRatio",
    survivalInformationMethod = "gsSurv", hazardRatio = 0.7, nullHazardRatio = 1.0,
    survivalControlHazard = 0.1155, survivalAccrualDuration = 12, survivalMinimumFollowup = 6,
    boundariesPlot = FALSE, generateRCode = TRUE
  ))
  ref_surv <- gsDesign::gsSurv(
    k = 3L, test.type = 1L, alpha = 0.025, sided = 1L, beta = 0.1, sfu = "OF",
    lambdaC = 0.1155, hr = 0.7, hr0 = 1.0, eta = 0, gamma = 1, R = 12, T = 18, minfup = 6, ratio = 1
  )
  testthat::expect_equal(r_surv$table("gsd_summary")$rows[[1]]$maximumN, max(ref_surv$n.I), tolerance = 1e-6)
  testthat::expect_no_error(parse(text = r_surv$node("gsd_r_code")$content))
})

# ── LAYER 1C: Numerical Parity for BayesFactorDesign vs bfpwr::power* ─────────

testthat::test_that("Layer 1: BayesFactorDesign numerical parity vs bfpwr::powerbf01/powertbf01/powerbinbf01", {
  # 1. One-sample Z-test (normal prior, evidenceProbability) vs bfpwr::powerbf01
  r_z <- jaspNg::jasp_test_run(jaspPowerNg::BayesFactorDesign, data = list(), options = list(
    statisticalTest = "oneSampleZTest", calculationTarget = "evidenceProbability", sampleSize = 50L,
    conclusiveEvidenceThresholdH1 = 10, conclusiveEvidenceThresholdH0 = 10,
    analysisPriorDistribution = "normal", analysisPriorDirection = "twoSided",
    analysisPriorMean = 0, analysisPriorScale = 0.707,
    designPriorDistribution = "point", designPriorMean = 0.5,
    designNullPriorDistribution = "point", designNullPriorMean = 0,
    evidenceProbabilitiesByEffectSize = TRUE, evidenceProbabilitiesBySampleSize = TRUE,
    curvePoints = 25L, combineH1H0Figures = TRUE, combineDesignAnalysisPriorFigures = TRUE,
    generateReport = TRUE, generateReportLatexFormattedOutput = TRUE, generateRCode = TRUE
  ))
  .collect_plots(r_z, "BayesFactorDesign")
  ref_z_h1 <- bfpwr::powerbf01(n = 50, k = 1 / 10, sd = 1, null = 0, pm = 0, psd = 0.707,
                               type = "one.sample", dpm = 0.5, dpsd = 0, alternative = "two.sided")
  ref_z_h0 <- bfpwr::pbf01(k = 10, n = 50, usd = 1, null = 0, pm = 0, psd = 0.707,
                           dpm = 0, dpsd = 0, lower.tail = FALSE, alternative = "two.sided")
  testthat::expect_equal(r_z$table("bfd_design_summary")$rows[[1]]$probability, ref_z_h1$power, tolerance = 1e-6)
  testthat::expect_equal(r_z$table("bfd_design_summary")$rows[[2]]$probability, ref_z_h0, tolerance = 1e-6)
  testthat::expect_no_error(parse(text = r_z$node("bfd_r_code")$content))

  # 2. One-sample T-test (Cauchy prior, sampleSize search) vs bfpwr::powertbf01
  r_t <- jaspNg::jasp_test_run(jaspPowerNg::BayesFactorDesign, data = list(), options = list(
    statisticalTest = "oneSampleTTest", calculationTarget = "sampleSize",
    conclusiveEvidenceThresholdH1 = 10, conclusiveEvidenceThresholdH0 = 10,
    probabilityOfConclusiveEvidenceUnderH1 = 0.8, probabilityOfConclusiveEvidenceUnderH0 = 0.8,
    analysisPriorDistribution = "cauchy", analysisPriorDirection = "greater",
    tPriorLocation = 0, tPriorScale = 0.707,
    designPriorDistribution = "point", designPriorMean = 0.5,
    designNullPriorDistribution = "point", designNullPriorMean = 0,
    sampleSizeBasis = "eachHypothesis",
    evidenceProbabilitiesByEffectSize = FALSE, evidenceProbabilitiesBySampleSize = FALSE
  ))
  .collect_plots(r_t, "BayesFactorDesign")
  ref_t_h1 <- bfpwr::powertbf01(power = 0.8, k = 1 / 10, null = 0, plocation = 0, pscale = 0.707,
                                pdf = 1, type = "one.sample", alternative = "greater", dpm = 0.5, dpsd = 0)
  testthat::expect_equal(r_t$table("bfd_design_summary")$rows[[1]]$n, as.integer(ceiling(ref_t_h1$n)))

  # 3. One-sample Proportion test (binomial, point null & beta directional null) vs bfpwr::powerbinbf01
  r_bin <- jaspNg::jasp_test_run(jaspPowerNg::BayesFactorDesign, data = list(), options = list(
    statisticalTest = "oneSampleProportion", calculationTarget = "evidenceProbability", sampleSize = 100L,
    conclusiveEvidenceThresholdH1 = 10, conclusiveEvidenceThresholdH0 = 10,
    nullPriorDistribution = "point", nullProportion = 0.5,
    analysisPriorDistribution = "beta", analysisPriorSuccesses = 1, analysisPriorFailures = 1,
    binomialDesignPriorDistribution = "point", designProportion = 0.65,
    binomialDesignNullPriorDistribution = "point", designNullProportion = 0.5,
    evidenceProbabilitiesByEffectSize = TRUE, curvePoints = 20L
  ))
  .collect_plots(r_bin, "BayesFactorDesign")
  ref_bin <- bfpwr::powerbinbf01(n = 100, k = 1 / 10, p0 = 0.5, type = "point", a = 1, b = 1, dp = 0.65)
  testthat::expect_equal(r_bin$table("bfd_design_summary")$rows[[1]]$probability, ref_bin$power, tolerance = 1e-6)

  # 4. Observed data analysis via summary stats (tAndN) vs bfpwr::tbf01
  r_obs <- jaspNg::jasp_test_run(jaspPowerNg::BayesFactorDesign, data = list(), options = list(
    statisticalTest = "oneSampleTTest", calculationTarget = "evidenceProbability", sampleSize = 40L,
    analysisPriorDistribution = "cauchy", analysisPriorDirection = "twoSided",
    tPriorLocation = 0, tPriorScale = 0.707,
    observedDataAnalysisInput = "summaryStatistics", observedInputType = "tAndN",
    observedT = 3.2, observedSampleSize = 40L,
    designPriorDistributionFigure = FALSE, analysisPriorDistributionFigure = FALSE
  ))
  ref_bf01 <- bfpwr::tbf01(t = 3.2, n = 40, plocation = 0, pscale = 0.707, pdf = 1, type = "one.sample", alternative = "two.sided")
  testthat::expect_equal(r_obs$table("bfd_observed_result")$rows[[1]]$bf01, ref_bf01, tolerance = 1e-6)
  testthat::expect_equal(r_obs$table("bfd_observed_result")$rows[[1]]$bf10, 1 / ref_bf01, tolerance = 1e-6)
})

# ── LAYER 1D: Numerical Parity for BayesFactorSequentialDesign vs bfpwr::power*seq ──

testthat::test_that("Layer 1: BayesFactorSequentialDesign numerical parity vs bfpwr::powerbf01seq & powertbf01seq", {
  # 1. Sequential Z-test (fixed look schedule) vs bfpwr::powerbf01seq
  r_sz <- jaspNg::jasp_test_run(jaspPowerNg::BayesFactorSequentialDesign, data = list(), options = list(
    statisticalTest = "oneSampleZTest", calculationTarget = "evidenceProbability",
    lookScheduleType = "even", numberOfLooks = 4L, initialSampleSize = 20L, maximumSampleSize = 80L,
    conclusiveEvidenceThresholdH1 = 10, conclusiveEvidenceThresholdH0 = 10,
    analysisPriorDistribution = "normal", analysisPriorDirection = "greater",
    analysisPriorMean = 0, analysisPriorScale = 0.707,
    designPriorDistribution = "point", designPriorMean = 0.5,
    designNullPriorDistribution = "point", designNullPriorMean = 0,
    cumulativeEvidenceProbabilities = TRUE, incrementalStoppingProbabilities = TRUE,
    stoppingBoundariesTable = TRUE, cumulativeEvidenceProbabilitiesPlot = TRUE,
    stoppingBoundariesPlot = TRUE, generateReport = TRUE, generateRCode = TRUE
  ))
  .collect_plots(r_sz, "BayesFactorSequentialDesign")
  ref_sz <- bfpwr::powerbf01seq(
    n = 80, k1 = 1 / 10, k0 = 10, sd = 1, null = 0, pm = 0, psd = 0.707,
    type = "one.sample", dpm = 0.5, dpsd = 0, timing = c(0.25, 0.5, 0.75, 1), alternative = "greater"
  )
  testthat::expect_equal(r_sz$table("bfsd_design_summary")$rows[[1]]$actualProbability, utils::tail(ref_sz$cumpH1, 1L), tolerance = 1e-5)
  testthat::expect_equal(r_sz$table("bfsd_sample_size_summary")$rows[[1]]$meanN, ref_sz$EN, tolerance = 1e-4)
  testthat::expect_equal(r_sz$table("bfsd_sample_size_summary")$rows[[1]]$sdN, sqrt(ref_sz$VarN), tolerance = 1e-4)
  testthat::expect_no_error(parse(text = r_sz$node("bfsd_r_code")$content))

  # 2. Sequential T-test (fixed look schedule + two-sided stopping boundaries with Upper & Lower!) vs bfpwr::powertbf01seq
  r_st <- jaspNg::jasp_test_run(jaspPowerNg::BayesFactorSequentialDesign, data = list(), options = list(
    statisticalTest = "oneSampleTTest", calculationTarget = "evidenceProbability",
    lookScheduleType = "custom", sampleSizeSchedule = "20, 40, 60",
    conclusiveEvidenceThresholdH1 = 10, conclusiveEvidenceThresholdH0 = 3,
    analysisPriorDistribution = "cauchy", analysisPriorDirection = "twoSided",
    tPriorLocation = 0, tPriorScale = 0.707,
    designPriorDistribution = "point", designPriorMean = 0.5,
    designNullPriorDistribution = "point", designNullPriorMean = 0,
    stoppingBoundariesTable = TRUE, cumulativeEvidenceProbabilitiesPlot = TRUE,
    stoppingBoundariesPlot = TRUE, combineH1H0Figures = TRUE,
    designPriorDistributionFigure = FALSE, analysisPriorDistributionFigure = FALSE
  ))
  .collect_plots(r_st, "BayesFactorSequentialDesign")
  ref_st <- suppressWarnings(bfpwr::powertbf01seq(
    n = 60, k1 = 1 / 10, k0 = 3, plocation = 0, pscale = 0.707, pdf = 1,
    type = "one.sample", alternative = "two.sided", dpm = 0.5, dpsd = 0,
    timing = c(1 / 3, 2 / 3, 1), strict = FALSE
  ))
  testthat::expect_equal(r_st$table("bfsd_design_summary")$rows[[1]]$actualProbability, utils::tail(ref_st$cumpH1, 1L), tolerance = 1e-5)
  testthat::expect_equal(r_st$table("bfsd_sample_size_summary")$rows[[1]]$meanN, ref_st$EN1, tolerance = 1e-4)

  # 3. Sequential Z-test sample size search (nbf01seq) with directional composite null
  r_ss <- jaspNg::jasp_test_run(jaspPowerNg::BayesFactorSequentialDesign, data = list(), options = list(
    statisticalTest = "oneSampleZTest", calculationTarget = "sampleSize",
    lookScheduleType = "even", numberOfLooks = 3L, firstInformationFraction = 0.33,
    conclusiveEvidenceThresholdH1 = 6, conclusiveEvidenceThresholdH0 = 6,
    probabilityOfConclusiveEvidenceUnderH1 = 0.8, probabilityOfConclusiveEvidenceUnderH0 = 0.8,
    nullPriorDistribution = "normal", analysisPriorDistribution = "normal",
    analysisPriorDirection = "greater", analysisPriorMean = 0, analysisPriorScale = 0.707,
    designPriorDistribution = "point", designPriorMean = 0.5,
    designNullPriorDistribution = "point", designNullPriorMean = -0.3,
    lowerSearchBoundForMaximumSampleSize = 10L, upperSearchBoundForMaximumSampleSize = 300L,
    designPriorDistributionFigure = FALSE, analysisPriorDistributionFigure = FALSE
  ))
  testthat::expect_gte(r_ss$table("bfsd_design_summary")$rows[[1]]$actualProbability, 0.8)
  testthat::expect_gte(r_ss$table("bfsd_design_summary")$rows[[2]]$actualProbability, 0.8)
})

# ── LAYER 2: Step DAG & Local Disk CAS Warm Hits ──────────────────────────────

testthat::test_that("Layer 2: jasp_local_disk_cas warm hits across all 4 analyses", {
  cas_dir <- tempfile("jasp-power-cas-")
  on.exit(unlink(cas_dir, recursive = TRUE, force = TRUE), add = TRUE)
  cas <- jaspNg::jasp_local_disk_cas(cas_dir)

  # 1. Power: toggle text / plot options -> core step hits CAS
  p_base <- list(test = "independentSamplesTTest", calculation = "sampleSize", effectSize = 0.5, power = 0.8,
                 powerContour = FALSE, powerByEffectSize = FALSE, text = TRUE)
  r1 <- jaspNg::jasp_test_run(jaspPowerNg::Power, data = NULL, options = p_base, cache = cas, cas_threshold_ms = 0)
  p_warm <- modifyList(p_base, list(text = FALSE))
  r2 <- jaspNg::jasp_test_run(jaspPowerNg::Power, data = NULL, options = p_warm, cache = cas, cas_threshold_ms = 0)
  testthat::expect_gte(r2$stats$hits, 1L)

  # 2. GroupSequentialDesign: toggle tables / plots / R code -> gsd_compute_step hits CAS
  g_base <- list(designType = "twoSidedAsymmetricNonBinding", numberOfLooks = 3L,
                 boundariesPlot = FALSE, crossingProbabilitiesTable = FALSE)
  g1 <- jaspNg::jasp_test_run(jaspPowerNg::GroupSequentialDesign, data = NULL, options = g_base, cache = cas, cas_threshold_ms = 0)
  g_warm <- modifyList(g_base, list(crossingProbabilitiesTable = TRUE, boundariesPlot = TRUE, generateRCode = TRUE))
  g2 <- jaspNg::jasp_test_run(jaspPowerNg::GroupSequentialDesign, data = NULL, options = g_warm, cache = cas, cas_threshold_ms = 0)
  testthat::expect_gte(g2$stats$hits, 1L)

  # 3. BayesFactorDesign: toggle sampleSizeBasis / report / palette -> bfd_core_step hits CAS
  b_base <- list(statisticalTest = "oneSampleZTest", calculationTarget = "sampleSize",
                 analysisPriorDistribution = "normal", analysisPriorDirection = "twoSided",
                 sampleSizeBasis = "eachHypothesis",
                 designPriorDistributionFigure = FALSE, analysisPriorDistributionFigure = FALSE)
  b1 <- jaspNg::jasp_test_run(jaspPowerNg::BayesFactorDesign, data = list(), options = b_base, cache = cas, cas_threshold_ms = 0)
  b_warm <- modifyList(b_base, list(sampleSizeBasis = "bothHypotheses", generateReport = TRUE, generateRCode = TRUE))
  b2 <- jaspNg::jasp_test_run(jaspPowerNg::BayesFactorDesign, data = list(), options = b_warm, cache = cas, cas_threshold_ms = 0)
  testthat::expect_gte(b2$stats$hits, 1L)

  # 4. BayesFactorSequentialDesign: toggle tables / plots / report -> bfsd_core_step hits CAS
  s_base <- list(statisticalTest = "oneSampleZTest", calculationTarget = "evidenceProbability",
                 lookScheduleType = "even", numberOfLooks = 3L, initialSampleSize = 20L, maximumSampleSize = 60L,
                 analysisPriorDistribution = "normal", analysisPriorDirection = "greater",
                 designPriorDistributionFigure = FALSE, analysisPriorDistributionFigure = FALSE)
  s1 <- jaspNg::jasp_test_run(jaspPowerNg::BayesFactorSequentialDesign, data = list(), options = s_base, cache = cas, cas_threshold_ms = 0)
  s_warm <- modifyList(s_base, list(stoppingBoundariesTable = TRUE, cumulativeEvidenceProbabilities = TRUE, generateRCode = TRUE))
  s2 <- jaspNg::jasp_test_run(jaspPowerNg::BayesFactorSequentialDesign, data = list(), options = s_warm, cache = cas, cas_threshold_ms = 0)
  testthat::expect_gte(s2$stats$hits, 1L)
})

# ── LAYER 3: Empty + D11 `_end` Encoded Dataset + QML Envelopes + Strict VL6 ──

testthat::test_that("Layer 3: D11 `_end` encoded datasets, QML envelopes, zero leaked tokens, zero Rplots.pdf", {
  # Dataset with spaces, punctuation, Unicode, AND integer 0/1 factor (preserved level order!)
  df_d11 <- data.frame(
    `Score (μV) #1`  = c(2.1, 2.5, 1.9, 2.8, 3.0, 2.4, 2.6, 2.2, 0.1, -0.2, 0.4, 0.3, -0.1, 0.2, 0.0, 0.5),
    `Score (μV) #2`  = c(1.0, 1.1, 0.8, 1.2, 1.4, 1.1, 1.0, 0.9, 0.2, 0.1, 0.3, 0.2, 0.1, 0.0, 0.1, 0.2),
    `Group [0/1]`    = factor(c(rep("1", 8), rep("0", 8)), levels = c("1", "0")),
    `Success? (y/n)` = factor(c(rep("1", 12), rep("0", 4)), levels = c("1", "0")),
    check.names      = FALSE,
    stringsAsFactors = FALSE
  )

  # Power & GroupSequentialDesign also succeed cleanly when a D11 dataset is open
  r_p_open <- jaspNg::jasp_test_run(jaspPowerNg::Power, data = df_d11, encoded = TRUE, options = list(
    test = "independentSamplesTTest", calculation = "sampleSize", effectSize = 0.5, power = 0.8,
    powerContour = FALSE, powerByEffectSize = FALSE
  ))
  jaspNg::expect_valid_document(r_p_open$document)
  jaspNg::expect_no_leaked_tokens(r_p_open$document, check_ids = TRUE)

  r_g_open <- jaspNg::jasp_test_run(jaspPowerNg::GroupSequentialDesign, data = df_d11, encoded = TRUE, options = list(
    designType = "oneSided", numberOfLooks = 3L, boundariesPlot = FALSE
  ))
  jaspNg::expect_valid_document(r_g_open$document)
  jaspNg::expect_no_leaked_tokens(r_g_open$document, check_ids = TRUE)

  # BayesFactorDesign with open D11 `_end` dataset + QML {types, value} envelopes (independent samples!)
  r_bfd_ind <- jaspNg::jasp_test_run(
    jaspPowerNg::BayesFactorDesign,
    data    = list(main = df_d11),
    encoded = TRUE,
    options = list(
      statisticalTest = "independentSamplesTTest", calculationTarget = "evidenceProbability", sampleSize = 20L,
      observedDataAnalysisInput = "columns",
      observedDependentVariable = list(types = list("scale"), value = "Score (μV) #1"),
      observedGroupingVariable  = list(types = list("nominal"), value = "Group [0/1]"),
      designPriorDistributionFigure = FALSE, analysisPriorDistributionFigure = FALSE
    )
  )
  jaspNg::expect_valid_document(r_bfd_ind$document)
  jaspNg::expect_no_leaked_tokens(r_bfd_ind$document, check_ids = TRUE)
  sum_rows <- r_bfd_ind$table("bfd_observed_summary")$rows
  # Verify preserved factor level order ("1" first, "0" second — NOT alphabetically sorted!)
  testthat::expect_identical(sum_rows[[1]]$group, "1")
  testthat::expect_identical(sum_rows[[2]]$group, "0")
  testthat::expect_gt(r_bfd_ind$table("bfd_observed_result")$rows[[1]]$bf10, 10)

  # BayesFactorDesign paired columns with D11 `_end` + QML envelope
  r_bfd_pair <- jaspNg::jasp_test_run(
    jaspPowerNg::BayesFactorDesign,
    data    = list(main = df_d11),
    encoded = TRUE,
    options = list(
      statisticalTest = "pairedSamplesTTest", calculationTarget = "evidenceProbability", sampleSize = 16L,
      observedDataAnalysisInput = "columns",
      observedVariablePairs = list(list("Score (μV) #1", "Score (μV) #2")),
      designPriorDistributionFigure = FALSE, analysisPriorDistributionFigure = FALSE
    )
  )
  jaspNg::expect_valid_document(r_bfd_pair$document)
  jaspNg::expect_no_leaked_tokens(r_bfd_pair$document, check_ids = TRUE)
  testthat::expect_true(grepl("Score \\(\u03BCV\\) #1 - Score \\(\u03BCV\\) #2", r_bfd_pair$table("bfd_observed_summary")$rows[[1]]$variable))

  # BayesFactorDesign proportion column with D11 `_end`
  r_bfd_bin <- jaspNg::jasp_test_run(
    jaspPowerNg::BayesFactorDesign,
    data    = list(main = df_d11),
    encoded = TRUE,
    options = list(
      statisticalTest = "oneSampleProportion", calculationTarget = "evidenceProbability", sampleSize = 16L,
      observedDataAnalysisInput = "columns",
      observedProportionVariable = list(types = list("nominal"), value = "Success? (y/n)"),
      observedSuccessValue = "1",
      designPriorDistributionFigure = FALSE, analysisPriorDistributionFigure = FALSE
    )
  )
  jaspNg::expect_valid_document(r_bfd_bin$document)
  jaspNg::expect_no_leaked_tokens(r_bfd_bin$document, check_ids = TRUE)
  testthat::expect_equal(r_bfd_bin$table("bfd_observed_result")$rows[[1]]$statistic, 12L)

  # BayesFactorSequentialDesign one-sample column with D11 `_end` + QML envelope
  r_bfsd_col <- jaspNg::jasp_test_run(
    jaspPowerNg::BayesFactorSequentialDesign,
    data    = list(main = df_d11),
    encoded = TRUE,
    options = list(
      statisticalTest = "oneSampleTTest", calculationTarget = "evidenceProbability",
      lookScheduleType = "even", numberOfLooks = 3L, initialSampleSize = 10L, maximumSampleSize = 30L,
      observedDataAnalysisInput = "columns",
      observedVariable = list(types = list("scale"), value = "Score (μV) #1"),
      designPriorDistributionFigure = FALSE, analysisPriorDistributionFigure = FALSE
    )
  )
  jaspNg::expect_valid_document(r_bfsd_col$document)
  jaspNg::expect_no_leaked_tokens(r_bfsd_col$document, check_ids = TRUE)
  testthat::expect_true(r_bfsd_col$table("bfsd_observed_result")$rows[[1]]$stoppingAction %in% c("Stop for H\u2081", "Stop for H\u2080", "Continue"))

  # Verify zero Rplots.pdf leak
  testthat::expect_false(file.exists("Rplots.pdf"))
  testthat::expect_false(file.exists(file.path(.pkg_root(), "Rplots.pdf")))
})

testthat::test_that("Regression: BFD effect-size/proportion curves emit 3 mutually exclusive outcomes without H0/H1 overlap", {
  # 1. Fixed z-test with combineH1H0Figures = TRUE (matches power__bfd_one_z_evidence_prob_curves__01)
  r_z <- jaspNg::jasp_test_run(jaspPowerNg::BayesFactorDesign, data = list(), options = list(
    statisticalTest = "oneSampleZTest", calculationTarget = "evidenceProbability", sampleSize = 60L,
    conclusiveEvidenceThresholdH1 = 10, conclusiveEvidenceThresholdH0 = 10,
    zTestScale = "standardized", nullPriorDistribution = "point", nullValue = 0,
    analysisPriorDistribution = "normal", analysisPriorDirection = "twoSided",
    analysisPriorMean = 0, analysisPriorScale = 0.707,
    designNullPriorDistribution = "point", designNullPriorMean = 0,
    designPriorDistribution = "point", designPriorMean = 0.5,
    evidenceProbabilitiesByEffectSize = TRUE, evidenceProbabilitiesBySampleSize = FALSE,
    combineH1H0Figures = TRUE,
    designPriorDistributionFigure = FALSE, analysisPriorDistributionFigure = FALSE,
    curvePoints = 25L
  ))
  .collect_plots(r_z, "BayesFactorDesign")
  testthat::expect_true("bfd_evidence_by_effect" %in% r_z$node_ids)
  testthat::expect_false("bfd_evidence_by_effect_h1" %in% r_z$node_ids)
  testthat::expect_false("bfd_evidence_by_effect_h0" %in% r_z$node_ids)

  spec <- r_z$node("bfd_evidence_by_effect")$spec
  layers <- unclass(spec$layer)
  line_lyr <- Filter(function(ly) identical(ly$mark$type, "line"), layers)[[1L]]
  rule_lyr <- Filter(function(ly) identical(ly$mark$type, "rule"), layers)[[1L]]
  testthat::expect_null(line_lyr$encoding$strokeDash)
  testthat::expect_identical(
    as.character(line_lyr$encoding$color$scale$domain),
    c("Evidence for H\u2081", "Inconclusive", "Evidence for H\u2080")
  )
  testthat::expect_identical(line_lyr$encoding$x$title, "True parameter (\u03B8)")
  testthat::expect_equal(as.numeric(rule_lyr$data$values$x[1L]), 0.5, tolerance = 1e-12)

  # Probabilities at every x must sum cleanly to 1.0 and match bfpwr::pbf01(dpsd = 0)
  df_vals <- as.data.frame(line_lyr$data$values, stringsAsFactors = FALSE)
  sums_by_x <- tapply(as.numeric(df_vals$probability), round(as.numeric(df_vals$effect), 10), sum)
  testthat::expect_true(all(abs(sums_by_x - 1.0) < 1e-12))
  h1_rows <- df_vals[df_vals$outcome == "Evidence for H\u2081", , drop = FALSE]
  ref_h1 <- bfpwr::pbf01(
    k = 0.1, n = 60, usd = 1, null = 0, pm = 0, psd = 0.707,
    dpm = as.numeric(h1_rows$effect), dpsd = 0, lower.tail = TRUE, alternative = "two.sided"
  )
  testthat::expect_equal(as.numeric(h1_rows$probability), ref_h1, tolerance = 1e-12)

  # 2. Binomial proportion with combineH1H0Figures = FALSE also emits single 3-outcome plot
  r_p <- jaspNg::jasp_test_run(jaspPowerNg::BayesFactorDesign, data = list(), options = list(
    statisticalTest = "oneSampleProportion", calculationTarget = "evidenceProbability", sampleSize = 100L,
    conclusiveEvidenceThresholdH1 = 10, conclusiveEvidenceThresholdH0 = 10,
    nullPriorDistribution = "point", nullProportion = 0.5,
    analysisPriorDistribution = "beta", analysisPriorSuccesses = 1, analysisPriorFailures = 1,
    binomialDesignNullPriorDistribution = "point", designNullProportion = 0.5,
    binomialDesignPriorDistribution = "point", designProportion = 0.65,
    evidenceProbabilitiesByEffectSize = TRUE, evidenceProbabilitiesBySampleSize = FALSE,
    combineH1H0Figures = FALSE,
    designPriorDistributionFigure = FALSE, analysisPriorDistributionFigure = FALSE,
    curvePoints = 25L
  ))
  .collect_plots(r_p, "BayesFactorDesign")
  testthat::expect_true("bfd_evidence_by_effect" %in% r_p$node_ids)
  testthat::expect_false("bfd_evidence_by_effect_h0" %in% r_p$node_ids)
  p_line <- Filter(function(ly) identical(ly$mark$type, "line"), unclass(r_p$node("bfd_evidence_by_effect")$spec$layer))[[1L]]
  p_df <- as.data.frame(p_line$data$values, stringsAsFactors = FALSE)
  p_sums <- tapply(as.numeric(p_df$probability), round(as.numeric(p_df$proportion), 10), sum)
  testthat::expect_true(all(abs(p_sums - 1.0) < 1e-12))
})

testthat::test_that("Regression: Two-sided variance-ratio Power Curve by Effect Size shows full U-curve (rho < 1 and rho > 1)", {
  # One-sample variance ratio two-sided (matches power__power_var1_effect_size__01)
  r_v1 <- jaspNg::jasp_test_run(jaspPowerNg::Power, data = NULL, options = list(
    test = "oneSampleVarianceRatio", calculation = "effectSize", effectDirection = "greater",
    power = 0.85, alpha = 0.05, sampleSize = 35L, alternative = "twoSided",
    powerContour = FALSE, powerByEffectSize = TRUE, powerBySampleSize = FALSE, powerDemonstration = FALSE
  ))
  .collect_plots(r_v1, "Power")
  line_v1 <- Filter(function(ly) identical(ly$mark$type, "line"), unclass(r_v1$node("power_curve_es")$spec$layer))[[1L]]
  x_dom <- as.numeric(line_v1$encoding$x$scale$domain)
  xs <- as.numeric(line_v1$data$values$x)
  ys <- as.numeric(line_v1$data$values$y)
  testthat::expect_lt(x_dom[1L], 0.5)
  testthat::expect_gt(x_dom[2L], 2.5)
  testthat::expect_true(any(xs < 0.5))
  testthat::expect_true(any(xs > 2.5))
  testthat::expect_gt(max(ys[xs < 1.0]), 0.99)
  testthat::expect_gt(max(ys[xs > 1.0]), 0.99)
  testthat::expect_equal(ys[which.min(abs(xs - 1.0))], 0.05, tolerance = 1e-4)

  # Two-sample variance ratio two-sided also shows both branches
  r_v2 <- jaspNg::jasp_test_run(jaspPowerNg::Power, data = NULL, options = list(
    test = "twoSamplesVarianceRatio", calculation = "power", varianceRatio = 2.0,
    sampleSize = 35L, sampleSizeRatio = 1, alpha = 0.05, alternative = "twoSided",
    powerContour = FALSE, powerByEffectSize = TRUE
  ))
  .collect_plots(r_v2, "Power")
  line_v2 <- Filter(function(ly) identical(ly$mark$type, "line"), unclass(r_v2$node("power_curve_es")$spec$layer))[[1L]]
  testthat::expect_lt(as.numeric(line_v2$encoding$x$scale$domain)[1L], 0.5)
  testthat::expect_gt(as.numeric(line_v2$encoding$x$scale$domain)[2L], 2.5)

  # One-sided "greater" still starts at rho = 1.0; one-sided "less" still ends at rho = 1.0
  r_gt <- jaspNg::jasp_test_run(jaspPowerNg::Power, data = NULL, options = list(
    test = "oneSampleVarianceRatio", calculation = "power", varianceRatio = 2.0,
    sampleSize = 35L, alpha = 0.05, alternative = "greater",
    powerContour = FALSE, powerByEffectSize = TRUE
  ))
  line_gt <- Filter(function(ly) identical(ly$mark$type, "line"), unclass(r_gt$node("power_curve_es")$spec$layer))[[1L]]
  testthat::expect_equal(as.numeric(line_gt$encoding$x$scale$domain)[1L], 1.0, tolerance = 1e-12)

  r_lt <- jaspNg::jasp_test_run(jaspPowerNg::Power, data = NULL, options = list(
    test = "oneSampleVarianceRatio", calculation = "power", varianceRatio = 0.5,
    sampleSize = 35L, alpha = 0.05, alternative = "less",
    powerContour = FALSE, powerByEffectSize = TRUE
  ))
  line_lt <- Filter(function(ly) identical(ly$mark$type, "line"), unclass(r_lt$node("power_curve_es")$spec$layer))[[1L]]
  testthat::expect_equal(as.numeric(line_lt$encoding$x$scale$domain)[2L], 1.0, tolerance = 1e-12)
})

testthat::test_that("Regression: BFD sample-size curve emits all 3 outcomes on N=10..120 and BFSD cumulative plot aligns Outcome taxonomy with padded domains", {
  # 1. power__bfd_one_z_evidence_prob_curves__02
  r_bfd <- jaspNg::jasp_test_run(jaspPowerNg::BayesFactorDesign, data = list(), options = list(
    statisticalTest = "oneSampleZTest", calculationTarget = "evidenceProbability", sampleSize = 60L,
    conclusiveEvidenceThresholdH1 = 10, conclusiveEvidenceThresholdH0 = 10,
    zTestScale = "standardized", nullPriorDistribution = "point", nullValue = 0,
    analysisPriorDistribution = "normal", analysisPriorDirection = "twoSided",
    analysisPriorMean = 0, analysisPriorScale = 0.707,
    designNullPriorDistribution = "point", designNullPriorMean = 0,
    designPriorDistribution = "point", designPriorMean = 0.5,
    evidenceProbabilitiesByEffectSize = FALSE, evidenceProbabilitiesBySampleSize = TRUE,
    logSampleSizeAxis = TRUE, combineH1H0Figures = TRUE,
    designPriorDistributionFigure = FALSE, analysisPriorDistributionFigure = FALSE,
    curvePoints = 25L
  ))
  .collect_plots(r_bfd, "BayesFactorDesign")
  n_spec <- r_bfd$node("bfd_evidence_by_n")$spec
  n_line <- Filter(function(ly) identical(ly$mark$type, "line"), unclass(n_spec$layer))[[1L]]
  testthat::expect_identical(
    as.character(n_line$encoding$color$scale$domain),
    c("Evidence for H\u2081", "Inconclusive", "Evidence for H\u2080")
  )
  testthat::expect_identical(n_line$encoding$color$title, "Outcome")
  testthat::expect_identical(n_line$encoding$x$title, "Sample size (N)")
  testthat::expect_equal(as.numeric(n_line$encoding$x$scale$domain), c(10, 120), tolerance = 1e-12)
  testthat::expect_identical(n_line$encoding$x$scale$type, "log")

  df_n <- as.data.frame(n_line$data$values, stringsAsFactors = FALSE)
  testthat::expect_equal(min(as.numeric(df_n$n)), 10)
  testthat::expect_equal(max(as.numeric(df_n$n)), 120)
  for (u_lbl in c("Under H\u2081", "Under H\u2080")) {
    sub_u <- df_n[df_n$under == u_lbl, , drop = FALSE]
    testthat::expect_setequal(unique(sub_u$outcome), c("Evidence for H\u2081", "Inconclusive", "Evidence for H\u2080"))
    sums_u <- tapply(as.numeric(sub_u$probability), as.integer(sub_u$n), sum)
    testthat::expect_true(all(abs(sums_u - 1.0) < 1e-12))
  }
  h0_inc <- df_n[df_n$under == "Under H\u2080" & df_n$outcome == "Inconclusive", , drop = FALSE]
  testthat::expect_true(nrow(h0_inc) >= 15L && all(as.numeric(h0_inc$probability) > 0.99))

  # 2. power__bfsd_one_t_evidence_prob_custom_twosided__02
  r_bfsd <- jaspNg::jasp_test_run(jaspPowerNg::BayesFactorSequentialDesign, data = list(), options = list(
    statisticalTest = "oneSampleTTest", calculationTarget = "evidenceProbability",
    conclusiveEvidenceThresholdH1 = 10, conclusiveEvidenceThresholdH0 = 3,
    lookScheduleType = "custom", sampleSizeSchedule = "20, 40, 60",
    nullPriorDistribution = "point", nullValue = 0,
    analysisPriorDistribution = "cauchy", analysisPriorDirection = "twoSided",
    tPriorLocation = 0, tPriorScale = 0.707,
    designNullPriorDistribution = "point", designNullPriorMean = 0,
    designPriorDistribution = "point", designPriorMean = 0.5,
    cumulativeEvidenceProbabilitiesPlot = TRUE, combineH1H0Figures = TRUE,
    designPriorDistributionFigure = FALSE, analysisPriorDistributionFigure = FALSE
  ))
  .collect_plots(r_bfsd, "BayesFactorSequentialDesign")
  c_spec <- r_bfsd$node("bfsd_cumulative_plot")$spec
  c_line <- Filter(function(ly) identical(ly$mark$type, "line"), unclass(c_spec$layer))[[1L]]
  c_pt   <- Filter(function(ly) identical(ly$mark$type, "point"), unclass(c_spec$layer))[[1L]]
  testthat::expect_identical(
    as.character(c_line$encoding$color$scale$domain),
    c("Evidence for H\u2081", "Inconclusive", "Evidence for H\u2080")
  )
  testthat::expect_identical(c_line$encoding$color$title, "Outcome")
  testthat::expect_identical(c_line$encoding$x$title, "Sample size (N)")
  x_dom <- as.numeric(c_line$encoding$x$scale$domain)
  y_dom <- as.numeric(c_line$encoding$y$scale$domain)
  testthat::expect_lt(x_dom[1L], 20.0)
  testthat::expect_gt(x_dom[2L], 60.0)
  testthat::expect_lt(y_dom[1L], 0.0)
  testthat::expect_gt(y_dom[2L], 1.0)
  testthat::expect_equal(as.numeric(c_pt$encoding$x$scale$domain), x_dom, tolerance = 1e-12)
  testthat::expect_equal(as.numeric(c_pt$encoding$y$scale$domain), y_dom, tolerance = 1e-12)
})

testthat::test_that("Layer 3: Strict Node vega-lite@6.5.0 + vega.parse() compile check on ALL emitted plots", {
  items <- .vl6_collected_specs$items
  testthat::expect_gte(length(items), 15L)

  node_mods <- .find_vl6_node_modules(.pkg_root())
  testthat::skip_if(is.null(node_mods) || !nzchar(Sys.which("node")), "Node vega-lite@6 not available")

  tmp_specs <- tempfile("vl6-power-specs-", fileext = ".jsonl")
  on.exit(unlink(tmp_specs, force = TRUE), add = TRUE)
  lines <- vapply(items, jaspNg::jasp_to_json, character(1L))
  writeLines(lines, tmp_specs)

  js_code <- paste(
    'import fs from "node:fs";',
    'import path from "node:path";',
    'import { pathToFileURL } from "node:url";',
    'const nodeMods = process.argv[2];',
    'const specsFile = process.argv[3];',
    'const vlPkg = JSON.parse(fs.readFileSync(path.join(nodeMods, "vega-lite", "package.json"), "utf8"));',
    'const vegaPkg = JSON.parse(fs.readFileSync(path.join(nodeMods, "vega", "package.json"), "utf8"));',
    'const vlEntry = typeof vlPkg.exports === "string" ? vlPkg.exports : (vlPkg.exports?.["."]?.import || vlPkg.exports?.["."]?.default || vlPkg.module || vlPkg.main || "build/index.js");',
    'const vegaEntry = typeof vegaPkg.exports === "string" ? vegaPkg.exports : (vegaPkg.exports?.["."]?.import || vegaPkg.exports?.["."]?.default || vegaPkg.module || vegaPkg.main || "build/vega.module.js");',
    'const vl = await import(pathToFileURL(path.join(nodeMods, "vega-lite", vlEntry)).href);',
    'const vega = await import(pathToFileURL(path.join(nodeMods, "vega", vegaEntry)).href);',
    'const raw = fs.readFileSync(specsFile, "utf8").trim().split(/\\r?\\n/);',
    'let errs = 0, warns = 0, checked = 0;',
    'const seen = new Set();',
    'const multiIds = new Set(["power_demonstration","gsd_boundaries_plot","gsd_crossing_plot","bfd_prior_merged","bfd_prior_design","bfd_prior_analysis","bfd_evidence_by_effect","bfd_evidence_by_effect_h1","bfd_evidence_by_effect_h0","bfd_evidence_by_n","bfd_evidence_by_n_h1","bfd_evidence_by_n_h0","bfsd_prior_design","bfsd_prior_analysis","bfsd_cumulative_plot","bfsd_cumulative_plot_h1","bfsd_cumulative_plot_h0","bfsd_stopping_boundaries_plot"]);',
    'for (const line of raw) {',
    '  const it = JSON.parse(line);',
    '  const sig = JSON.stringify(it.spec);',
    '  if (seen.has(sig)) continue;',
    '  seen.add(sig); checked++;',
    '  if (sig.includes("jasp_zoom")) { errs++; console.error("FORBIDDEN jasp_zoom", it.analysis, it.id); }',
    '  const logger = {',
    '    level: () => 4,',
    '    warn: (...a) => { warns++; console.error("VL WARN", it.analysis, it.id, ...a); },',
    '    error: (...a) => { errs++; console.error("VL ERR ", it.analysis, it.id, ...a); },',
    '    info: () => {}, debug: () => {}',
    '  };',
    '  try {',
    '    const compiled = vl.compile(it.spec, { logger });',
    '    const vg = compiled.spec;',
    '    vega.parse(vg);',
    '    const nLeg = Array.isArray(vg.legends) ? vg.legends.length : 0;',
    '    if (multiIds.has(it.id) && nLeg < 1) { errs++; console.error("MISSING LEGEND", it.analysis, it.id); }',
    '  } catch (e) {',
    '    errs++; console.error("EXCEPTION", it.analysis, it.id, e.message);',
    '  }',
    '}',
    'console.log(`VL=${vl.version} UNIQUE=${checked} TOTAL=${raw.length} ERRS=${errs} WARNS=${warns}`);',
    'if (errs > 0 || warns > 0) process.exit(1);',
    sep = "\n"
  )

  tmp_js <- tempfile("vl6-check-", fileext = ".mjs")
  on.exit(unlink(tmp_js, force = TRUE), add = TRUE)
  writeLines(js_code, tmp_js)

  out <- suppressWarnings(system2(
    "node",
    args   = c(tmp_js, node_mods, tmp_specs),
    stdout = TRUE,
    stderr = TRUE
  ))
  status <- attr(out, "status") %||% 0L
  cat("\n", paste(out, collapse = "\n"), "\n", sep = "")
  testthat::expect_equal(status, 0L, info = paste(out, collapse = "\n"))
  testthat::expect_true(any(grepl("VL=6\\.5\\.0", out)), info = paste(out, collapse = "\n"))
  testthat::expect_true(any(grepl("ERRS=0 WARNS=0", out)), info = paste(out, collapse = "\n"))
})
