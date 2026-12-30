# Strict declarative option schemas for all 4 analyses in `jaspPowerNg`.
# Covers 100% of QML controls across `inst/qml/*.qml` and `inst/qml/qml_components/*.qml`.

# ── 1. Power ──────────────────────────────────────────────────────────────────

PowerOptions <- jaspNg::jasp_options(
  test = jaspNg::opt_enum(
    c(
      "independentSamplesTTest",
      "pairedSamplesTTest",
      "oneSampleTTest",
      "oneSampleZTest",
      "oneSampleProportion",
      "twoSamplesProportion",
      "oneSampleVarianceRatio",
      "twoSamplesVarianceRatio",
      "oneSamplePoisson",
      "twoSamplesPoisson",
      "anova"
    ),
    default = "independentSamplesTTest"
  ),
  calculation = jaspNg::opt_enum(
    c("sampleSize", "power", "effectSize"),
    default = "sampleSize"
  ),
  effect_direction = jaspNg::opt_enum(
    c("greater", "less"),
    default = "greater",
    alias   = "effectDirection"
  ),
  baseline_proportion   = jaspNg::opt_number(default = 0.5, alias = "baselineProportion"),
  comparison_proportion = jaspNg::opt_number(default = 0.6, alias = "comparisonProportion"),
  effect_size           = jaspNg::opt_number(default = 0.5, alias = "effectSize"),
  variance_ratio        = jaspNg::opt_number(default = 2.0, alias = "varianceRatio"),
  power                 = jaspNg::opt_number(default = 0.9),
  alpha                 = jaspNg::opt_number(default = 0.05),
  sample_size           = jaspNg::opt_int(default = 20L, alias = "sampleSize"),
  sample_size_ratio     = jaspNg::opt_number(default = 1.0, alias = "sampleSizeRatio"),
  alternative = jaspNg::opt_enum(
    c("twoSided", "less", "greater"),
    default = "twoSided"
  ),
  power_contour       = jaspNg::opt_bool(default = TRUE,  alias = "powerContour"),
  power_demonstration = jaspNg::opt_bool(default = FALSE, alias = "powerDemonstration"),
  power_by_effect_size = jaspNg::opt_bool(default = TRUE, alias = "powerByEffectSize"),
  power_by_sample_size = jaspNg::opt_bool(default = FALSE, alias = "powerBySampleSize"),
  log_sample_size     = jaspNg::opt_bool(default = TRUE,  alias = "logSampleSize"),
  text                = jaspNg::opt_bool(default = TRUE),
  first_group_mean    = jaspNg::opt_number(default = 0.0, alias = "firstGroupMean"),
  second_group_mean   = jaspNg::opt_number(default = 0.0, alias = "secondGroupMean"),
  test_value          = jaspNg::opt_number(default = 0.0, alias = "testValue"),
  first_group_sd      = jaspNg::opt_number(default = 1.0, alias = "firstGroupSd"),
  population_sd       = jaspNg::opt_number(default = 1.0, alias = "populationSd"),
  second_group_sd     = jaspNg::opt_number(default = 1.0, alias = "secondGroupSd"),
  effect_direction_synthetic_dataset = jaspNg::opt_enum(
    c("less", "greater"),
    default = "greater",
    alias   = "effectDirectionSyntheticDataset"
  ),
  save_dataset = jaspNg::opt_bool(default = FALSE, alias = "saveDataset"),
  save_path    = jaspNg::opt_string(default = "", alias = "savePath"),
  set_seed     = jaspNg::opt_bool(default = FALSE, alias = "setSeed"),
  seed         = jaspNg::opt_int(default = 1L),
  plot_width   = jaspNg::opt_int(default = 480L, alias = "plotWidth"),
  plot_height  = jaspNg::opt_int(default = 350L, alias = "plotHeight")
)

# ── 2. GroupSequentialDesign ──────────────────────────────────────────────────

GroupSequentialDesignOptions <- jaspNg::jasp_options(
  design_type = jaspNg::opt_enum(
    c("oneSided", "twoSidedSymmetric", "twoSidedAsymmetricBinding", "twoSidedAsymmetricNonBinding"),
    default = "oneSided",
    alias   = "designType"
  ),
  text  = jaspNg::opt_bool(default = TRUE),
  alpha = jaspNg::opt_number(default = 0.025),
  power = jaspNg::opt_number(default = 0.9),
  sample_size_mode = jaspNg::opt_enum(
    c("generic", "fixedDesign", "effectSize"),
    default = "generic",
    alias   = "sampleSizeMode"
  ),
  fixed_sample_size = jaspNg::opt_int(default = 100L, alias = "fixedSampleSize"),
  effect_scale = jaspNg::opt_enum(
    c(
      "canonicalDelta",
      "oneSamplePairedSmd",
      "independentSamplesSmd",
      "meanDifferenceOneSamplePaired",
      "meanDifferenceIndependentSamples",
      "twoSampleBinary",
      "survivalHazardRatio"
    ),
    default = "canonicalDelta",
    alias   = "effectScale"
  ),
  effect_size                  = jaspNg::opt_number(default = 0.5, alias = "effectSize"),
  natural_effect_size          = jaspNg::opt_number(default = 0.5, alias = "naturalEffectSize"),
  effect_standard_deviation    = jaspNg::opt_number(default = 1.0, alias = "effectStandardDeviation"),
  sample_size_allocation_ratio = jaspNg::opt_number(default = 1.0, alias = "sampleSizeAllocationRatio"),
  binary_input_mode = jaspNg::opt_enum(
    c("baselineEffect", "eventRates"),
    default = "baselineEffect",
    alias   = "binaryInputMode"
  ),
  binary_event_rate_group_1   = jaspNg::opt_number(default = 0.5, alias = "binaryEventRateGroup1"),
  binary_event_rate_group_2   = jaspNg::opt_number(default = 0.4, alias = "binaryEventRateGroup2"),
  binary_baseline_event_rate  = jaspNg::opt_number(default = 0.5, alias = "binaryBaselineEventRate"),
  binary_effect_scale = jaspNg::opt_enum(
    c("riskDifference", "riskRatio", "oddsRatio"),
    default = "riskDifference",
    alias   = "binaryEffectScale"
  ),
  binary_alternative_effect   = jaspNg::opt_number(default = 0.1, alias = "binaryAlternativeEffect"),
  binary_null_risk_difference = jaspNg::opt_number(default = 0.0, alias = "binaryNullRiskDifference"),
  binary_null_risk_ratio      = jaspNg::opt_number(default = 1.0, alias = "binaryNullRiskRatio"),
  binary_null_odds_ratio      = jaspNg::opt_number(default = 1.0, alias = "binaryNullOddsRatio"),
  hazard_ratio                = jaspNg::opt_number(default = 1.3, alias = "hazardRatio"),
  null_hazard_ratio           = jaspNg::opt_number(default = 1.0, alias = "nullHazardRatio"),
  survival_information_method = jaspNg::opt_enum(
    c("events", "nSurvival", "gsSurv"),
    default = "events",
    alias   = "survivalInformationMethod"
  ),
  survival_control_hazard   = jaspNg::opt_number(default = 0.1155, alias = "survivalControlHazard"),
  survival_dropout_hazard   = jaspNg::opt_number(default = 0.0, alias = "survivalDropoutHazard"),
  survival_accrual_duration = jaspNg::opt_number(default = 12.0, alias = "survivalAccrualDuration"),
  survival_minimum_followup = jaspNg::opt_number(default = 12.0, alias = "survivalMinimumFollowup"),
  survival_entry = jaspNg::opt_enum(
    c("unif", "expo"),
    default = "unif",
    alias   = "survivalEntry"
  ),
  survival_entry_gamma     = jaspNg::opt_number(default = 0.1, alias = "survivalEntryGamma"),
  survival_accrual_rate    = jaspNg::opt_number(default = 1.0, alias = "survivalAccrualRate"),
  survival_gs_surv_method = jaspNg::opt_enum(
    c("LachinFoulkes", "Schoenfeld", "Freedman", "BernsteinLagakos"),
    default = "LachinFoulkes",
    alias   = "survivalGsSurvMethod"
  ),
  number_of_looks = jaspNg::opt_int(default = 3L, alias = "numberOfLooks"),
  timing_mode = jaspNg::opt_enum(
    c("even", "custom"),
    default = "even",
    alias   = "timingMode"
  ),
  timing = jaspNg::opt_string(default = "0.33, 0.67, 1"),
  upper_boundary = jaspNg::opt_enum(
    c("obrienFleming", "pocock", "wangTsiatis", "hwangShihDeCani", "kimDeMetsPower"),
    default = "obrienFleming",
    alias   = "upperBoundary"
  ),
  upper_boundary_parameter = jaspNg::opt_number(default = 0.25, alias = "upperBoundaryParameter"),
  lower_boundary = jaspNg::opt_enum(
    c("obrienFleming", "pocock", "hwangShihDeCani", "kimDeMetsPower"),
    default = "hwangShihDeCani",
    alias   = "lowerBoundary"
  ),
  lower_boundary_parameter     = jaspNg::opt_number(default = -2.0, alias = "lowerBoundaryParameter"),
  design_summary               = jaspNg::opt_bool(default = TRUE,  alias = "designSummary"),
  sample_size_summary          = jaspNg::opt_bool(default = TRUE,  alias = "sampleSizeSummary"),
  stopping_boundaries_table    = jaspNg::opt_bool(default = TRUE,  alias = "stoppingBoundariesTable"),
  crossing_probabilities_table = jaspNg::opt_bool(default = FALSE, alias = "crossingProbabilitiesTable"),
  boundaries_plot              = jaspNg::opt_bool(default = TRUE,  alias = "boundariesPlot"),
  crossing_probabilities_plot  = jaspNg::opt_bool(default = FALSE, alias = "crossingProbabilitiesPlot"),
  legend_position = jaspNg::opt_enum(
    c("none", "bottom", "right", "rightInside", "top", "left"),
    default = "right",
    alias   = "legendPosition"
  ),
  color_palette   = jaspNg::opt_string(default = "colorblind", alias = "colorPalette"),
  generate_r_code = jaspNg::opt_bool(default = FALSE, alias = "generateRCode"),
  grid_points     = jaspNg::opt_int(default = 18L, alias = "gridPoints"),
  plot_width      = jaspNg::opt_int(default = 520L, alias = "plotWidth"),
  plot_height     = jaspNg::opt_int(default = 350L, alias = "plotHeight")
)

# ── 3 & 4. Shared Bayes Factor Design / Sequential Option Fields ─────────────

.bf_shared_option_fields <- function() {
  list(
    explanatory_text = jaspNg::opt_bool(default = TRUE, alias = "explanatoryText"),
    generate_report  = jaspNg::opt_bool(default = FALSE, alias = "generateReport"),
    generate_report_latex_formatted_output = jaspNg::opt_bool(
      default = FALSE,
      alias   = "generateReportLatexFormattedOutput"
    ),
    calculation_target = jaspNg::opt_enum(
      c("sampleSize", "evidenceProbability"),
      default = "sampleSize",
      alias   = "calculationTarget"
    ),
    conclusive_evidence_threshold_h1 = jaspNg::opt_number(
      default = 10.0,
      alias   = "conclusiveEvidenceThresholdH1"
    ),
    conclusive_evidence_threshold_h0 = jaspNg::opt_number(
      default = 10.0,
      alias   = "conclusiveEvidenceThresholdH0"
    ),
    probability_of_conclusive_evidence_under_h1 = jaspNg::opt_number(
      default = 0.8,
      alias   = "probabilityOfConclusiveEvidenceUnderH1"
    ),
    probability_of_conclusive_evidence_under_h0 = jaspNg::opt_number(
      default = 0.8,
      alias   = "probabilityOfConclusiveEvidenceUnderH0"
    ),
    sample_size_basis = jaspNg::opt_enum(
      c("eachHypothesis", "bothHypotheses", "alternativeHypothesis", "nullHypothesis"),
      default = "eachHypothesis",
      alias   = "sampleSizeBasis"
    ),
    z_test_scale = jaspNg::opt_enum(
      c("standardized", "raw"),
      default = "standardized",
      alias   = "zTestScale"
    ),
    known_standard_deviation     = jaspNg::opt_number(default = 1.0, alias = "knownStandardDeviation"),
    unit_information_sd          = jaspNg::opt_number(default = 1.0, alias = "unitInformationSd"),
    sample_size_allocation_ratio = jaspNg::opt_number(default = 1.0, alias = "sampleSizeAllocationRatio"),
    null_prior_distribution = jaspNg::opt_enum(
      c("point", "normal", "beta"),
      default = "point",
      alias   = "nullPriorDistribution"
    ),
    null_value      = jaspNg::opt_number(default = 0.0, alias = "nullValue"),
    null_proportion = jaspNg::opt_number(default = 0.5, alias = "nullProportion"),
    analysis_prior_distribution = jaspNg::opt_enum(
      c("cauchy", "t", "normal", "point", "normalMomentMode", "normalMomentSpread", "beta"),
      default = "cauchy",
      alias   = "analysisPriorDistribution"
    ),
    analysis_prior_direction = jaspNg::opt_enum(
      c("twoSided", "less", "greater"),
      default = "greater",
      alias   = "analysisPriorDirection"
    ),
    analysis_prior_location   = jaspNg::opt_number(default = 0.5, alias = "analysisPriorLocation"),
    analysis_prior_mean       = jaspNg::opt_number(default = 0.0, alias = "analysisPriorMean"),
    analysis_prior_scale      = jaspNg::opt_number(default = 0.707, alias = "analysisPriorScale"),
    analysis_prior_spread     = jaspNg::opt_number(default = 0.354, alias = "analysisPriorSpread"),
    analysis_prior_mode       = jaspNg::opt_number(default = 0.5, alias = "analysisPriorMode"),
    t_prior_location          = jaspNg::opt_number(default = 0.0, alias = "tPriorLocation"),
    t_prior_scale             = jaspNg::opt_number(default = 0.707, alias = "tPriorScale"),
    t_prior_degrees_of_freedom = jaspNg::opt_number(default = 1.0, alias = "tPriorDegreesOfFreedom"),
    analysis_prior_successes  = jaspNg::opt_number(default = 1.0, alias = "analysisPriorSuccesses"),
    analysis_prior_failures   = jaspNg::opt_number(default = 1.0, alias = "analysisPriorFailures"),
    design_null_prior_distribution = jaspNg::opt_enum(
      c("point", "normal"),
      default = "point",
      alias   = "designNullPriorDistribution"
    ),
    design_null_prior_mean               = jaspNg::opt_number(default = 0.0, alias = "designNullPriorMean"),
    design_null_prior_standard_deviation = jaspNg::opt_number(default = 0.1, alias = "designNullPriorStandardDeviation"),
    binomial_design_null_prior_distribution = jaspNg::opt_enum(
      c("point", "beta"),
      default = "point",
      alias   = "binomialDesignNullPriorDistribution"
    ),
    design_null_proportion             = jaspNg::opt_number(default = 0.5, alias = "designNullProportion"),
    design_null_prior_successes        = jaspNg::opt_number(default = 1.0, alias = "designNullPriorSuccesses"),
    design_null_prior_failures         = jaspNg::opt_number(default = 1.0, alias = "designNullPriorFailures"),
    design_null_prior_lower_truncation = jaspNg::opt_number(default = 0.0, alias = "designNullPriorLowerTruncation"),
    design_null_prior_upper_truncation = jaspNg::opt_number(default = 0.5, alias = "designNullPriorUpperTruncation"),
    design_prior_distribution = jaspNg::opt_enum(
      c("point", "normal"),
      default = "point",
      alias   = "designPriorDistribution"
    ),
    design_prior_mean               = jaspNg::opt_number(default = 0.5, alias = "designPriorMean"),
    design_prior_standard_deviation = jaspNg::opt_number(default = 0.1, alias = "designPriorStandardDeviation"),
    binomial_design_prior_distribution = jaspNg::opt_enum(
      c("point", "beta"),
      default = "point",
      alias   = "binomialDesignPriorDistribution"
    ),
    design_proportion             = jaspNg::opt_number(default = 0.6, alias = "designProportion"),
    design_prior_successes        = jaspNg::opt_number(default = 1.0, alias = "designPriorSuccesses"),
    design_prior_failures         = jaspNg::opt_number(default = 1.0, alias = "designPriorFailures"),
    design_prior_lower_truncation = jaspNg::opt_number(default = 0.0, alias = "designPriorLowerTruncation"),
    design_prior_upper_truncation = jaspNg::opt_number(default = 1.0, alias = "designPriorUpperTruncation"),
    design_summary         = jaspNg::opt_bool(default = TRUE,  alias = "designSummary"),
    evidence_probabilities = jaspNg::opt_bool(default = TRUE,  alias = "evidenceProbabilities"),
    design_specification   = jaspNg::opt_bool(default = TRUE,  alias = "designSpecification"),
    combine_h1_h0_figures  = jaspNg::opt_bool(default = FALSE, alias = "combineH1H0Figures"),
    design_prior_distribution_figure      = jaspNg::opt_bool(default = TRUE,  alias = "designPriorDistributionFigure"),
    analysis_prior_distribution_figure    = jaspNg::opt_bool(default = TRUE,  alias = "analysisPriorDistributionFigure"),
    combine_design_analysis_prior_figures = jaspNg::opt_bool(default = FALSE, alias = "combineDesignAnalysisPriorFigures"),
    legend_position = jaspNg::opt_enum(
      c("none", "bottom", "right", "rightInside", "top", "left"),
      default = "right",
      alias   = "legendPosition"
    ),
    color_palette = jaspNg::opt_string(default = "colorblind", alias = "colorPalette"),
    observed_data_analysis_input = jaspNg::opt_enum(
      c("summaryStatistics", "columns"),
      default = "summaryStatistics",
      alias   = "observedDataAnalysisInput"
    ),
    observed_successes            = jaspNg::opt_int(default = 0L, alias = "observedSuccesses"),
    observed_failures             = jaspNg::opt_int(default = 0L, alias = "observedFailures"),
    observed_effect_size          = jaspNg::opt_number(default = 0.0, alias = "observedEffectSize"),
    observed_standard_error       = jaspNg::opt_number(default = 0.0, alias = "observedStandardError"),
    observed_t                    = jaspNg::opt_number(default = 0.0, alias = "observedT"),
    observed_cohens_d             = jaspNg::opt_number(default = 0.0, alias = "observedCohensD"),
    observed_mean_1               = jaspNg::opt_number(default = 0.0, alias = "observedMean1"),
    observed_sd_1                 = jaspNg::opt_number(default = 1.0, alias = "observedSd1"),
    observed_mean_2               = jaspNg::opt_number(default = 0.0, alias = "observedMean2"),
    observed_sd_2                 = jaspNg::opt_number(default = 1.0, alias = "observedSd2"),
    observed_mean                 = jaspNg::opt_number(default = 0.0, alias = "observedMean"),
    observed_mean_difference      = jaspNg::opt_number(default = 0.0, alias = "observedMeanDifference"),
    observed_sd                   = jaspNg::opt_number(default = 1.0, alias = "observedSd"),
    observed_sd_difference        = jaspNg::opt_number(default = 1.0, alias = "observedSdDifference"),
    observed_sample_size          = jaspNg::opt_int(default = 0L, alias = "observedSampleSize"),
    observed_sample_size_group_1  = jaspNg::opt_int(default = 0L, alias = "observedSampleSizeGroup1"),
    observed_sample_size_group_2  = jaspNg::opt_int(default = 0L, alias = "observedSampleSizeGroup2"),
    observed_input_type = jaspNg::opt_enum(
      c("tAndN", "cohensD", "meansAndSDs", "meanDiffAndSD", "meanAndSD"),
      default = "tAndN",
      alias   = "observedInputType"
    ),
    observed_variable            = jaspNg::opt_var(default = NULL, alias = "observedVariable"),
    observed_variable_pairs      = jaspNg::opt_pairs(default = list(), alias = "observedVariablePairs"),
    observed_dependent_variable  = jaspNg::opt_var(default = NULL, alias = "observedDependentVariable"),
    observed_grouping_variable   = jaspNg::opt_var(default = NULL, alias = "observedGroupingVariable"),
    observed_proportion_variable = jaspNg::opt_var(default = NULL, alias = "observedProportionVariable"),
    observed_success_value       = jaspNg::opt_any(default = "1", alias = "observedSuccessValue"),
    generate_r_code              = jaspNg::opt_bool(default = FALSE, alias = "generateRCode"),
    t_search_range_mode = jaspNg::opt_enum(
      c("adaptive", "custom"),
      default = "adaptive",
      alias   = "tSearchRangeMode"
    ),
    t_search_range_lower = jaspNg::opt_number(default = -5.0, alias = "tSearchRangeLower"),
    t_search_range_upper = jaspNg::opt_number(default = 5.0, alias = "tSearchRangeUpper"),
    curve_points         = jaspNg::opt_int(default = 100L, alias = "curvePoints"),
    plot_width           = jaspNg::opt_int(default = 520L, alias = "plotWidth"),
    plot_height          = jaspNg::opt_int(default = 350L, alias = "plotHeight")
  )
}

BayesFactorDesignOptions <- do.call(
  jaspNg::jasp_options,
  c(
    list(
      statistical_test = jaspNg::opt_enum(
        c(
          "independentSamplesTTest",
          "pairedSamplesTTest",
          "oneSampleTTest",
          "independentSamplesZTest",
          "pairedSamplesZTest",
          "oneSampleZTest",
          "oneSampleProportion",
          "generalZApproximation"
        ),
        default = "independentSamplesTTest",
        alias   = "statisticalTest"
      ),
      sample_size                          = jaspNg::opt_int(default = 100L, alias = "sampleSize"),
      evidence_probabilities_by_effect_size = jaspNg::opt_bool(default = FALSE, alias = "evidenceProbabilitiesByEffectSize"),
      evidence_probabilities_by_sample_size = jaspNg::opt_bool(default = FALSE, alias = "evidenceProbabilitiesBySampleSize"),
      log_sample_size_axis                 = jaspNg::opt_bool(default = TRUE,  alias = "logSampleSizeAxis"),
      minimum_sample_size                  = jaspNg::opt_int(default = 10L,   alias = "minimumSampleSize"),
      maximum_sample_size                  = jaspNg::opt_int(default = 10000L, alias = "maximumSampleSize")
    ),
    .bf_shared_option_fields()
  )
)

BayesFactorSequentialDesignOptions <- do.call(
  jaspNg::jasp_options,
  c(
    list(
      statistical_test = jaspNg::opt_enum(
        c(
          "independentSamplesTTest",
          "pairedSamplesTTest",
          "oneSampleTTest",
          "independentSamplesZTest",
          "pairedSamplesZTest",
          "oneSampleZTest",
          "generalZApproximation"
        ),
        default = "independentSamplesTTest",
        alias   = "statisticalTest"
      ),
      look_schedule_type = jaspNg::opt_enum(
        c("even", "increase", "custom"),
        default = "even",
        alias   = "lookScheduleType"
      ),
      number_of_looks            = jaspNg::opt_int(default = 5L, alias = "numberOfLooks"),
      first_information_fraction = jaspNg::opt_number(default = 0.2, alias = "firstInformationFraction"),
      initial_sample_size        = jaspNg::opt_int(default = 20L, alias = "initialSampleSize"),
      sample_size_increase_per_look = jaspNg::opt_int(default = 20L, alias = "sampleSizeIncreasePerLook"),
      maximum_sample_size        = jaspNg::opt_int(default = 100L, alias = "maximumSampleSize"),
      sample_size_schedule       = jaspNg::opt_string(default = "20, 40, 60, 80, 100", alias = "sampleSizeSchedule"),
      sample_size_schedule_group_2 = jaspNg::opt_string(default = "20, 40, 60, 80, 100", alias = "sampleSizeScheduleGroup2"),
      information_fraction_schedule = jaspNg::opt_string(default = "0.2, 0.4, 0.6, 0.8, 1", alias = "informationFractionSchedule"),
      sample_size_summary                 = jaspNg::opt_bool(default = TRUE,  alias = "sampleSizeSummary"),
      cumulative_evidence_probabilities   = jaspNg::opt_bool(default = FALSE, alias = "cumulativeEvidenceProbabilities"),
      incremental_stopping_probabilities  = jaspNg::opt_bool(default = FALSE, alias = "incrementalStoppingProbabilities"),
      stopping_boundaries_table           = jaspNg::opt_bool(default = FALSE, alias = "stoppingBoundariesTable"),
      cumulative_evidence_probabilities_plot = jaspNg::opt_bool(default = FALSE, alias = "cumulativeEvidenceProbabilitiesPlot"),
      stopping_boundaries_plot            = jaspNg::opt_bool(default = FALSE, alias = "stoppingBoundariesPlot"),
      lower_search_bound_for_maximum_sample_size = jaspNg::opt_int(default = 20L, alias = "lowerSearchBoundForMaximumSampleSize"),
      upper_search_bound_for_maximum_sample_size = jaspNg::opt_int(default = 10000L, alias = "upperSearchBoundForMaximumSampleSize"),
      sample_size_search_strategy = jaspNg::opt_enum(
        c("adaptive", "exhaustive"),
        default = "adaptive",
        alias   = "sampleSizeSearchStrategy"
      ),
      exact_integration_over_all_regions = jaspNg::opt_bool(default = FALSE, alias = "exactIntegrationOverAllRegions"),
      integration_method = jaspNg::opt_enum(
        c("lpmvnorm", "pmvnorm"),
        default = "lpmvnorm",
        alias   = "integrationMethod"
      ),
      integration_grid_points        = jaspNg::opt_int(default = 10000L, alias = "integrationGridPoints"),
      integration_absolute_tolerance = jaspNg::opt_number(default = 1e-6, alias = "integrationAbsoluteTolerance"),
      integration_relative_tolerance = jaspNg::opt_number(default = 0.0, alias = "integrationRelativeTolerance"),
      integration_maximum_points     = jaspNg::opt_int(default = 25000L, alias = "integrationMaximumPoints")
    ),
    .bf_shared_option_fields()
  )
)
