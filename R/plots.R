# Native theme-free Vega-Lite v6 plot builders for `jaspPowerNg` using `jaspGraphsNg`.
# Strict VL6 hygiene:
#   - Zero ggplot2 / viridis / jaspGraphs / base R plot() calls
#   - clip = TRUE on all curves, ribbons, rectangles, rules, and points
#   - Lazy data.frame inside vl_chart() (never pre-serialize vl_spec())
#   - Explicit as.list() on 1-element vl_scale() domain/range
#   - Identical legend objects across layers sharing color/strokeDash + vl_resolve_scale/legend
#   - legends.length >= 1 on every multi-series plot (unless legendPosition == "none")

# ── Classical Power Plots ─────────────────────────────────────────────────────

.pwr_es_symbol <- function(test) {
  if (test %in% c("independentSamplesTTest", "pairedSamplesTTest", "oneSampleTTest", "oneSampleZTest")) {
    return("|\u03B4|")
  }
  if (test %in% c("oneSampleProportion", "twoSamplesProportion")) {
    return("|h|")
  }
  if (test %in% c("oneSampleVarianceRatio", "twoSamplesVarianceRatio")) {
    return("\u03C1")
  }
  "\u03BB"
}

.pwr_is_two_sample_test <- function(test) {
  test %in% c("independentSamplesTTest", "twoSamplesProportion", "twoSamplesVarianceRatio", "twoSamplesPoisson")
}

.pwr_is_var_test <- function(test) {
  test %in% c("oneSampleVarianceRatio", "twoSamplesVarianceRatio")
}

.pwr_plot_contour <- function(grid, test, width = 480L, height = 350L) {
  es_sym <- .pwr_es_symbol(test)
  x_title <- if (.pwr_is_two_sample_test(test)) "Sample size (group 1)" else "Sample size (N)"
  y_title <- if (.pwr_is_var_test(test)) {
    sprintf("Hypothetical variance ratio (%s)", es_sym)
  } else {
    sprintf("Hypothetical effect size (%s)", es_sym)
  }

  x_scale <- jaspGraphsNg::vl_scale(type = "log", domain = c(grid$n_min, grid$n_max), nice = FALSE)
  y_scale <- jaspGraphsNg::vl_scale(domain = c(grid$d_min, grid$d_max), nice = FALSE)

  df_rect <- data.frame(
    x1    = as.numeric(grid$x1),
    x2    = as.numeric(grid$x2),
    y1    = as.numeric(grid$y1),
    y2    = as.numeric(grid$y2),
    power = as.numeric(grid$power),
    stringsAsFactors = FALSE
  )

  heat <- jaspGraphsNg::vl_chart(df_rect) |>
    jaspGraphsNg::vl_mark_rect(clip = TRUE, opacity = 0.82) |>
    jaspGraphsNg::vl_encode(
      x     = jaspGraphsNg::vl_q("x1", title = x_title, scale = x_scale),
      x2    = jaspGraphsNg::vl_field("x2"),
      y     = jaspGraphsNg::vl_q("y1", title = y_title, scale = y_scale),
      y2    = jaspGraphsNg::vl_field("y2"),
      color = jaspGraphsNg::vl_q(
        "power",
        title  = "Power",
        scale  = jaspGraphsNg::vl_scale(scheme = "viridis", domain = c(0.0, 1.0)),
        legend = jaspGraphsNg::vl_legend(title = "Power")
      ),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("x1:Q", title = x_title, format = ".0f"),
        jaspGraphsNg::vl_tooltip("y1:Q", title = y_title, format = ".3f"),
        jaspGraphsNg::vl_tooltip("power:Q", title = "Power", format = ".3f")
      )
    )

  dn <- as.numeric(grid$design_n)
  dd <- as.numeric(grid$design_d)

  vseg <- jaspGraphsNg::vl_chart(data.frame(x = dn, y1 = grid$d_min, y2 = dd)) |>
    jaspGraphsNg::vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.5, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x  = jaspGraphsNg::vl_q("x", title = x_title, scale = x_scale),
      y  = jaspGraphsNg::vl_q("y1", title = y_title, scale = y_scale),
      y2 = jaspGraphsNg::vl_field("y2")
    )

  hseg <- jaspGraphsNg::vl_chart(data.frame(x1 = grid$n_min, x2 = dn, y = dd)) |>
    jaspGraphsNg::vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.5, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x  = jaspGraphsNg::vl_q("x1", title = x_title, scale = x_scale),
      x2 = jaspGraphsNg::vl_field("x2"),
      y  = jaspGraphsNg::vl_q("y", title = y_title, scale = y_scale)
    )

  pt <- jaspGraphsNg::vl_chart(data.frame(x = dn, y = dd)) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = 90, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("x", title = x_title, scale = x_scale),
      y = jaspGraphsNg::vl_q("y", title = y_title, scale = y_scale),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("x:Q", title = x_title, format = ".0f"),
        jaspGraphsNg::vl_tooltip("y:Q", title = y_title, format = ".3f")
      )
    )

  jaspGraphsNg::vl_layer(heat, vseg, hseg, pt) |>
    jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}

.pwr_plot_curve_es <- function(curve, test, width = 480L, height = 350L) {
  es_sym <- .pwr_es_symbol(test)
  x_title <- if (.pwr_is_var_test(test)) {
    sprintf("Hypothetical variance ratio (%s)", es_sym)
  } else {
    sprintf("Hypothetical effect size (%s)", es_sym)
  }
  x_scale <- jaspGraphsNg::vl_scale(domain = c(curve$d_min, curve$d_max), nice = FALSE)
  y_scale <- jaspGraphsNg::vl_scale(domain = c(0.0, 1.0), nice = FALSE)

  idx <- seq_len(10L)
  df_bands <- data.frame(
    x1   = rep(curve$d_min, 10L),
    x2   = rep(curve$d_max, 10L),
    y1   = (idx - 1L) * 0.1,
    y2   = idx * 0.1,
    band = (idx - 0.5) * 0.1
  )

  bg <- jaspGraphsNg::vl_chart(df_bands) |>
    jaspGraphsNg::vl_mark_rect(clip = TRUE, opacity = 0.22) |>
    jaspGraphsNg::vl_encode(
      x     = jaspGraphsNg::vl_q("x1", title = x_title, scale = x_scale),
      x2    = jaspGraphsNg::vl_field("x2"),
      y     = jaspGraphsNg::vl_q("y1", title = "Power", scale = y_scale),
      y2    = jaspGraphsNg::vl_field("y2"),
      color = jaspGraphsNg::vl_q(
        "band",
        scale  = jaspGraphsNg::vl_scale(scheme = "viridis", domain = c(0.0, 1.0)),
        legend = NULL
      )
    )

  df_curve <- data.frame(x = as.numeric(curve$x), y = as.numeric(curve$y))
  line_layer <- jaspGraphsNg::vl_chart(df_curve) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2.5, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("x", title = x_title, scale = x_scale),
      y = jaspGraphsNg::vl_q("y", title = "Power", scale = y_scale),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("x:Q", title = x_title, format = ".3f"),
        jaspGraphsNg::vl_tooltip("y:Q", title = "Power", format = ".3f")
      )
    )

  dd <- as.numeric(curve$design_d)
  dp <- as.numeric(curve$design_power)

  vseg <- jaspGraphsNg::vl_chart(data.frame(x = dd, y1 = 0.0, y2 = dp)) |>
    jaspGraphsNg::vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.5, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x  = jaspGraphsNg::vl_q("x", title = x_title, scale = x_scale),
      y  = jaspGraphsNg::vl_q("y1", title = "Power", scale = y_scale),
      y2 = jaspGraphsNg::vl_field("y2")
    )

  hseg <- jaspGraphsNg::vl_chart(data.frame(x1 = curve$d_min, x2 = dd, y = dp)) |>
    jaspGraphsNg::vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.5, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x  = jaspGraphsNg::vl_q("x1", title = x_title, scale = x_scale),
      x2 = jaspGraphsNg::vl_field("x2"),
      y  = jaspGraphsNg::vl_q("y", title = "Power", scale = y_scale)
    )

  pt <- jaspGraphsNg::vl_chart(data.frame(x = dd, y = dp)) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = 80, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("x", title = x_title, scale = x_scale),
      y = jaspGraphsNg::vl_q("y", title = "Power", scale = y_scale),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("x:Q", title = x_title, format = ".3f"),
        jaspGraphsNg::vl_tooltip("y:Q", title = "Power", format = ".3f")
      )
    )

  jaspGraphsNg::vl_layer(bg, line_layer, vseg, hseg, pt) |>
    jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}

.pwr_plot_curve_n <- function(curve, test, log_x = TRUE, width = 480L, height = 350L) {
  x_title <- if (.pwr_is_two_sample_test(test)) "Sample size (group 1)" else "Sample size (N)"
  x_scale <- jaspGraphsNg::vl_scale(
    type   = if (isTRUE(log_x)) "log" else "linear",
    domain = c(curve$n_min, curve$n_max),
    nice   = FALSE
  )
  y_scale <- jaspGraphsNg::vl_scale(domain = c(0.0, 1.0), nice = FALSE)

  idx <- seq_len(10L)
  df_bands <- data.frame(
    x1   = rep(curve$n_min, 10L),
    x2   = rep(curve$n_max, 10L),
    y1   = (idx - 1L) * 0.1,
    y2   = idx * 0.1,
    band = (idx - 0.5) * 0.1
  )

  bg <- jaspGraphsNg::vl_chart(df_bands) |>
    jaspGraphsNg::vl_mark_rect(clip = TRUE, opacity = 0.22) |>
    jaspGraphsNg::vl_encode(
      x     = jaspGraphsNg::vl_q("x1", title = x_title, scale = x_scale),
      x2    = jaspGraphsNg::vl_field("x2"),
      y     = jaspGraphsNg::vl_q("y1", title = "Power", scale = y_scale),
      y2    = jaspGraphsNg::vl_field("y2"),
      color = jaspGraphsNg::vl_q(
        "band",
        scale  = jaspGraphsNg::vl_scale(scheme = "viridis", domain = c(0.0, 1.0)),
        legend = NULL
      )
    )

  df_curve <- data.frame(x = as.numeric(curve$x), y = as.numeric(curve$y))
  line_layer <- jaspGraphsNg::vl_chart(df_curve) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2.5, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("x", title = x_title, scale = x_scale),
      y = jaspGraphsNg::vl_q("y", title = "Power", scale = y_scale),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("x:Q", title = x_title, format = ".0f"),
        jaspGraphsNg::vl_tooltip("y:Q", title = "Power", format = ".3f")
      )
    )

  dn <- as.numeric(curve$design_n)
  dp <- as.numeric(curve$design_power)

  vseg <- jaspGraphsNg::vl_chart(data.frame(x = dn, y1 = 0.0, y2 = dp)) |>
    jaspGraphsNg::vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.5, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x  = jaspGraphsNg::vl_q("x", title = x_title, scale = x_scale),
      y  = jaspGraphsNg::vl_q("y1", title = "Power", scale = y_scale),
      y2 = jaspGraphsNg::vl_field("y2")
    )

  hseg <- jaspGraphsNg::vl_chart(data.frame(x1 = curve$n_min, x2 = dn, y = dp)) |>
    jaspGraphsNg::vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.5, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x  = jaspGraphsNg::vl_q("x1", title = x_title, scale = x_scale),
      x2 = jaspGraphsNg::vl_field("x2"),
      y  = jaspGraphsNg::vl_q("y", title = "Power", scale = y_scale)
    )

  pt <- jaspGraphsNg::vl_chart(data.frame(x = dn, y = dp)) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = 80, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x = jaspGraphsNg::vl_q("x", title = x_title, scale = x_scale),
      y = jaspGraphsNg::vl_q("y", title = "Power", scale = y_scale),
      tooltip = list(
        jaspGraphsNg::vl_tooltip("x:Q", title = x_title, format = ".0f"),
        jaspGraphsNg::vl_tooltip("y:Q", title = "Power", format = ".3f")
      )
    )

  jaspGraphsNg::vl_layer(bg, line_layer, vseg, hseg, pt) |>
    jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}

.pwr_plot_demonstration <- function(demo, test, width = 480L, height = 320L) {
  es_sym <- demo$es_symbol %||% .pwr_es_symbol(test)
  x_title <- if (.pwr_is_var_test(test)) {
    sprintf("Observed variance ratio (%s)", es_sym)
  } else {
    sprintf("Observed effect size (%s)", es_sym)
  }
  x_scale <- jaspGraphsNg::vl_scale(domain = c(demo$x_min, demo$x_max), nice = FALSE)
  y_scale <- jaspGraphsNg::vl_scale(domain = c(0.0, demo$y_max), nice = FALSE)

  labels <- c("Null (H\u2080)", "Alternative (H\u2081)")
  colors <- .pwr_resolve_palette("colorblind", 2L)

  df_curves <- data.frame(
    x          = c(demo$x0, demo$x1),
    y          = c(demo$y0, demo$y1),
    hypothesis = c(rep(labels[1L], length(demo$x0)), rep(labels[2L], length(demo$x1))),
    stringsAsFactors = FALSE
  )

  col_enc <- jaspGraphsNg::vl_n(
    "hypothesis",
    title  = "Distribution",
    scale  = .pwr_vl_color_scale(labels, colors),
    legend = jaspGraphsNg::vl_legend(title = "Distribution", orient = "top")
  )

  area_layer <- jaspGraphsNg::vl_chart(df_curves) |>
    jaspGraphsNg::vl_mark_area(opacity = 0.42, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x     = jaspGraphsNg::vl_q("x", title = x_title, scale = x_scale),
      y     = jaspGraphsNg::vl_q("y", title = "Probability Density", scale = y_scale, stack = NULL),
      color = col_enc,
      tooltip = list(
        jaspGraphsNg::vl_tooltip("hypothesis:N", title = "Distribution"),
        jaspGraphsNg::vl_tooltip("x:Q", title = x_title, format = ".3f"),
        jaspGraphsNg::vl_tooltip("y:Q", title = "Density", format = ".4f")
      )
    )

  outline_layer <- jaspGraphsNg::vl_chart(df_curves) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2.0, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x     = jaspGraphsNg::vl_q("x", title = x_title, scale = x_scale),
      y     = jaspGraphsNg::vl_q("y", title = "Probability Density", scale = y_scale),
      color = col_enc
    )

  layers <- list(area_layer, outline_layer)

  if (is.finite(demo$rect_hi) && is.finite(demo$rect_lo) && demo$rect_hi > demo$rect_lo) {
    df_rect <- data.frame(x1 = demo$rect_lo, x2 = demo$rect_hi, y1 = 0.0, y2 = demo$y_max)
    rect_layer <- jaspGraphsNg::vl_chart(df_rect) |>
      jaspGraphsNg::vl_mark_rect(opacity = 0.16, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x  = jaspGraphsNg::vl_q("x1", title = x_title, scale = x_scale),
        x2 = jaspGraphsNg::vl_field("x2"),
        y  = jaspGraphsNg::vl_q("y1", title = "Probability Density", scale = y_scale),
        y2 = jaspGraphsNg::vl_field("y2")
      )
    layers[[length(layers) + 1L]] <- rect_layer
  }

  if (length(demo$crit_lines) > 0L) {
    df_crit <- data.frame(x = as.numeric(demo$crit_lines))
    crit_layer <- jaspGraphsNg::vl_chart(df_crit) |>
      jaspGraphsNg::vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.5, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x = jaspGraphsNg::vl_q("x", title = x_title, scale = x_scale)
      )
    layers[[length(layers) + 1L]] <- crit_layer
  }

  jaspGraphsNg::vl_layer(layers) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared") |>
    jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}

# ── Group Sequential Design Plots ─────────────────────────────────────────────

.gsd_plot_boundaries <- function(df, legend_pos = "right", palette = "colorblind",
                                 width = 520L, height = 350L) {
  dom <- unique(as.character(df$boundary))
  ordered_dom <- intersect(c("Lower", "Upper"), dom)
  if (length(ordered_dom) == 0L) ordered_dom <- dom
  colors <- .pwr_resolve_palette(palette, length(ordered_dom))
  leg <- .pwr_vl_legend(legend_pos, title = "Boundary")

  z_vals <- c(as.numeric(df$z), 0.0)
  z_min <- min(z_vals, na.rm = TRUE)
  z_max <- max(z_vals, na.rm = TRUE)
  pad <- max((z_max - z_min) * 0.08, 0.25)

  x_scale <- jaspGraphsNg::vl_scale(domain = c(0.0, 1.02), nice = FALSE)
  y_scale <- jaspGraphsNg::vl_scale(domain = c(z_min - pad, z_max + pad), nice = TRUE)

  col_enc <- jaspGraphsNg::vl_n(
    "boundary",
    title  = "Boundary",
    scale  = .pwr_vl_color_scale(ordered_dom, colors),
    legend = leg
  )

  zero_rule <- jaspGraphsNg::vl_chart(data.frame(y = 0.0)) |>
    jaspGraphsNg::vl_mark_rule(strokeDash = c(3, 3), strokeWidth = 1.0, opacity = 0.6, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      y = jaspGraphsNg::vl_q("y", title = "Z", scale = y_scale)
    )

  lines <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2.2, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x     = jaspGraphsNg::vl_q("timing", title = "Information fraction", scale = x_scale),
      y     = jaspGraphsNg::vl_q("z", title = "Z", scale = y_scale),
      color = col_enc
    )

  pts <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = 65, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x     = jaspGraphsNg::vl_q("timing", title = "Information fraction", scale = x_scale),
      y     = jaspGraphsNg::vl_q("z", title = "Z", scale = y_scale),
      color = col_enc,
      tooltip = list(
        jaspGraphsNg::vl_tooltip("boundary:N", title = "Boundary"),
        jaspGraphsNg::vl_tooltip("timing:Q", title = "Information fraction", format = ".3f"),
        jaspGraphsNg::vl_tooltip("z:Q", title = "Z", format = ".3f")
      )
    )

  jaspGraphsNg::vl_layer(zero_rule, lines, pts) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared") |>
    jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}

.gsd_plot_crossing <- function(df, looks, legend_pos = "right", palette = "colorblind",
                               width = 520L, height = 350L) {
  dom_b <- unique(as.character(df$boundary))
  ordered_b <- intersect(c("Lower", "Upper", "Upper (non-binding)"), dom_b)
  if (length(ordered_b) == 0L) ordered_b <- dom_b
  colors <- .pwr_resolve_palette(palette, length(ordered_b))

  dom_u <- intersect(c("H\u2080", "H\u2081"), unique(as.character(df$under)))
  if (length(dom_u) == 0L) dom_u <- unique(as.character(df$under))
  dash_map <- list("H\u2080" = c(6, 4), "H\u2081" = c(1, 0))
  dash_patterns <- lapply(dom_u, function(u) dash_map[[u]] %||% c(1, 0))

  x_max <- max(max(looks), 2L)
  x_scale <- jaspGraphsNg::vl_scale(domain = c(1L, x_max), nice = FALSE)
  y_scale <- jaspGraphsNg::vl_scale(domain = c(0.0, 1.0), nice = FALSE)
  x_axis <- jaspGraphsNg::vl_axis(values = as.integer(looks), format = "d")
  y_axis <- jaspGraphsNg::vl_axis(format = "%")

  col_enc <- jaspGraphsNg::vl_n(
    "boundary",
    title  = "Boundary",
    scale  = .pwr_vl_color_scale(ordered_b, colors),
    legend = .pwr_vl_legend(legend_pos, title = "Boundary")
  )
  dash_enc <- jaspGraphsNg::vl_n(
    "under",
    title  = "Under",
    scale  = .pwr_vl_dash_scale(dom_u, dash_patterns),
    legend = .pwr_vl_legend(legend_pos, title = "Under")
  )

  lines <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2.2, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x          = jaspGraphsNg::vl_q("look", title = "Look", scale = x_scale, axis = x_axis),
      y          = jaspGraphsNg::vl_q("probability", title = "Cumulative probability", scale = y_scale, axis = y_axis),
      color      = col_enc,
      strokeDash = dash_enc
    )

  pts <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = 60, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x     = jaspGraphsNg::vl_q("look", title = "Look", scale = x_scale, axis = x_axis),
      y     = jaspGraphsNg::vl_q("probability", title = "Cumulative probability", scale = y_scale, axis = y_axis),
      color = col_enc,
      tooltip = list(
        jaspGraphsNg::vl_tooltip("under:N", title = "Under"),
        jaspGraphsNg::vl_tooltip("boundary:N", title = "Boundary"),
        jaspGraphsNg::vl_tooltip("look:Q", title = "Look", format = "d"),
        jaspGraphsNg::vl_tooltip("probability:Q", title = "Cumulative probability", format = ".3f")
      )
    )

  jaspGraphsNg::vl_layer(lines, pts) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared", strokeDash = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared", strokeDash = "shared") |>
    jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}

# ── Bayes Factor Prior & Evidence Plots ───────────────────────────────────────

.bfd_plot_prior <- function(density_df, spike_df, x_label, x_range, y_range,
                            merged = FALSE, legend_title = "Prior",
                            legend_pos = "right", palette = "colorblind",
                            width = 520L, height = 350L) {
  x_scale <- jaspGraphsNg::vl_scale(domain = as.numeric(x_range), nice = FALSE)
  y_scale <- jaspGraphsNg::vl_scale(domain = as.numeric(y_range), nice = FALSE)

  layers <- list()

  if (isTRUE(merged)) {
    all_hyps <- unique(c(as.character(density_df$hypothesis), as.character(spike_df$hypothesis)))
    hyp_dom <- intersect(c("H\u2081", "H\u2080"), all_hyps)
    if (length(hyp_dom) == 0L) hyp_dom <- all_hyps
    colors <- .pwr_resolve_palette(palette, length(hyp_dom))

    all_types <- unique(c(as.character(density_df$priorType), as.character(spike_df$priorType)))
    type_dom <- intersect(c("Analysis Prior", "Design Prior"), all_types)
    if (length(type_dom) == 0L) type_dom <- all_types
    dash_map <- list("Analysis Prior" = c(1, 0), "Design Prior" = c(6, 4))
    dash_patterns <- lapply(type_dom, function(tp) dash_map[[tp]] %||% c(1, 0))

    col_enc <- jaspGraphsNg::vl_n(
      "hypothesis",
      title  = "Hypothesis",
      scale  = .pwr_vl_color_scale(hyp_dom, colors),
      legend = .pwr_vl_legend(legend_pos, title = "Hypothesis")
    )
    dash_enc <- jaspGraphsNg::vl_n(
      "priorType",
      title  = "Prior",
      scale  = .pwr_vl_dash_scale(type_dom, dash_patterns),
      legend = .pwr_vl_legend(legend_pos, title = "Prior")
    )

    if (nrow(density_df) > 0L) {
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(density_df) |>
        jaspGraphsNg::vl_mark_line(strokeWidth = 2.2, clip = TRUE) |>
        jaspGraphsNg::vl_encode(
          x          = jaspGraphsNg::vl_q("x", title = x_label, scale = x_scale),
          y          = jaspGraphsNg::vl_q("density", title = "Density", scale = y_scale),
          color      = col_enc,
          strokeDash = dash_enc,
          tooltip    = list(
            jaspGraphsNg::vl_tooltip("priorType:N", title = "Prior"),
            jaspGraphsNg::vl_tooltip("hypothesis:N", title = "Hypothesis"),
            jaspGraphsNg::vl_tooltip("x:Q", title = x_label, format = ".3f"),
            jaspGraphsNg::vl_tooltip("density:Q", title = "Density", format = ".4f")
          )
        )
    }

    if (nrow(spike_df) > 0L) {
      spike_df$y0 <- 0.0
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(spike_df) |>
        jaspGraphsNg::vl_mark_rule(strokeWidth = 2.2, clip = TRUE) |>
        jaspGraphsNg::vl_encode(
          x          = jaspGraphsNg::vl_q("x", title = x_label, scale = x_scale),
          y          = jaspGraphsNg::vl_q("y0", title = "Density", scale = y_scale),
          y2         = jaspGraphsNg::vl_field("height"),
          color      = col_enc,
          strokeDash = dash_enc
        )
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(spike_df) |>
        jaspGraphsNg::vl_mark_point(shape = "triangle-up", filled = TRUE, size = 80, clip = TRUE) |>
        jaspGraphsNg::vl_encode(
          x     = jaspGraphsNg::vl_q("x", title = x_label, scale = x_scale),
          y     = jaspGraphsNg::vl_q("height", title = "Density", scale = y_scale),
          color = col_enc,
          tooltip = list(
            jaspGraphsNg::vl_tooltip("priorType:N", title = "Prior"),
            jaspGraphsNg::vl_tooltip("hypothesis:N", title = "Hypothesis"),
            jaspGraphsNg::vl_tooltip("x:Q", title = "Point mass", format = ".3f")
          )
        )
    }

    return(
      jaspGraphsNg::vl_layer(layers) |>
        jaspGraphsNg::vl_resolve_scale(color = "shared", strokeDash = "shared") |>
        jaspGraphsNg::vl_resolve_legend(color = "shared", strokeDash = "shared") |>
        jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
    )
  }

  # Single prior set (Design Prior OR Analysis Prior)
  all_priors <- unique(c(as.character(density_df$prior), as.character(spike_df$prior)))
  prior_dom <- intersect(c("Under H\u2081", "Under H\u2080"), all_priors)
  other_priors <- setdiff(all_priors, prior_dom)
  prior_dom <- c(prior_dom, other_priors)
  colors <- .pwr_resolve_palette(palette, length(prior_dom))

  col_enc <- jaspGraphsNg::vl_n(
    "prior",
    title  = legend_title,
    scale  = .pwr_vl_color_scale(prior_dom, colors),
    legend = .pwr_vl_legend(legend_pos, title = legend_title)
  )

  if (nrow(density_df) > 0L) {
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(density_df) |>
      jaspGraphsNg::vl_mark_line(strokeWidth = 2.2, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x     = jaspGraphsNg::vl_q("x", title = x_label, scale = x_scale),
        y     = jaspGraphsNg::vl_q("density", title = "Density", scale = y_scale),
        color = col_enc,
        tooltip = list(
          jaspGraphsNg::vl_tooltip("prior:N", title = legend_title),
          jaspGraphsNg::vl_tooltip("x:Q", title = x_label, format = ".3f"),
          jaspGraphsNg::vl_tooltip("density:Q", title = "Density", format = ".4f")
        )
      )
  }

  if (nrow(spike_df) > 0L) {
    spike_df$y0 <- 0.0
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(spike_df) |>
      jaspGraphsNg::vl_mark_rule(strokeWidth = 2.2, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x     = jaspGraphsNg::vl_q("x", title = x_label, scale = x_scale),
        y     = jaspGraphsNg::vl_q("y0", title = "Density", scale = y_scale),
        y2    = jaspGraphsNg::vl_field("height"),
        color = col_enc
      )
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(spike_df) |>
      jaspGraphsNg::vl_mark_point(shape = "triangle-up", filled = TRUE, size = 80, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x     = jaspGraphsNg::vl_q("x", title = x_label, scale = x_scale),
        y     = jaspGraphsNg::vl_q("height", title = "Density", scale = y_scale),
        color = col_enc,
        tooltip = list(
          jaspGraphsNg::vl_tooltip("prior:N", title = legend_title),
          jaspGraphsNg::vl_tooltip("x:Q", title = "Point mass", format = ".3f")
        )
      )
  }

  jaspGraphsNg::vl_layer(layers) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared") |>
    jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}

.bfd_plot_evidence_curve <- function(df, x_field, x_label, y_label = "Probability",
                                     log_x = FALSE, target_lines = numeric(0),
                                     show_points = FALSE, x_domain = NULL,
                                     legend_pos = "right", palette = "colorblind",
                                     width = 520L, height = 350L) {
  df <- df[is.finite(df[[x_field]]) & is.finite(df$probability), , drop = FALSE]
  if (nrow(df) == 0L) stop("No finite curve data available.")

  xv <- as.numeric(df[[x_field]])
  if (is.null(x_domain)) {
    lo <- min(xv)
    hi <- max(xv)
    if (lo >= hi) hi <- lo + 1
    x_domain <- c(lo, hi)
  }

  x_scale <- jaspGraphsNg::vl_scale(
    type   = if (isTRUE(log_x)) "log" else "linear",
    domain = as.numeric(x_domain),
    nice   = FALSE
  )
  y_scale <- jaspGraphsNg::vl_scale(domain = c(0.0, 1.0), nice = FALSE)
  y_axis <- jaspGraphsNg::vl_axis(format = "%")

  all_out <- unique(as.character(df$outcome))
  out_dom <- intersect(c("Conclusive", "Inconclusive", "Misleading"), all_out)
  out_dom <- c(out_dom, setdiff(all_out, out_dom))
  colors <- .pwr_resolve_palette(palette, length(out_dom))

  show_under <- ("under" %in% names(df)) && length(unique(as.character(df$under))) > 1L

  col_enc <- jaspGraphsNg::vl_n(
    "outcome",
    title  = "Evidence",
    scale  = .pwr_vl_color_scale(out_dom, colors),
    legend = .pwr_vl_legend(legend_pos, title = "Evidence")
  )

  x_fmt <- if (identical(x_field, "n")) ".0f" else ".3f"
  layers <- list()

  if (show_under) {
    dom_u <- intersect(c("Under H\u2081", "Under H\u2080"), unique(as.character(df$under)))
    if (length(dom_u) == 0L) dom_u <- unique(as.character(df$under))
    dash_map <- list("Under H\u2081" = c(1, 0), "Under H\u2080" = c(6, 4))
    dash_patterns <- lapply(dom_u, function(u) dash_map[[u]] %||% c(1, 0))
    dash_enc <- jaspGraphsNg::vl_n(
      "under",
      title  = "Design Prior",
      scale  = .pwr_vl_dash_scale(dom_u, dash_patterns),
      legend = .pwr_vl_legend(legend_pos, title = "Design Prior")
    )

    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(df) |>
      jaspGraphsNg::vl_mark_line(strokeWidth = 2.2, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x          = jaspGraphsNg::vl_q(x_field, title = x_label, scale = x_scale),
        y          = jaspGraphsNg::vl_q("probability", title = y_label, scale = y_scale, axis = y_axis),
        color      = col_enc,
        strokeDash = dash_enc,
        tooltip    = list(
          jaspGraphsNg::vl_tooltip("under:N", title = "Design Prior"),
          jaspGraphsNg::vl_tooltip("outcome:N", title = "Evidence"),
          jaspGraphsNg::vl_tooltip(paste0(x_field, ":Q"), title = x_label, format = x_fmt),
          jaspGraphsNg::vl_tooltip("probability:Q", title = y_label, format = ".3f")
        )
      )

    if (isTRUE(show_points)) {
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(df) |>
        jaspGraphsNg::vl_mark_point(filled = TRUE, size = 55, clip = TRUE) |>
        jaspGraphsNg::vl_encode(
          x     = jaspGraphsNg::vl_q(x_field, title = x_label, scale = x_scale),
          y     = jaspGraphsNg::vl_q("probability", title = y_label, scale = y_scale, axis = y_axis),
          color = col_enc,
          tooltip = list(
            jaspGraphsNg::vl_tooltip("under:N", title = "Design Prior"),
            jaspGraphsNg::vl_tooltip("outcome:N", title = "Evidence"),
            jaspGraphsNg::vl_tooltip(paste0(x_field, ":Q"), title = x_label, format = x_fmt),
            jaspGraphsNg::vl_tooltip("probability:Q", title = y_label, format = ".3f")
          )
        )
    }
  } else {
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(df) |>
      jaspGraphsNg::vl_mark_line(strokeWidth = 2.2, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x     = jaspGraphsNg::vl_q(x_field, title = x_label, scale = x_scale),
        y     = jaspGraphsNg::vl_q("probability", title = y_label, scale = y_scale, axis = y_axis),
        color = col_enc,
        tooltip = list(
          jaspGraphsNg::vl_tooltip("outcome:N", title = "Evidence"),
          jaspGraphsNg::vl_tooltip(paste0(x_field, ":Q"), title = x_label, format = x_fmt),
          jaspGraphsNg::vl_tooltip("probability:Q", title = y_label, format = ".3f")
        )
      )

    if (isTRUE(show_points)) {
      layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(df) |>
        jaspGraphsNg::vl_mark_point(filled = TRUE, size = 60, clip = TRUE) |>
        jaspGraphsNg::vl_encode(
          x     = jaspGraphsNg::vl_q(x_field, title = x_label, scale = x_scale),
          y     = jaspGraphsNg::vl_q("probability", title = y_label, scale = y_scale, axis = y_axis),
          color = col_enc,
          tooltip = list(
            jaspGraphsNg::vl_tooltip("outcome:N", title = "Evidence"),
            jaspGraphsNg::vl_tooltip(paste0(x_field, ":Q"), title = x_label, format = x_fmt),
            jaspGraphsNg::vl_tooltip("probability:Q", title = y_label, format = ".3f")
          )
        )
    }
  }

  target_lines <- unique(as.numeric(target_lines[is.finite(target_lines)]))
  if (length(target_lines) > 0L) {
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(data.frame(y = target_lines)) |>
      jaspGraphsNg::vl_mark_rule(strokeDash = c(3, 3), strokeWidth = 1.2, opacity = 0.65, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        y = jaspGraphsNg::vl_q("y", title = y_label, scale = y_scale, axis = y_axis)
      )
  }

  spec <- jaspGraphsNg::vl_layer(layers)
  if (show_under) {
    spec <- spec |>
      jaspGraphsNg::vl_resolve_scale(color = "shared", strokeDash = "shared") |>
      jaspGraphsNg::vl_resolve_legend(color = "shared", strokeDash = "shared")
  } else {
    spec <- spec |>
      jaspGraphsNg::vl_resolve_scale(color = "shared") |>
      jaspGraphsNg::vl_resolve_legend(color = "shared")
  }
  spec |> jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}

.bfsd_plot_stopping_boundaries <- function(df, x_label, y_label,
                                           legend_pos = "right", palette = "colorblind",
                                           width = 520L, height = 350L) {
  df <- df[is.finite(df$n) & is.finite(df$criticalValue), , drop = FALSE]
  if (nrow(df) == 0L) stop("No finite stopping boundaries are available for the current settings.")

  n_vals <- as.numeric(df$n)
  n_lo <- min(n_vals)
  n_hi <- max(n_vals)
  if (n_lo >= n_hi) n_hi <- n_lo + 1

  c_vals <- c(as.numeric(df$criticalValue), 0.0)
  y_lo <- min(c_vals)
  y_hi <- max(c_vals)
  pad <- max((y_hi - y_lo) * 0.08, 0.25)

  x_scale <- jaspGraphsNg::vl_scale(domain = c(n_lo, n_hi), nice = FALSE)
  y_scale <- jaspGraphsNg::vl_scale(domain = c(y_lo - pad, y_hi + pad), nice = TRUE)

  tgt_dom <- intersect(c("H\u2081", "H\u2080"), unique(as.character(df$target)))
  if (length(tgt_dom) == 0L) tgt_dom <- unique(as.character(df$target))
  colors <- .pwr_resolve_palette(palette, length(tgt_dom))

  bnd_dom <- intersect(c("Upper", "Lower"), unique(as.character(df$boundary)))
  if (length(bnd_dom) == 0L) bnd_dom <- unique(as.character(df$boundary))
  dash_map <- list(Upper = c(1, 0), Lower = c(6, 4))
  dash_patterns <- lapply(bnd_dom, function(b) dash_map[[b]] %||% c(1, 0))

  col_enc <- jaspGraphsNg::vl_n(
    "target",
    title  = "Target",
    scale  = .pwr_vl_color_scale(tgt_dom, colors),
    legend = .pwr_vl_legend(legend_pos, title = "Target")
  )
  dash_enc <- jaspGraphsNg::vl_n(
    "boundary",
    title  = "Boundary",
    scale  = .pwr_vl_dash_scale(bnd_dom, dash_patterns),
    legend = .pwr_vl_legend(legend_pos, title = "Boundary")
  )

  zero_rule <- jaspGraphsNg::vl_chart(data.frame(y = 0.0)) |>
    jaspGraphsNg::vl_mark_rule(strokeDash = c(3, 3), strokeWidth = 1.0, opacity = 0.6, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      y = jaspGraphsNg::vl_q("y", title = y_label, scale = y_scale)
    )

  lines <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_line(strokeWidth = 2.2, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x          = jaspGraphsNg::vl_q("n", title = x_label, scale = x_scale),
      y          = jaspGraphsNg::vl_q("criticalValue", title = y_label, scale = y_scale),
      color      = col_enc,
      strokeDash = dash_enc
    )

  pts <- jaspGraphsNg::vl_chart(df) |>
    jaspGraphsNg::vl_mark_point(filled = TRUE, size = 60, clip = TRUE) |>
    jaspGraphsNg::vl_encode(
      x     = jaspGraphsNg::vl_q("n", title = x_label, scale = x_scale),
      y     = jaspGraphsNg::vl_q("criticalValue", title = y_label, scale = y_scale),
      color = col_enc,
      tooltip = list(
        jaspGraphsNg::vl_tooltip("target:N", title = "Target"),
        jaspGraphsNg::vl_tooltip("boundary:N", title = "Boundary"),
        jaspGraphsNg::vl_tooltip("n:Q", title = x_label, format = ".0f"),
        jaspGraphsNg::vl_tooltip("criticalValue:Q", title = y_label, format = ".3f")
      )
    )

  jaspGraphsNg::vl_layer(zero_rule, lines, pts) |>
    jaspGraphsNg::vl_resolve_scale(color = "shared", strokeDash = "shared") |>
    jaspGraphsNg::vl_resolve_legend(color = "shared", strokeDash = "shared") |>
    jaspGraphsNg::vl_properties(width = as.integer(width), height = as.integer(height))
}
