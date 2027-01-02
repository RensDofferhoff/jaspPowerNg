# Native theme-free Vega-Lite v6 plot builders for `jaspPowerNg` using `jaspGraphsNg`.
# Uses shared `jaspGraphsNg` builders (`jg_curve_with_bands`, `jg_distribution_plot`,
# `jg_discrete_color_scale`) with thin local wrappers where power/BF plots need
# log-axis contours, dual color+strokeDash legends, or point-mass-only prior spikes.

# ── Shared VL6 & Label Helpers ────────────────────────────────────────────────

.pwr_es_symbol <- function(test) {
  if (test %in% c("independentSamplesTTest", "pairedSamplesTTest", "oneSampleTTest", "oneSampleZTest")) return("|\u03B4|")
  if (test %in% c("oneSampleProportion", "twoSamplesProportion")) return("|h|")
  if (test %in% c("oneSampleVarianceRatio", "twoSamplesVarianceRatio")) return("\u03C1")
  "\u03BB"
}

.pwr_is_two_sample_test <- function(test) {
  test %in% c("independentSamplesTTest", "twoSamplesProportion", "twoSamplesVarianceRatio", "twoSamplesPoisson")
}

.pwr_is_var_test <- function(test) {
  test %in% c("oneSampleVarianceRatio", "twoSamplesVarianceRatio")
}

.pwr_vl_q <- function(field, title, scale, axis = NULL) {
  if (is.null(axis)) {
    jaspGraphsNg::vl_q(field, title = title, scale = scale)
  } else {
    jaspGraphsNg::vl_q(field, title = title, scale = scale, axis = axis)
  }
}

.pwr_add_vl_layers <- function(spec, extra_layers) {
  s <- unclass(spec)
  existing <- if (!is.null(s$layer)) {
    unclass(s$layer)
  } else {
    base <- s
    base[["$schema"]] <- NULL; base$width <- NULL; base$height <- NULL; base$resolve <- NULL
    list(base)
  }
  added <- lapply(extra_layers, function(el) {
    e <- unclass(el); e[["$schema"]] <- NULL; e
  })
  out <- list(
    `$schema` = s[["$schema"]] %||% "https://vega.github.io/schema/vega-lite/v6.json",
    layer     = I(unname(c(existing, added)))
  )
  if (!is.null(s$resolve)) out$resolve <- s$resolve
  if (!is.null(s$width))   out$width   <- s$width
  if (!is.null(s$height))  out$height  <- s$height
  structure(out, class = "jasp_vl_spec")
}

# Thin wrapper patching custom QML palette & legendPosition onto `jg_curve_with_bands()`.
.pwr_patch_color_legend <- function(spec, domain, palette, legend_pos, title) {
  s <- unclass(spec)
  sc <- jaspGraphsNg::jg_discrete_color_scale(domain, palette_name = palette)
  leg <- .pwr_vl_legend(legend_pos, title = title)
  patch_layer <- function(lyr) {
    if (is.list(lyr$encoding) && is.list(lyr$encoding$color)) {
      lyr$encoding$color$scale <- sc
      lyr$encoding$color["legend"] <- list(leg)
    }
    lyr
  }
  if (!is.null(s$layer)) {
    s$layer <- I(lapply(unclass(s$layer), patch_layer))
  } else {
    s <- patch_layer(s)
  }
  structure(s, class = "jasp_vl_spec")
}

# Unified multi-series line+point+hlines chart with optional dual color + strokeDash legends.
.pwr_plot_multi_series <- function(df, x_field, y_field, x_label, y_label,
                                   x_scale, y_scale,
                                   color_field, color_title, color_dom,
                                   dash_field = NULL, dash_title = NULL,
                                   dash_dom = NULL, dash_patterns = NULL,
                                   x_axis = NULL, y_axis = NULL,
                                   x_fmt = ".3f", y_fmt = ".3f",
                                   hlines = numeric(0),
                                   vlines = numeric(0),
                                   show_points = TRUE, pt_size = 60,
                                   legend_pos = "right", palette = "colorblind",
                                   width = 520L, height = 350L) {
  x_enc <- .pwr_vl_q(x_field, x_label, x_scale, axis = x_axis)
  y_enc <- .pwr_vl_q(y_field, y_label, y_scale, axis = y_axis)
  col_enc <- jaspGraphsNg::vl_n(
    color_field,
    title  = color_title,
    scale  = jaspGraphsNg::jg_discrete_color_scale(color_dom, palette_name = palette),
    legend = .pwr_vl_legend(legend_pos, title = color_title)
  )
  has_dash <- !is.null(dash_field)
  dash_enc <- if (has_dash) {
    jaspGraphsNg::vl_n(
      dash_field,
      title  = dash_title,
      scale  = .pwr_vl_dash_scale(dash_dom, dash_patterns),
      legend = .pwr_vl_legend(legend_pos, title = dash_title)
    )
  } else {
    NULL
  }

  tt <- list(
    jaspGraphsNg::vl_tooltip(paste0(color_field, ":N"), title = color_title),
    jaspGraphsNg::vl_tooltip(paste0(x_field, ":Q"), title = x_label, format = x_fmt),
    jaspGraphsNg::vl_tooltip(paste0(y_field, ":Q"), title = y_label, format = y_fmt)
  )
  if (has_dash) {
    tt <- c(list(jaspGraphsNg::vl_tooltip(paste0(dash_field, ":N"), title = dash_title)), tt)
  }

  layers <- list()
  hlines <- unique(as.numeric(hlines[is.finite(hlines)]))
  if (length(hlines) > 0L) {
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(data.frame(y = hlines)) |>
      jaspGraphsNg::vl_mark_rule(strokeDash = c(3, 3), strokeWidth = 1.1, opacity = 0.65, clip = TRUE) |>
      jaspGraphsNg::vl_encode(y = .pwr_vl_q("y", y_label, y_scale, axis = y_axis))
  }

  vlines <- unique(as.numeric(vlines[is.finite(vlines)]))
  if (length(vlines) > 0L) {
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(data.frame(x = vlines)) |>
      jaspGraphsNg::vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.3, opacity = 0.7, clip = TRUE) |>
      jaspGraphsNg::vl_encode(x = .pwr_vl_q("x", x_label, x_scale, axis = x_axis))
  }

  line_args <- list(x = x_enc, y = y_enc, color = col_enc, tooltip = tt)
  if (has_dash) line_args$strokeDash <- dash_enc
  layers[[length(layers) + 1L]] <- do.call(
    jaspGraphsNg::vl_encode,
    c(list(jaspGraphsNg::vl_chart(df) |> jaspGraphsNg::vl_mark_line(strokeWidth = 2.2, clip = TRUE)), line_args)
  )

  if (isTRUE(show_points)) {
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(df) |>
      jaspGraphsNg::vl_mark_point(filled = TRUE, size = pt_size, clip = TRUE) |>
      jaspGraphsNg::vl_encode(x = x_enc, y = y_enc, color = col_enc, tooltip = tt)
  }

  spec <- jaspGraphsNg::vl_layer(layers)
  if (has_dash) {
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

# ── Classical Power Plots ─────────────────────────────────────────────────────

# Thin local wrapper: `jg_contour_plot()` lacks log `x_scale`, fixed `z_domain`, and design crosshairs.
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
    x1 = as.numeric(grid$x1), x2 = as.numeric(grid$x2),
    y1 = as.numeric(grid$y1), y2 = as.numeric(grid$y2),
    power = as.numeric(grid$power), stringsAsFactors = FALSE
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

.pwr_plot_curve <- function(curve, x_title, x_min, x_max, design_x,
                            log_x = FALSE, width = 480L, height = 350L) {
  x_scale <- jaspGraphsNg::vl_scale(
    type   = if (isTRUE(log_x)) "log" else "linear",
    domain = c(x_min, x_max),
    nice   = FALSE
  )
  y_scale <- jaspGraphsNg::vl_scale(domain = c(0.0, 1.0), nice = FALSE)
  jaspGraphsNg::jg_curve_with_bands(
    df          = data.frame(x = as.numeric(curve$x), y = as.numeric(curve$y)),
    x           = "x",
    y           = "y",
    hlines      = as.numeric(curve$design_power),
    vlines      = as.numeric(design_x),
    points_df   = data.frame(x = as.numeric(design_x), y = as.numeric(curve$design_power)),
    x_label     = x_title,
    y_label     = "Power",
    x_scale     = x_scale,
    y_scale     = y_scale,
    width       = as.integer(width),
    height      = as.integer(height),
    show_legend = FALSE
  )
}

.pwr_plot_demonstration <- function(demo, test, width = 480L, height = 320L) {
  es_sym <- demo$es_symbol %||% .pwr_es_symbol(test)
  x_title <- if (.pwr_is_var_test(test)) {
    sprintf("Observed variance ratio (%s)", es_sym)
  } else {
    sprintf("Observed effect size (%s)", es_sym)
  }
  x_dom <- c(demo$x_min, demo$x_max)
  y_dom <- c(0.0, demo$y_max)

  hl_parts <- list()
  if (is.finite(demo$rect_lo) && demo$rect_lo > demo$x_min) {
    m <- demo$x1 <= demo$rect_lo
    if (sum(m) >= 2L) hl_parts[[length(hl_parts) + 1L]] <- data.frame(x = demo$x1[m], y = demo$y1[m], region = "Power (lower)", stringsAsFactors = FALSE)
  }
  if (is.finite(demo$rect_hi) && demo$rect_hi < demo$x_max) {
    m <- demo$x1 >= demo$rect_hi
    if (sum(m) >= 2L) hl_parts[[length(hl_parts) + 1L]] <- data.frame(x = demo$x1[m], y = demo$y1[m], region = "Power (upper)", stringsAsFactors = FALSE)
  }
  hl_df <- if (length(hl_parts) > 0L) do.call(rbind, hl_parts) else NULL

  spec <- jaspGraphsNg::jg_distribution_plot(
    x            = demo$x0,
    y            = demo$y0,
    type         = "continuous",
    curve_label  = "Null (H\u2080)",
    x_label      = x_title,
    y_label      = "Probability Density",
    highlight_df = hl_df,
    overlay_df   = data.frame(x = demo$x1, y = demo$y1, series = "Alternative (H\u2081)", stringsAsFactors = FALSE),
    x_domain     = x_dom,
    y_domain     = y_dom,
    width        = as.integer(width),
    height       = as.integer(height)
  )

  if (length(demo$crit_lines) > 0L) {
    x_scale <- jaspGraphsNg::vl_scale(domain = x_dom, zero = FALSE)
    crit_layer <- jaspGraphsNg::vl_chart(data.frame(x = as.numeric(demo$crit_lines))) |>
      jaspGraphsNg::vl_mark_rule(strokeDash = c(5, 4), strokeWidth = 1.5, clip = TRUE) |>
      jaspGraphsNg::vl_encode(x = jaspGraphsNg::vl_q("x", title = x_title, scale = x_scale))
    spec <- .pwr_add_vl_layers(spec, list(crit_layer))
  }
  spec
}

# ── Group Sequential Design Plots ─────────────────────────────────────────────

.gsd_plot_boundaries <- function(df, legend_pos = "right", palette = "colorblind",
                                 width = 520L, height = 350L) {
  dom <- unique(as.character(df$boundary))
  ordered_dom <- intersect(c("Lower", "Upper"), dom)
  if (length(ordered_dom) == 0L) ordered_dom <- dom

  z_vals <- c(as.numeric(df$z), 0.0)
  z_rng <- range(z_vals, na.rm = TRUE)
  pad <- max(diff(z_rng) * 0.08, 0.25)

  spec <- jaspGraphsNg::jg_curve_with_bands(
    df          = df,
    x           = "timing",
    y           = "z",
    group       = "boundary",
    hlines      = 0.0,
    points_df   = df,
    x_label     = "Information fraction",
    y_label     = "Z",
    group_label = "Boundary",
    group_order = ordered_dom,
    x_scale     = jaspGraphsNg::vl_scale(domain = c(0.0, 1.02), nice = FALSE),
    y_scale     = jaspGraphsNg::vl_scale(domain = c(z_rng[1L] - pad, z_rng[2L] + pad), nice = TRUE),
    width       = as.integer(width),
    height      = as.integer(height),
    show_legend = !identical(legend_pos, "none")
  )
  .pwr_patch_color_legend(spec, ordered_dom, palette, legend_pos, title = "Boundary")
}

.gsd_plot_crossing <- function(df, looks, legend_pos = "right", palette = "colorblind",
                               width = 520L, height = 350L) {
  dom_b <- unique(as.character(df$boundary))
  ordered_b <- intersect(c("Lower", "Upper", "Upper (non-binding)"), dom_b)
  if (length(ordered_b) == 0L) ordered_b <- dom_b

  dom_u <- intersect(c("H\u2080", "H\u2081"), unique(as.character(df$under)))
  if (length(dom_u) == 0L) dom_u <- unique(as.character(df$under))
  dash_map <- list("H\u2080" = c(6, 4), "H\u2081" = c(1, 0))

  .pwr_plot_multi_series(
    df            = df,
    x_field       = "look",
    y_field       = "probability",
    x_label       = "Look",
    y_label       = "Cumulative probability",
    x_scale       = jaspGraphsNg::vl_scale(domain = c(1L, max(max(looks), 2L)), nice = FALSE),
    y_scale       = jaspGraphsNg::vl_scale(domain = c(0.0, 1.0), nice = FALSE),
    x_axis        = jaspGraphsNg::vl_axis(values = as.integer(looks), format = "d"),
    y_axis        = jaspGraphsNg::vl_axis(format = "%"),
    x_fmt         = "d",
    y_fmt         = ".3f",
    color_field   = "boundary",
    color_title   = "Boundary",
    color_dom     = ordered_b,
    dash_field    = "under",
    dash_title    = "Under",
    dash_dom      = dom_u,
    dash_patterns = lapply(dom_u, function(u) dash_map[[u]] %||% c(1, 0)),
    show_points   = TRUE,
    pt_size       = 60,
    legend_pos    = legend_pos,
    palette       = palette,
    width         = width,
    height        = height
  )
}

# ── Bayes Factor Prior & Evidence Plots ───────────────────────────────────────

# Thin local wrapper: supports point-mass-only priors and dual H1/H0 x Analysis/Design legends.
.bfd_plot_prior <- function(density_df, spike_df, x_label, x_range, y_range,
                            merged = FALSE, legend_title = "Prior",
                            legend_pos = "right", palette = "colorblind",
                            width = 520L, height = 350L) {
  x_scale <- jaspGraphsNg::vl_scale(domain = as.numeric(x_range), nice = FALSE)
  y_scale <- jaspGraphsNg::vl_scale(domain = as.numeric(y_range), nice = FALSE)
  x_enc <- jaspGraphsNg::vl_q("x", title = x_label, scale = x_scale)

  if (isTRUE(merged)) {
    col_field <- "hypothesis"
    col_title <- "Hypothesis"
    all_c <- unique(c(as.character(density_df$hypothesis), as.character(spike_df$hypothesis)))
    col_dom <- intersect(c("H\u2081", "H\u2080"), all_c)
    if (length(col_dom) == 0L) col_dom <- all_c

    all_t <- unique(c(as.character(density_df$priorType), as.character(spike_df$priorType)))
    type_dom <- intersect(c("Analysis Prior", "Design Prior"), all_t)
    if (length(type_dom) == 0L) type_dom <- all_t
    dash_map <- list("Analysis Prior" = c(1, 0), "Design Prior" = c(6, 4))
    dash_enc <- jaspGraphsNg::vl_n(
      "priorType",
      title  = "Prior",
      scale  = .pwr_vl_dash_scale(type_dom, lapply(type_dom, function(tp) dash_map[[tp]] %||% c(1, 0))),
      legend = .pwr_vl_legend(legend_pos, title = "Prior")
    )
    tt_prefix <- list(
      jaspGraphsNg::vl_tooltip("priorType:N", title = "Prior"),
      jaspGraphsNg::vl_tooltip("hypothesis:N", title = "Hypothesis")
    )
  } else {
    col_field <- "prior"
    col_title <- legend_title
    all_c <- unique(c(as.character(density_df$prior), as.character(spike_df$prior)))
    col_dom <- c(intersect(c("Under H\u2081", "Under H\u2080"), all_c), setdiff(all_c, c("Under H\u2081", "Under H\u2080")))
    dash_enc <- NULL
    tt_prefix <- list(jaspGraphsNg::vl_tooltip("prior:N", title = legend_title))
  }

  col_enc <- jaspGraphsNg::vl_n(
    col_field,
    title  = col_title,
    scale  = jaspGraphsNg::jg_discrete_color_scale(col_dom, palette_name = palette),
    legend = .pwr_vl_legend(legend_pos, title = col_title)
  )

  layers <- list()
  if (nrow(density_df) > 0L) {
    enc <- list(
      x       = x_enc,
      y       = jaspGraphsNg::vl_q("density", title = "Density", scale = y_scale),
      color   = col_enc,
      tooltip = c(tt_prefix, list(
        jaspGraphsNg::vl_tooltip("x:Q", title = x_label, format = ".3f"),
        jaspGraphsNg::vl_tooltip("density:Q", title = "Density", format = ".4f")
      ))
    )
    if (!is.null(dash_enc)) enc$strokeDash <- dash_enc
    layers[[length(layers) + 1L]] <- do.call(
      jaspGraphsNg::vl_encode,
      c(list(jaspGraphsNg::vl_chart(density_df) |> jaspGraphsNg::vl_mark_line(strokeWidth = 2.2, clip = TRUE)), enc)
    )
  }

  if (nrow(spike_df) > 0L) {
    spike_df$y0 <- 0.0
    r_enc <- list(
      x     = x_enc,
      y     = jaspGraphsNg::vl_q("y0", title = "Density", scale = y_scale),
      y2    = jaspGraphsNg::vl_field("height"),
      color = col_enc
    )
    if (!is.null(dash_enc)) r_enc$strokeDash <- dash_enc
    layers[[length(layers) + 1L]] <- do.call(
      jaspGraphsNg::vl_encode,
      c(list(jaspGraphsNg::vl_chart(spike_df) |> jaspGraphsNg::vl_mark_rule(strokeWidth = 2.2, clip = TRUE)), r_enc)
    )
    layers[[length(layers) + 1L]] <- jaspGraphsNg::vl_chart(spike_df) |>
      jaspGraphsNg::vl_mark_point(shape = "triangle-up", filled = TRUE, size = 80, clip = TRUE) |>
      jaspGraphsNg::vl_encode(
        x       = x_enc,
        y       = jaspGraphsNg::vl_q("height", title = "Density", scale = y_scale),
        color   = col_enc,
        tooltip = c(tt_prefix, list(jaspGraphsNg::vl_tooltip("x:Q", title = "Point mass", format = ".3f")))
      )
  }

  spec <- jaspGraphsNg::vl_layer(layers)
  if (!is.null(dash_enc)) {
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

.bfd_plot_evidence_curve <- function(df, x_field, x_label, y_label = "Probability",
                                     log_x = FALSE, target_lines = numeric(0),
                                     vlines = numeric(0), color_title = NULL,
                                     show_points = FALSE, x_domain = NULL,
                                     legend_pos = "right", palette = "colorblind",
                                     width = 520L, height = 350L) {
  df <- df[is.finite(df[[x_field]]) & is.finite(df$probability), , drop = FALSE]
  if (nrow(df) == 0L) stop("No finite curve data available.")

  if (is.null(x_domain)) {
    xv <- as.numeric(df[[x_field]])
    x_min <- min(xv)
    x_max <- max(xv)
    if (isTRUE(show_points) && !isTRUE(log_x)) {
      span <- x_max - x_min
      if (span <= 0) {
        x_domain <- c(x_min - 1.0, x_max + 1.0)
      } else {
        x_pad <- max(span * 0.035, 0.5)
        x_domain <- c(x_min - x_pad, x_max + x_pad)
      }
    } else {
      x_domain <- c(x_min, max(x_max, x_min + 1))
    }
  }
  y_domain <- if (isTRUE(show_points)) c(-0.03, 1.03) else c(0.0, 1.0)
  all_out <- unique(as.character(df$outcome))
  three_way <- c("Evidence for H\u2081", "Inconclusive", "Evidence for H\u2080")
  if (all(all_out %in% three_way)) {
    out_dom <- three_way
    col_title <- color_title %||% "Outcome"
  } else {
    out_dom <- c(intersect(c("Conclusive", "Inconclusive", "Misleading"), all_out),
                 setdiff(all_out, c("Conclusive", "Inconclusive", "Misleading")))
    col_title <- color_title %||% "Evidence"
  }

  vlines <- as.numeric(vlines[is.finite(vlines)])
  if (length(vlines) > 0L) {
    vlines <- vlines[vlines >= x_domain[1L] & vlines <= x_domain[2L]]
  }

  show_under <- ("under" %in% names(df)) && length(unique(as.character(df$under))) > 1L
  dom_u <- NULL; dash_pats <- NULL
  if (show_under) {
    dom_u <- intersect(c("Under H\u2081", "Under H\u2080"), unique(as.character(df$under)))
    if (length(dom_u) == 0L) dom_u <- unique(as.character(df$under))
    dash_map <- list("Under H\u2081" = c(1, 0), "Under H\u2080" = c(6, 4))
    dash_pats <- lapply(dom_u, function(u) dash_map[[u]] %||% c(1, 0))
  }

  .pwr_plot_multi_series(
    df            = df,
    x_field       = x_field,
    y_field       = "probability",
    x_label       = x_label,
    y_label       = y_label,
    x_scale       = jaspGraphsNg::vl_scale(type = if (isTRUE(log_x)) "log" else "linear", domain = as.numeric(x_domain), nice = FALSE),
    y_scale       = jaspGraphsNg::vl_scale(domain = y_domain, nice = FALSE),
    y_axis        = jaspGraphsNg::vl_axis(format = "%"),
    x_fmt         = if (identical(x_field, "n")) ".0f" else ".3f",
    y_fmt         = ".3f",
    color_field   = "outcome",
    color_title   = col_title,
    color_dom     = out_dom,
    dash_field    = if (show_under) "under" else NULL,
    dash_title    = if (show_under) "Design Prior" else NULL,
    dash_dom      = dom_u,
    dash_patterns = dash_pats,
    hlines        = target_lines,
    vlines        = vlines,
    show_points   = show_points,
    pt_size       = if (show_under) 55 else 60,
    legend_pos    = legend_pos,
    palette       = palette,
    width         = width,
    height        = height
  )
}

.bfsd_plot_stopping_boundaries <- function(df, x_label, y_label,
                                           legend_pos = "right", palette = "colorblind",
                                           width = 520L, height = 350L) {
  df <- df[is.finite(df$n) & is.finite(df$criticalValue), , drop = FALSE]
  if (nrow(df) == 0L) stop("No finite stopping boundaries are available for the current settings.")

  n_rng <- range(as.numeric(df$n))
  if (n_rng[1L] >= n_rng[2L]) n_rng[2L] <- n_rng[1L] + 1
  y_rng <- range(c(as.numeric(df$criticalValue), 0.0))
  pad <- max(diff(y_rng) * 0.08, 0.25)

  tgt_dom <- intersect(c("H\u2081", "H\u2080"), unique(as.character(df$target)))
  if (length(tgt_dom) == 0L) tgt_dom <- unique(as.character(df$target))
  bnd_dom <- intersect(c("Upper", "Lower"), unique(as.character(df$boundary)))
  if (length(bnd_dom) == 0L) bnd_dom <- unique(as.character(df$boundary))
  dash_map <- list(Upper = c(1, 0), Lower = c(6, 4))

  .pwr_plot_multi_series(
    df            = df,
    x_field       = "n",
    y_field       = "criticalValue",
    x_label       = x_label,
    y_label       = y_label,
    x_scale       = jaspGraphsNg::vl_scale(domain = n_rng, nice = FALSE),
    y_scale       = jaspGraphsNg::vl_scale(domain = c(y_rng[1L] - pad, y_rng[2L] + pad), nice = TRUE),
    x_fmt         = ".0f",
    y_fmt         = ".3f",
    color_field   = "target",
    color_title   = "Target",
    color_dom     = tgt_dom,
    dash_field    = "boundary",
    dash_title    = "Boundary",
    dash_dom      = bnd_dom,
    dash_patterns = lapply(bnd_dom, function(b) dash_map[[b]] %||% c(1, 0)),
    hlines        = 0.0,
    show_points   = TRUE,
    pt_size       = 60,
    legend_pos    = legend_pos,
    palette       = palette,
    width         = width,
    height        = height
  )
}
