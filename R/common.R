# Shared helpers for `jaspPowerNg` (NEO R NG SDK).
# Zero legacy JASP dependencies (no jaspBase/jaspGraphs/ggplot2/viridis/svglite).

`%||%` <- function(a, b) if (is.null(a)) b else a

# Guard against any graphics device opening so zero `Rplots.pdf` files leak.
.pwr_with_null_device <- function(expr) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  force(expr)
}

.pwr_null_or_empty <- function(x) {
  is.null(x) || length(x) == 0L || (is.character(x) && all(is.na(x) | !nzchar(trimws(x))))
}

# For hybrid `input_mode = "multi"` analyses: return first jasp_dataset or NULL when 0-input.
.pwr_first_dataset <- function(datasets) {
  if (inherits(datasets, "jasp_dataset")) return(datasets)
  if (is.list(datasets) && length(datasets) > 0L) {
    ds <- datasets[[1L]]
    if (inherits(ds, "jasp_dataset")) return(ds)
  }
  NULL
}

.pwr_clean_error <- function(err) {
  msg <- if (inherits(err, "condition")) conditionMessage(err) else as.character(err)
  msg <- paste(msg, collapse = " ")
  msg <- gsub("\n", " ", msg, fixed = TRUE)
  msg <- sub("^Error[^:]*:\\s*", "", msg)
  trimws(msg)
}

.pwr_clamp_prob <- function(x) {
  x <- as.numeric(x)
  out <- rep(NA_real_, length(x))
  ok <- is.finite(x)
  out[ok] <- pmax(0.0, pmin(1.0, x[ok]))
  out
}

.pwr_fmt_sig4 <- function(x) {
  if (length(x) == 0L || !isTRUE(is.finite(x[1L]))) return("NA")
  format(signif(as.numeric(x[1L]), 4L), trim = TRUE)
}

.pwr_fmt_num3 <- function(x) {
  if (length(x) == 0L || !isTRUE(is.finite(x[1L]))) return("NA")
  format(round(as.numeric(x[1L]), 3L), nsmall = 3L, trim = TRUE)
}

.pwr_r_number <- function(x) {
  if (length(x) == 0L || is.na(x[1L])) return("NA_real_")
  v <- as.numeric(x[1L])
  if (is.infinite(v)) return(if (v > 0) "Inf" else "-Inf")
  format(signif(v, 15L), scientific = FALSE, trim = TRUE)
}

.pwr_format_r_value <- function(x) {
  if (is.null(x)) return("NULL")
  if (length(x) != 1L) {
    vals <- vapply(as.list(x), .pwr_format_r_value, character(1L))
    return(paste0("c(", paste(vals, collapse = ", "), ")"))
  }
  if (is.character(x)) return(encodeString(x, quote = "\""))
  if (is.logical(x)) return(if (isTRUE(x)) "TRUE" else "FALSE")
  if (is.numeric(x)) {
    if (is.na(x)) return(if (is.integer(x)) "NA_integer_" else "NA_real_")
    return(format(x, digits = 15L, scientific = FALSE, trim = TRUE))
  }
  encodeString(as.character(x), quote = "\"")
}

.pwr_format_r_call_values <- function(fn_name, values) {
  arg_names <- names(values)
  width <- max(nchar(arg_names))
  lines <- paste0("  ", sprintf(paste0("%-", width, "s"), arg_names), " = ", values)
  paste0(fn_name, "(\n", paste(lines, collapse = ",\n"), "\n)")
}

.pwr_format_r_call <- function(fn_name, args) {
  vals <- vapply(args, .pwr_format_r_value, character(1L))
  .pwr_format_r_call_values(fn_name, vals)
}

.pwr_resolve_palette <- function(palette_name, n) {
  n_eff <- max(1L, as.integer(n))
  pal_key <- trimws(as.character(palette_name %||% "colorblind")[1L])
  if (!nzchar(pal_key)) pal_key <- "colorblind"
  jaspGraphsNg::jg_resolve_discrete_palette(pal_key, n_eff)
}

.pwr_vl_legend <- function(legend_position, title = NULL) {
  pos <- as.character(legend_position %||% "right")[1L]
  if (identical(pos, "none")) return(NULL)
  orient <- switch(
    pos,
    bottom      = "bottom",
    right       = "right",
    rightInside = "top-right",
    top         = "top",
    left        = "left",
    "right"
  )
  jaspGraphsNg::vl_legend(title = title, orient = orient)
}

.pwr_vl_dash_scale <- function(domain, patterns) {
  jaspGraphsNg::vl_scale(
    domain = as.list(as.character(domain)),
    range  = I(lapply(patterns, function(p) I(as.numeric(p))))
  )
}

.pwr_vl_color_scale <- function(domain, colors) {
  jaspGraphsNg::vl_scale(
    domain = as.list(as.character(domain)),
    range  = as.list(as.character(colors))
  )
}

.pwr_df_to_row_list <- function(df) {
  if (is.null(df) || nrow(df) == 0L) return(list())
  cols <- names(df)
  n <- nrow(df)
  out <- vector("list", n)
  for (i in seq_len(n)) {
    rec <- vector("list", length(cols))
    names(rec) <- cols
    for (cn in cols) {
      val <- df[[cn]][i]
      if (is.factor(val)) val <- as.character(val)
      rec[[cn]] <- val
    }
    out[[i]] <- rec
  }
  out
}

.pwr_plot_dims <- function(width, height, default_w = 480L, default_h = 350L) {
  w <- suppressWarnings(as.integer(width %||% default_w))
  h <- suppressWarnings(as.integer(height %||% default_h))
  if (is.na(w) || w < 200L) w <- as.integer(default_w)
  if (is.na(h) || h < 180L) h <- as.integer(default_h)
  list(width = w, height = h)
}
