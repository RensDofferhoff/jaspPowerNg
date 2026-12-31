# Shared helpers for `jaspPowerNg` (NEO R NG SDK).
# Zero legacy JASP dependencies (no jaspBase/jaspGraphs/ggplot2/viridis/svglite).

`%||%` <- function(a, b) if (is.null(a)) b else a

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
  msg <- gsub("\n", " ", paste(msg, collapse = " "), fixed = TRUE)
  trimws(sub("^Error[^:]*:\\s*", "", msg))
}

.pwr_clamp_prob <- function(x) {
  x <- as.numeric(x)
  ifelse(is.finite(x), pmin(pmax(x, 0.0), 1.0), NA_real_)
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
  .pwr_format_r_call_values(fn_name, vapply(args, .pwr_format_r_value, character(1L)))
}

.pwr_parse_num_list <- function(text, label, integer = FALSE) {
  vals <- unlist(strsplit(as.character(text), "[,;[:space:]]+"))
  vals <- vals[nzchar(vals)]
  if (length(vals) == 0L) {
    stop(sprintf("The %s must contain only finite numeric values.", label))
  }
  coerced <- jaspNg::jasp_coerce_numeric(
    vals, label = label, allow_na = FALSE, allow_inf = FALSE, error_mode = "list"
  )
  if (!isTRUE(coerced$ok) || length(coerced$value) == 0L) {
    stop(sprintf("The %s must contain only finite numeric values.", label))
  }
  if (isTRUE(integer)) as.integer(ceiling(coerced$value)) else coerced$value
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
    domain = as.character(domain),
    range  = lapply(patterns, function(p) I(as.numeric(p)))
  )
}

.pwr_plot_dims <- function(width, height, default_w = 480L, default_h = 350L) {
  w <- jaspNg::jasp_cell_int(width) %||% as.integer(default_w)
  h <- jaspNg::jasp_cell_int(height) %||% as.integer(default_h)
  list(
    width  = if (w < 200L) as.integer(default_w) else w,
    height = if (h < 180L) as.integer(default_h) else h
  )
}
