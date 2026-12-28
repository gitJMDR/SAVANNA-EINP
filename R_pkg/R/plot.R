# =============================================================================
# plot.R  --  L3 exploratory plotting over the tidy outputs from sv_load().
#
#   sv_plot()            quick time-series of chosen variables (the workhorse)
#   sv_plot_scenarios()  one variable compared across scenarios
#   sv_plot_xy()         one variable against another (scatter)
#
# These are the "quick look before rigorous analysis" tools: they return ggplot
# objects (so they compose, export, and bind into a future GUI). Analysis-facing
# => full tidyverse / ggplot2.
# =============================================================================

# Discrete identifier columns (coloured/grouped as factors, not continuous).
.SV_DISCRETE <- c("scenario", "seed", "block", "variable", "file", "run_id")

# Add a fractional-year `time` axis from month/week/year (4 weeks/month).
.sv_add_time <- function(d) {
  if (!"year" %in% names(d)) return(d)
  mo <- if ("month" %in% names(d)) d$month else 1L
  wk <- if ("week"  %in% names(d)) d$week  else NA_integer_
  d$time <- d$year + (mo - 1) / 12 + ifelse(is.na(wk), 0, (wk - 1) / 48)
  d
}

#' Plot tidy SAVANNA time series
#'
#' The quick-look time-series viewer for a tidy frame from [sv_load()]: filter to
#' the `variables` of interest and plot `value` over time, optionally coloured and
#' facetted by any identifier column (`scenario`, `seed`, `block`, `variable`).
#' Lines are grouped by run so replicates and scenarios never connect across each
#' other. Returns a `ggplot` you can theme, export, or extend. Its foot says which
#' herds were free or held in the runs drawn and which known flaws limit them, from
#' the `run_is` column of [sv_load()]; a table without that column is said to lack it.
#'
#' @param data Tidy frame from [sv_load()].
#' @param variables Character vector of `variable` labels to plot (default: all
#'   present -- supply a subset for a readable plot).
#' @param color Identifier column to colour by (e.g. `"scenario"`, `"seed"`,
#'   `"block"`), or `NULL`.
#' @param facet Column to facet by (default `"variable"`), or `NULL`.
#' @param geom `"line"` (default) or `"point"`.
#' @param free_y Free the y scale across facets (default `TRUE`).
#' @return A `ggplot` object.
#' @seealso [sv_plot_scenarios()], [sv_plot_xy()], [sv_load()]
#' @importFrom rlang .data
#' @export
sv_plot <- function(data, variables = NULL, color = NULL, facet = "variable",
                    geom = c("line", "point"), free_y = TRUE) {
  geom <- match.arg(geom)
  stopifnot("value" %in% names(data))
  d <- if (is.null(variables)) data else data[data$variable %in% variables, , drop = FALSE]
  if (!nrow(d)) stop("no rows after filtering `variables`", call. = FALSE)
  d <- .sv_add_time(d)
  if (!"time" %in% names(d))
    stop("data has no month/week/year columns to build a time axis", call. = FALSE)
  for (col in c(color, facet))
    if (!is.null(col) && col %in% .SV_DISCRETE) d[[col]] <- factor(d[[col]])

  grp <- intersect(c("scenario", "seed", "block", "variable"), names(d))
  d$.grp <- interaction(d[grp], drop = TRUE)

  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$time, y = .data$value,
                                       group = .data$.grp))
  if (!is.null(color)) p <- p + ggplot2::aes(colour = .data[[color]])
  p <- p + switch(geom,
                  line  = ggplot2::geom_line(),
                  point = ggplot2::geom_point(alpha = 0.6))
  if (!is.null(facet))
    p <- p + ggplot2::facet_wrap(ggplot2::vars(.data[[facet]]),
                                 scales = if (free_y) "free_y" else "fixed")
  p + ggplot2::labs(x = "Year", y = "Value", colour = color, caption = .sv_run_is_caption(d)) +
    ggplot2::theme_bw()
}

#' Compare one variable across scenarios
#'
#' Convenience wrapper on [sv_plot()] for the common "same variable, different
#' scenarios" view: colours by `scenario` and facets by `block` (the N/S
#' area-of-interest), with replicate runs overlaid.
#'
#' @param data Tidy frame from [sv_load()] holding more than one `scenario`.
#' @param variables One (or a few) `variable` labels to compare.
#' @param facet Column to facet by (default `"block"`).
#' @param ... Passed to [sv_plot()].
#' @return A `ggplot` object.
#' @seealso [sv_plot()]
#' @export
sv_plot_scenarios <- function(data, variables, facet = "block", ...) {
  sv_plot(data, variables = variables, color = "scenario", facet = facet, ...)
}

#' Scatter one tidy variable against another
#'
#' Pairs two `variable`s by their shared identifier/time keys and plots them
#' against each other -- e.g. condition vs. population, or biomass vs. offtake --
#' for a quick relationship check before formal analysis.
#'
#' @param data Tidy frame from [sv_load()].
#' @param x_var,y_var The `variable` labels for the x and y axes.
#' @param color Identifier column to colour by (default `"scenario"`), or `NULL`.
#' @param facet Column to facet by, or `NULL`.
#' @return A `ggplot` object.
#' @seealso [sv_plot()]
#' @importFrom rlang .data
#' @export
sv_plot_xy <- function(data, x_var, y_var, color = "scenario", facet = NULL) {
  stopifnot("variable" %in% names(data), "value" %in% names(data))
  keys <- intersect(c("scenario", "seed", "block", "month", "week", "year"),
                    names(data))
  dx <- data[data$variable == x_var, c(keys, "value")]
  dy <- data[data$variable == y_var, c(keys, "value")]
  names(dx)[names(dx) == "value"] <- "x"
  names(dy)[names(dy) == "value"] <- "y"
  d <- merge(dx, dy, by = keys)
  if (!nrow(d))
    stop("no rows pair '", x_var, "' with '", y_var, "' on ",
         paste(keys, collapse = "/"), call. = FALSE)
  if (!is.null(color) && color %in% .SV_DISCRETE) d[[color]] <- factor(d[[color]])

  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$x, y = .data$y))
  if (!is.null(color)) p <- p + ggplot2::aes(colour = .data[[color]])
  p <- p + ggplot2::geom_point(alpha = 0.6)
  if (!is.null(facet))
    p <- p + ggplot2::facet_wrap(ggplot2::vars(.data[[facet]]))
  p + ggplot2::labs(x = x_var, y = y_var, colour = color,
                    caption = .sv_run_is_caption(data[data$variable %in% c(x_var, y_var), , drop = FALSE])) +
    ggplot2::theme_bw()
}
