# --- Final assembly ----------------------------------------------------------

resolved_plot_legend_position <- function(plot) {
  position <- plot$theme$legend.position

  if (is.null(position)) {
    position <- ggplot2::theme_get()$legend.position
  }

  if (!is.character(position) || length(position) != 1L || is.na(position)) {
    return(NULL)
  }

  position
}

wrap_forest_composition <- function(panels, widths, plot) {
  legend_position <- resolved_plot_legend_position(plot)
  collect_outer_legend <- legend_position %in% c("top", "bottom")

  out <- patchwork::wrap_plots(
    panels,
    nrow = 1,
    widths = widths,
    guides = if (collect_outer_legend) "collect" else "keep"
  )

  if (collect_outer_legend) {
    out <- out & ggplot2::theme(legend.position = legend_position)
  }

  forest_index <- which(vapply(
    panels,
    function(panel) {
      inherits(panel, "ggplot") &&
        !is.null(panel$ggforestplotR_state)
    },
    logical(1)
  ))

  if (length(forest_index) != 1L) {
    abort_forest(
      "A forest composition must contain exactly one forest-plot panel.",
      class = "ggforestplotR_invalid_composition"
    )
  }

  attr(out, "ggforestplotR_composition") <- list(
    panels = panels,
    widths = widths,
    forest_index = forest_index,
    forest_plot = plot
  )

  out
}

forest_table_state <- function(plot, adder) {
  if (!inherits(plot, "ggplot")) {
    abort_forest(
      "`plot` must be a ggplot object created by `ggforestplot()`.",
      class = "ggforestplotR_invalid_table"
    )
  }
  state <- plot$ggforestplotR_state
  if (is.null(state)) {
    abort_forest(
      sprintf("`plot` must be created by `ggforestplot()` before calling `%s()`.", adder),
      class = "ggforestplotR_invalid_table"
    )
  }
  state
}

#' Convenience wrapper for single-table layouts (table on one side only).
#' @keywords internal
#' @noRd
combine_forest_plot_and_table <- function(plot, table_plot,
                                          table_position = c("left", "right"),
                                          table_width = 2.2,
                                          plot_width = 2.4) {
  table_position <- match.arg(table_position)
  widths <- c(table_width, plot_width)

  if (table_position == "left") {
    panels <- list(table_plot, plot)
  } else {
    panels <- list(plot, table_plot)
    widths <- rev(widths)
  }

  wrap_forest_composition(panels, widths = widths, plot = plot)
}
