resolve_table_spanners <- function(tab_spanner, panels) {
  groups <- lapply(panels, function(keys) list())
  if (is.null(tab_spanner)) return(groups)

  labels <- names(tab_spanner)
  if (!is.list(tab_spanner) || is.data.frame(tab_spanner) ||
      is.null(labels) || anyNA(labels) || any(!nzchar(trimws(labels)))) {
    abort_forest("`tab_spanner` must be a named list of column groups.",
                 class = "ggforestplotR_invalid_table")
  }
  used <- character()
  for (i in seq_along(tab_spanner)) {
    keys <- tab_spanner[[i]]
    if (!is.character(keys) || !is.null(dim(keys)) || !length(keys) || anyNA(keys)) {
      abort_forest("Each `tab_spanner` group must contain column names.",
                   class = "ggforestplotR_invalid_table")
    }
    panel <- which(vapply(panels, function(cols) all(keys %in% cols), logical(1)))
    if (length(panel) != 1L) {
      abort_forest("Each `tab_spanner` group must select displayed columns on one side.",
                   class = "ggforestplotR_invalid_table")
    }
    index <- sort(match(keys, panels[[panel]]))
    if (any(diff(index) != 1L) || any(keys %in% used)) {
      abort_forest("`tab_spanner` groups must cover consecutive columns without overlap.",
                   class = "ggforestplotR_invalid_table")
    }
    groups[[panel]] <- c(groups[[panel]], stats::setNames(list(index), labels[i]))
    used <- c(used, keys)
  }
  groups
}

# Reserve room for headings before computing column positions.
fit_spanner_widths <- function(widths, spanners, gap, size, face, family) {
  for (i in seq_along(spanners)) {
    index <- spanners[[i]]
    available <- sum(widths[index]) + gap * (length(index) - 1L)
    needed <- with_measurement_device(
      measure_max_grob_width(names(spanners)[i], size, face, family)
    )
    widths[index] <- widths[index] + max(0, needed + 0.1 - available) / length(index)
  }
  widths
}

# Draw the spanner row as a top axis title so patchwork reserves its height
# across panels and faceted tables draw it only once.
#' @importFrom ggplot2 element_grob
#' @export
element_grob.forest_spanner_title <- function(element, ...) {
  spans <- attr(element, "spans")
  title <- NextMethod(label = spans$label, x = grid::unit(spans$mid, "npc"),
                      hjust = 0.5)
  grid::addGrob(title, grid::segmentsGrob(
    x0 = spans$left, x1 = spans$right,
    y0 = grid::unit(2, "pt"), y1 = grid::unit(2, "pt"),
    gp = grid::gpar(col = element$colour, lwd = 0.7)
  ))
}
