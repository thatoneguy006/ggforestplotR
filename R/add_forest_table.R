.compose_forest_table <- function(plot,
                                  position = c("left", "right"),
                                  columns = NULL,
                                  term_header = "Term",
                                  n_header = "N",
                                  events_header = "Events",
                                  estimate_label = NULL,
                                  p_header = "P-value",
                                  column_labels = NULL,
                                  digits = NULL,
                                  estimate_digits = NULL,
                                  interval_digits = NULL,
                                  p_digits = NULL,
                                  estimate_fmt = NULL,
                                  ci_fmt = NULL,
                                  formatters = NULL,
                                  reference_text = "Reference",
                                  striped_rows = NULL,
                                  stripe_fill = NULL,
                                  stripe_colour = NULL,
                                  stripe_alpha = NULL,
                                  grid_lines = FALSE,
                                  grid_line_colour = "black",
                                  grid_line_size = 0.3,
                                  grid_line_linetype = 1,
                                  table_width = NULL,
                                  plot_width = NULL,
                                  text_style = NULL,
                                  sig_stars = FALSE,
                                  align = NULL,
                                  align_headers = TRUE,
                                  cell_formatters = NULL,
                                  tab_spanner = NULL) {
  position <- match.arg(position)

  if (!inherits(plot, "ggplot")) {
    abort_forest(
      "`plot` must be a ggplot object created by `ggforestplot()`.",
      class = "ggforestplotR_invalid_table"
    )
  }

  state <- plot$ggforestplotR_state

  if (is.null(state)) {
    abort_forest(
      "`plot` must be created by `ggforestplot()` before calling `add_forest_table()`.",
      class = "ggforestplotR_invalid_table"
    )
  }

  source_forest_data <- if (is.null(state$full_forest_data)) {
    state$forest_data
  } else {
    state$full_forest_data
  }
  state <- align_forest_state_to_plot_y_scale(state, plot)
  plot <- align_forest_row_layers_to_state(plot, state)
  display_data <- if (is.null(state$display_data)) {
    state$forest_data
  } else {
    state$display_data
  }

  if (is.null(digits)) {
    digits <- 2
  }

  digits <- resolve_table_digits(
    digits = digits,
    estimate_digits = estimate_digits,
    interval_digits = interval_digits,
    p_digits = p_digits
  )

  if (is.null(estimate_label)) {
    estimate_label <- state$defaults$estimate_label
  }

  if (is.null(estimate_label)) {
    estimate_label <- "Estimate"
  }

  text_style <- resolve_forest_text_style(
    inherited = state$table_text_style, overrides = text_style
  )
  text_size <- text_style$text_size
  header_text_size <- text_style$header_text_size
  header_fontface <- text_style$header_fontface
  header_family <- text_style$header_family

  if (is.null(striped_rows)) {
    striped_rows <- isTRUE(state$defaults$striped_rows)
  }

  if (is.null(stripe_fill)) {
    stripe_fill <- state$defaults$stripe_fill
  }

  if (is.null(stripe_colour)) {
    stripe_colour <- state$defaults$stripe_colour
  }

  if (is.null(stripe_alpha)) {
    stripe_alpha <- state$defaults$stripe_alpha
  }

  table_columns <- if (is.null(columns)) {
    default_forest_table_columns(source_forest_data)
  } else {
    normalize_table_columns(columns, data = source_forest_data)
  }

  if ("n" %in% table_columns && all(is.na(source_forest_data$n) | !nzchar(source_forest_data$n))) {
    abort_forest(
      "`columns = \"n\"` requires an `n` column in the underlying forest data.",
      class = "ggforestplotR_invalid_table"
    )
  }

  if ("events" %in% table_columns && all(is.na(source_forest_data$events) | !nzchar(source_forest_data$events))) {
    abort_forest(
      "`columns = \"events\"` requires an `events` column in the underlying forest data.",
      class = "ggforestplotR_invalid_table"
    )
  }

  if ("p" %in% table_columns && all(is.na(source_forest_data$p.value))) {
    abort_forest(
      "`columns = \"p\"` requires a `p.value` column in the underlying forest data.",
      class = "ggforestplotR_invalid_table"
    )
  }

  plot_out <- plot
  row_label_columns <- unique(c(
    "term",
    unname(state$column_mapping[c("term", "label")])
  ))
  row_label_columns <- row_label_columns[!is.na(row_label_columns)]

  if (any(table_columns %in% row_label_columns)) {
    plot_out <- plot_out + ggplot2::theme(
      axis.text.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank()
    )
  }

  table_spec <- build_forest_table_data(
    source_forest_data,
    term_header = term_header,
    n_header = n_header,
    events_header = events_header,
    estimate_label = estimate_label,
    p_header = p_header,
    column_labels = column_labels,
    estimate_digits = digits$estimate_digits,
    interval_digits = digits$interval_digits,
    p_digits = digits$p_digits,
    estimate_fmt = estimate_fmt,
    ci_fmt = ci_fmt,
    sig_stars = sig_stars,
    formatters = formatters,
    cell_formatters = cell_formatters,
    reference_text = reference_text,
    columns = table_columns,
    display_data = display_data
  )
  table_spec$spanners <- resolve_table_spanners(tab_spanner, list(table_columns))[[1L]]
  table_spec$text_style <- text_style
  table_spec <- layout_center_table_spec(
    table_spec,
    text_size = text_size,
    header_text_size = header_text_size,
    header_fontface = header_fontface,
    header_family = if (is.null(header_family)) "" else header_family
  )
  has_subgroup_mapping <- is.character(state$column_mapping) &&
    "subgroup" %in% names(state$column_mapping)
  if (!is.null(align)) {
    hjust <- resolve_table_hjust(align, length(table_spec$column_keys))
    table_spec <- align_table_cells(table_spec, hjust, 0.5, align_headers)
  } else if (isTRUE(has_subgroup_mapping)) {
    table_spec <- left_align_center_table_columns(
      table_spec,
      columns = intersect(table_columns, row_label_columns)
    )
  }
  if (is.null(table_width)) {
    table_width <- max(2.4, table_spec$content_width + 0.15)
  }
  if (is.null(plot_width)) {
    plot_width <- 2.4
  }
  validate_composition_width(table_width, "table_width")
  validate_composition_width(plot_width, "plot_width")

  table_plot <- build_forest_table_plot(
    table_spec = table_spec,
    stripe_data = state$stripe_data,
    has_groupings = state$has_groupings,
    facet_strip_position = state$facet_strip_position,
    table_position = position,
    striped_rows = striped_rows,
    stripe_fill = stripe_fill,
    stripe_colour = stripe_colour,
    stripe_alpha = stripe_alpha,
    text_size = text_size,
    grid_lines = grid_lines,
    grid_line_colour = grid_line_colour,
    grid_line_size = grid_line_size,
    grid_line_linetype = grid_line_linetype,
    x_expand = ggplot2::expansion(mult = 0.08),
    text_hjust = 0.5,
    header_hjust = 0.5,
    header_text_size = header_text_size,
    header_fontface = header_fontface,
    header_family = header_family,
    dodge_width = if (is.null(state$defaults$dodge_width)) {
      0.6
    } else {
      state$defaults$dodge_width
    }
  )

  combine_forest_plot_and_table(
    plot = plot_out,
    table_plot = table_plot,
    table_position = position,
    table_width = table_width,
    plot_width = plot_width
  )
}

#' Add a summary table to a forest plot
#'
#' Compose a summary table onto a forest plot.
#'
#' @param plot A plot created by [ggforestplot()]. Leave as `NULL` to use
#'   `+ add_forest_table(...)` syntax.
#' @param position Whether to place the table on the left or right of the
#'   forest plot.
#' @param columns Optional explicit columns to display in the side table, in
#'   the order they should appear. Accepts built-in names such as `"term"`,
#'   `"group"`, `"n"`, `"events"`, `"estimate"`, `"ci"`, and `"p"`, arbitrary original
#'   dataframe columns, or numeric positions in the supplied data. `"conf.low"`
#'   and `"conf.high"` are accepted as aliases for `"ci"`. The default grouped
#'   table includes `"group"`; omit it from an explicit selection to hide it.
#'   Its header defaults to the source column supplied through `group =` for
#'   data frames and to `"Model"` for [bind_forest_models()] output.
#' @param tab_spanner Optional named list of grouped column headings, such as
#'   `list(Results = c("estimate", "ci"))`. Each name is printed above its
#'   columns. Use resolved column keys, including when headers are relabeled.
#'   Each group must cover consecutive columns on one side of the plot, and
#'   each column can belong to only one group.
#' @param align Horizontal alignment of body cells, including subgroup rows.
#'   Supply one of `"left"`, `"center"`, or `"right"` for all columns, or
#'   one value per displayed column in order.
#'   `NULL` uses the default layout.
#' @param align_headers If `TRUE` (default), column headers follow `align`.
#'   Set to `FALSE` to apply `align` only to the table body.
#' @param term_header Deprecated. Use the corresponding entry in
#'   `column_labels`, such as `column_labels = c(term = "Variable")`.
#' @param n_header Deprecated. Use
#'   `column_labels = c(n = "N")` instead.
#' @param events_header Deprecated. Use
#'   `column_labels = c(events = "Events")` instead.
#' @param estimate_label Header label for the estimate column. Defaults to the
#'   model-derived label when available.
#' @param p_header Deprecated. Use
#'   `column_labels = c(p = "P-value")` instead.
#' @param column_labels Optional named vector used to relabel table column
#'   headers. Names should match values supplied to `columns` after column
#'   resolution, such as `"term"`, `"group"`, `"estimate"`, `"ci"`, `"p"`, or an arbitrary
#'   original dataframe column. For grouped data frames, either `"group"` or
#'   the source column supplied through `group =` can relabel the group column.
#'   Use this argument instead of the deprecated dedicated header arguments.
#'   In a named `c()` call, a header expression can refer to its own default
#'   text, e.g. `column_labels = c(estimate = stringr::str_wrap(estimate, 12))`.
#'   The function must return one label. Newlines start a new line in the header.
#' @param digits Deprecated. Number of digits used when formatting estimates
#'   and p-values. Defaults to `2`. Use `estimate_digits`, `interval_digits`,
#'   and `p_digits` for separate control.
#' @param estimate_digits Number of digits used for point estimates.
#' @param interval_digits Number of digits used for confidence interval bounds.
#' @param sig_stars Logical. If TRUE, append significance stars to the formatted
#'   estimate wherever `{estimate}` appears. Uses the same unrounded p-value
#'   thresholds as [ggforestplot()] independently of the plot setting.
#' @param p_digits Number of digits used for p-values.
#' @param estimate_fmt Format string for the estimate column. Use
#'   `{estimate}`, `{conf.low}`, and `{conf.high}` as placeholders. The
#'   shorthand `{conf.low, conf.high}` is also supported. Defaults to
#'   `"{estimate} ({conf.low}, {conf.high})"`, or `"{estimate}"` when
#'   `columns` includes `"ci"`.
#' @param ci_fmt Format string for the confidence interval column when
#'   `columns` includes `"ci"`. Use `{conf.low}` and `{conf.high}` as
#'   placeholders. The shorthand `{conf.low, conf.high}` is also supported.
#'   Defaults to `"({conf.low}, {conf.high})"`.
#' @param formatters Named list of vectorized functions for scalar table
#'   values. Keys include `estimate`, `ci`, `conf.low`, `conf.high`, `p`
#'   (or `p.value`), `n`, `events`, `group`, and preserved source columns.
#'   Each function receives a vector and returns one value per input.
#'   Functions take precedence over digit settings; `estimate_fmt` and
#'   `ci_fmt` compose the resulting strings.
#'   Numeric source columns without a formatter are rounded to `estimate_digits`;
#'   whole numbers are shown without decimals.
#' @param cell_formatters Optional named list of functions applied to displayed
#'   cell text after numeric formatting. Use table column names, e.g.
#'   `list(term = function(x) stringr::str_wrap(x, 20))` for row labels.
#'   Each function receives nonempty character labels for its column and must
#'   return one value per label. Grouped estimates are formatted individually.
#' @param reference_text Text shown in estimate cells for reference rows.
#' @param text_size Text size for table contents. Defaults to `3.2`.
#' @param header_text_size Header text size for table column labels. Defaults
#'   to `11`.
#' @param header_fontface Font face used for table column labels. Defaults to
#'   `"bold"`.
#' @param header_family Optional font family used for table column labels.
#' @param striped_rows Whether to draw alternating row stripes behind the
#'   table. Defaults to the stripe setting used in [ggforestplot()].
#' @param stripe_fill Fill colour used for striped rows. Defaults to the
#'   stripe fill used in [ggforestplot()].
#' @param stripe_colour Outline colour for striped rows. Defaults to the
#'   stripe outline used in [ggforestplot()].
#' @param stripe_alpha Transparency for striped rows. Defaults to the stripe
#'   alpha used in [ggforestplot()].
#' @param grid_lines Whether to draw black horizontal grid lines in the table.
#' @param grid_line_colour Colour used for the table grid lines.
#' @param grid_linewidth Line width used for the table grid lines.
#' @param grid_line_size Deprecated. Use `grid_linewidth` instead.
#' @param grid_line_linetype Line type used for the table grid lines.
#' @param table_width Optional relative width allocated to the table panel.
#'   By default this is calculated from the displayed table content.
#' @param plot_width Optional relative width allocated to the forest-plot
#'   panel. Defaults to `2.4`.
#'
#' @param text_fontface,text_family,text_colour Body font face, family, and colour.
#'   Font faces accept "plain", "bold", "italic", "bold.italic", or codes 1:4.
#' @param header_colour Column-header text colour.
#' @param reference_text_size,reference_fontface,reference_family,reference_colour
#'   Text styling for all cells of reference rows, including their labels.
#'   Size is in millimeters. NULL inherits the corresponding body setting.
#' @param row_header_text_size,row_header_fontface,row_header_family,row_header_colour
#'   Text styling for section and generated subgroup header rows, distinct from
#'   column headers. Size is in millimeters. NULL inherits body styling.
#' @details Text settings inherit from [forest_theme()] when applied before the
#'   table. Explicit non-NULL table arguments take precedence. Without a forest
#'   theme, body text defaults to 3.2 mm, plain, default device font, and black;
#'   column headers default to 11 points and bold. Body and column-header size
#'   units differ for compatibility with earlier versions.
#' @return A patchwork-composed plot containing the forest plot and side
#'   table, or a ggplot add-on object when `plot = NULL`.
#' @export
#'
#' @examples
#' coefs <- data.frame(
#'   term = c("Age", "BMI", "Treatment"),
#'   estimate = c(0.3, -0.2, 0.4),
#'   conf.low = c(0.1, -0.4, 0.2),
#'   conf.high = c(0.5, 0.0, 0.6),
#'   sample_size = c(120, 115, 98),
#'   p_value = c(0.012, 0.031, 0.004)
#' )
#'
#' p <- ggforestplot(coefs, n = "sample_size", p.value = "p_value")
#' add_forest_table(
#'   p,
#'   position = "left",
#'   columns = c("term", "n", "estimate", "p"),
#'   tab_spanner = list(Results = c("estimate", "p")),
#'   align = c("left", "right", "center", "right"),
#'   estimate_label = "Beta"
#' )
#'
#' # Show significance stars on the points only.
#' ggforestplot(coefs, n = "sample_size", p.value = "p_value", sig_stars = TRUE) +
#'   add_forest_table(
#'     position = "right",
#'     columns = c("term", "n", "estimate", "p"),
#'     estimate_label = "Beta"
#'   )
add_forest_table <- function(plot = NULL,
                             position = c("left", "right"),
                             columns = NULL,
                             term_header = "Term",
                             n_header = "N",
                             events_header = "Events",
                             estimate_label = NULL,
                             p_header = "P-value",
                             column_labels = NULL,
                             digits = NULL,
                             estimate_digits = NULL,
                             interval_digits = NULL,
                             p_digits = NULL,
                             estimate_fmt = NULL,
                             ci_fmt = NULL,
                             formatters = NULL,
                             reference_text = "Reference",
                             text_size = NULL,
                             header_text_size = NULL,
                             header_fontface = NULL,
                             header_family = NULL,
                             striped_rows = NULL,
                             stripe_fill = NULL,
                             stripe_colour = NULL,
                             stripe_alpha = NULL,
                             grid_lines = FALSE,
                             grid_line_colour = "black",
                             grid_linewidth = 0.3,
                             grid_line_linetype = 1,
                             table_width = NULL,
                             plot_width = NULL,
                             grid_line_size = NULL,
                             text_fontface = NULL,
                             text_family = NULL,
                             text_colour = NULL,
                             header_colour = NULL,
                             reference_text_size = NULL,
                             reference_fontface = NULL,
                             reference_family = NULL,
                             reference_colour = NULL,
                             row_header_text_size = NULL,
                             row_header_fontface = NULL,
                             row_header_family = NULL,
                             row_header_colour = NULL,
                             sig_stars = FALSE,
                             align = NULL,
                             align_headers = TRUE,
                             cell_formatters = NULL,
                             tab_spanner = NULL) {
  validate_align_headers(align_headers)
  validate_sig_stars(sig_stars)
  text_style <- forest_text_settings(
    text_size = text_size,
    header_text_size = header_text_size,
    header_fontface = header_fontface,
    header_family = header_family,
    text_fontface = text_fontface,
    text_family = text_family,
    text_colour = text_colour,
    header_colour = header_colour,
    reference_text_size = reference_text_size,
    reference_fontface = reference_fontface,
    reference_family = reference_family,
    reference_colour = reference_colour,
    row_header_text_size = row_header_text_size,
    row_header_fontface = row_header_fontface,
    row_header_family = row_header_family,
    row_header_colour = row_header_colour
  )
  if (!missing(grid_line_size)) {
    if (!missing(grid_linewidth)) {
      abort_forest(
        "Use only one of `grid_linewidth` or deprecated `grid_line_size`.",
        class = "ggforestplotR_invalid_table"
      )
    }
    warn_deprecated_argument("grid_line_size", "`grid_linewidth`")
    grid_linewidth <- grid_line_size
  }
  warn_deprecated_table_headers(c(
    term_header = !missing(term_header),
    n_header = !missing(n_header),
    events_header = !missing(events_header),
    p_header = !missing(p_header)
  ))

  if (!missing(digits)) {
    warn_deprecated_argument("digits", "`estimate_digits`, `interval_digits`, and `p_digits`")
  }

  position <- match.arg(position)

  adder <- structure(
    list(
      align = align,
      align_headers = align_headers,
      tab_spanner = tab_spanner,
      position = position,
      columns = columns,
      term_header = term_header,
      n_header = n_header,
      events_header = events_header,
      estimate_label = estimate_label,
      p_header = p_header,
      column_labels = capture_column_labels(rlang::enquo(column_labels)),
      digits = digits,
      estimate_digits = estimate_digits,
      interval_digits = interval_digits,
      p_digits = p_digits,
      estimate_fmt = estimate_fmt,
      ci_fmt = ci_fmt,
      sig_stars = sig_stars,
      formatters = formatters,
      cell_formatters = cell_formatters,
      reference_text = reference_text,
      text_style = text_style,
      striped_rows = striped_rows,
      stripe_fill = stripe_fill,
      stripe_colour = stripe_colour,
      stripe_alpha = stripe_alpha,
      grid_lines = grid_lines,
      grid_line_colour = grid_line_colour,
      grid_line_size = grid_linewidth,
      grid_line_linetype = grid_line_linetype,
      table_width = table_width,
      plot_width = plot_width
    ),
    class = "ggforestplot_table_adder"
  )

  if (is.null(plot)) {
    return(adder)
  }
  ggplot_add.ggforestplot_table_adder(adder, plot)
}

#' @export
#' @keywords internal
ggplot_add.ggforestplot_table_adder <- function(object, plot, ...) {
  rlang::exec(.compose_forest_table, plot = plot, !!!object)
}
