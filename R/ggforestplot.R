#' Draw a ggplot2 forest plot
#'
#' Builds a forest plot from standardized coefficient data or directly from a
#' fitted model.
#'
#' @param data A tidy coefficient data frame, a fitted model supported by
#'   [broom::tidy()], or a result object with its own estimates and intervals,
#'   such as output from `marginaleffects`, `emmeans`, `gtsummary`, or
#'   `parameters`. See the supported inputs in
#'   [as_forest_data()]. For result objects, `group`, `facet`, and `subgroup`
#'   map their identifier columns where the method supports it, and
#'   `conf.level` is only forwarded when supplied.
#' @param term Column name holding the model term identifiers.
#' @param estimate Column name holding the point estimates.
#' @param conf.low Column name holding the lower confidence bounds.
#' @param conf.high Column name holding the upper confidence bounds.
#' @param label Optional column name used for the displayed row labels.
#' @param term_labels Optional named vector used to relabel displayed terms.
#'   Names should match values in the term column and values are the labels to
#'   display.
#' @param group Optional column name used for color-grouping estimates. If this
#'   column is a factor, its levels control the group legend and vertical dodge
#'   order.
#' @param row_type Optional data-frame column mapping for semantic row types.
#'   `"estimate"` and `"summary"` rows draw points and intervals;
#'   `"reference"`, `"header"`, and `"spacer"` rows occupy display space
#'   without geometry. Existing `forest_data` objects define this internally.
#'   Use `point_shape` to distinguish summary markers.
#' @param subgroup Optional column name defining hierarchical subgroup blocks.
#'   Missing or empty values identify ordinary standalone estimates. Each
#'   non-empty subgroup must form one contiguous block within a facet. This is
#'   a presentation-only mapping; subgroups and contrasts are not inferred.
#'   With the default `p_method = "overall"` forest-data metadata, the first
#'   nonmissing p-value for each subgroup and estimate group, when applicable,
#'   is displayed on its parent row and child p-value cells are suppressed.
#'   `p_method = "level"` retains p-values on child rows. For fitted models,
#'   first call [tidy_forest_model()] with `subgroup`, `focal`, and the desired
#'   `p_method`; direct model calls do not perform post-estimation subgroup
#'   inference inside the plotting layer.
#' @param facet Optional column name used to split rows into faceted plot
#'   sections. If this column is a factor, its levels control facet order.
#' @param facet_strip_position Positioning for facet strip labels.
#' @param separate_groups Optional column name used to identify labeled
#'   variable blocks that can be outlined with grid lines.
#' @param n Optional column name holding sample sizes or other N labels for
#'   table helpers.
#' @param events Optional column name holding event counts or event labels for
#'   table helpers.
#' @param sig_stars Logical. If TRUE, draw stars above estimate and summary
#'   points using their unrounded p-values: `***` for p < 0.001, `**` for
#'   p < 0.01, and `*` for p < 0.05. Missing p-values and overall subgroup
#'   tests receive no stars. Tables have their own `sig_stars` setting.
#' @param p.value Optional column name holding p-values.
#' @param p_method Subgroup p-value placement for data-frame input.
#'   `"overall"` displays one p-value on each subgroup header; `"level"`
#'   displays p-values on the subgroup estimate rows. Fitted-model subgroup
#'   data inherit this choice from [tidy_forest_model()].
#' @param exponentiate For fitted models, `TRUE` exponentiates the coefficients
#'   (e.g. log-odds to odds ratios) and `NULL` uses the model's conventional scale,
#'   such as hazard ratios for Cox models. For data frames, `exponentiate` does
#'   **not** transform anything: `TRUE` declares that the estimate and interval
#'   columns are already ratios, which draws a log10 axis with the reference line
#'   at 1. Exponentiate log-scale columns yourself before plotting them as ratios.
#' @param conf.level Confidence level represented by model or data-frame
#'   interval columns. Defaults to `0.95`.
#' @param sort_terms How to sort rows: `"none"`, `"descending"`, or
#'   `"ascending"`. Subgroup hierarchies require `"none"` so their source order
#'   is preserved.
#' @param point_size A finite non-negative number for a constant marker size,
#'   or a single column name for sizes mapped from numeric data. Mapped values
#'   must be finite and non-negative on estimate and summary rows. Column-based
#'   sizes use the standard ggplot2 size scale; customize them with
#'   [ggplot2::scale_size_continuous()] or [ggplot2::scale_size_area()].
#' @param point_shape A fixed marker shape or the name of a source column.
#'   A matching column name takes precedence over a fixed character shape.
#'   Numeric columns use shape codes from 0 to 25 directly. Character and
#'   factor columns use a discrete shape scale, which can be customized with
#'   [ggplot2::scale_shape_manual()]. Supply a shape value on every estimate
#'   and summary row.
#' @param linewidth Line width for confidence intervals.
#' @param line_size Deprecated. Use `linewidth` instead.
#' @param staple_width Width of the terminal staples on confidence interval
#'   lines.
#' @param ci_limits Optional numeric vector of length 2 used to truncate
#'   displayed confidence intervals. Intervals extending beyond these limits
#'   are clipped to the boundary and marked with arrows when `ci_arrows` is
#'   `TRUE`.
#' @param ci_arrows Logical; if `TRUE`, draw outward-facing arrows for
#'   confidence intervals truncated by `ci_limits`.
#' @param ci_arrow_length Length of CI truncation arrows in inches.
#' @param ci_arrow_type Arrowhead type for truncated confidence intervals.
#'   Passed to [grid::arrow()].
#' @param dodge_width Horizontal dodging used for grouped estimates.
#' @param separate_lines Logical; if `TRUE`, draw grid lines
#'   around each labeled block identified by `separate_groups`.
#' @param separator_line_linetype Line type used for separator lines.
#' @param separator_line_colour Colour used for separator lines.
#' @param separator_linewidth Line width used for separator lines.
#' @param separator_line_size Deprecated. Use `separator_linewidth` instead.
#' @param striped_rows Logical; if `TRUE`, shade alternating rows.
#' @param stripe_fill Fill color used for shaded rows.
#' @param stripe_colour Border color for shaded rows.
#' @param stripe_alpha Transparency for shaded rows.
#' @param ref_line Numeric x-value where the reference line is drawn, or
#'   `NULL` to hide it. When omitted, the value is taken from the
#'   `forest_data` metadata, such as `0` for additive effects and `1` for
#'   ratios.
#' @param ref_label Optional label drawn alongside the reference line.
#' @param ref_linetype Line type for the reference line.
#' @param ref_colour Colour for the reference line.
#' @param ref_color Deprecated. Use `ref_colour` instead.
#'
#' @return A `ggplot` object. Use standard `ggplot2` functions such as
#'   [ggplot2::labs()] for plot labels, and add composition helpers after
#'   styling the main plot.
#' @export
#'
#' @examples
#' coefs <- data.frame(
#'   term = c("Age", "BMI", "Treatment"),
#'   estimate = c(0.10, -0.08, 0.34),
#'   conf.low = c(0.02, -0.16, 0.12),
#'   conf.high = c(0.18, 0.00, 0.56)
#' )
#'
#' ggforestplot(coefs)
#'
#' ggforestplot(coefs, striped_rows = TRUE, point_shape = 17)
ggforestplot <- function(data,
                         term = "term",
                         estimate = "estimate",
                         conf.low = "conf.low",
                         conf.high = "conf.high",
                         label = term,
                         term_labels = NULL,
                         group = NULL,
                         facet = NULL,
                         facet_strip_position = c("left", "right"),
                         separate_groups = NULL,
                         n = NULL,
                         events = NULL,
                         p.value = NULL,
                         exponentiate = NULL,
                         conf.level = 0.95,
                         sort_terms = c("none", "descending", "ascending"),
                         point_size = 2.3,
                         point_shape = 19,
                         linewidth = 0.5,
                         line_size = NULL,
                         staple_width = 0.2,
                         ci_limits = NULL,
                         ci_arrows = TRUE,
                         ci_arrow_length = 0.08,
                         ci_arrow_type = c("closed", "open"),
                         dodge_width = 0.6,
                         separate_lines = FALSE,
                         separator_line_linetype = 2,
                         separator_line_colour = "black",
                         separator_linewidth = 0.4,
                         striped_rows = FALSE,
                         stripe_fill = "grey95",
                         stripe_colour = NA,
                         stripe_alpha = 1,
                         ref_line = NULL,
                         ref_label = NULL,
                         ref_linetype = 2,
                         ref_colour = "grey60",
                         subgroup = NULL,
                         p_method = c("overall", "level"),
                         row_type = NULL,
                         ref_color = NULL,
                         separator_line_size = NULL,
                         sig_stars = FALSE) {
  validate_sig_stars(sig_stars)
  if (!missing(ref_color)) {
    if (!missing(ref_colour)) {
      abort_forest(
        "Use only one of `ref_colour` or deprecated `ref_color`.",
        class = "ggforestplotR_invalid_plot"
      )
    }
    warn_deprecated_argument("ref_color", "`ref_colour`")
    ref_colour <- ref_color
  }
  if (!missing(separator_line_size)) {
    if (!missing(separator_linewidth)) {
      abort_forest(
        "Use only one of `separator_linewidth` or deprecated `separator_line_size`.",
        class = "ggforestplotR_invalid_plot"
      )
    }
    warn_deprecated_argument("separator_line_size", "`separator_linewidth`")
    separator_linewidth <- separator_line_size
  }
  ref_line_missing <- missing(ref_line)
  conf_level_missing <- missing(conf.level)
  p_method_missing <- missing(p_method)

  if (!missing(line_size)) {
    if (!missing(linewidth)) {
      abort_forest(
        "Use only one of `linewidth` or deprecated `line_size`.",
        class = "ggforestplotR_invalid_plot"
      )
    }

    warn_deprecated_argument("line_size", "`linewidth`")
    linewidth <- line_size
  }

  sort_terms <- match.arg(sort_terms)
  facet_strip_position <- match.arg(facet_strip_position)
  ci_arrow_type <- match.arg(ci_arrow_type)
  p_method <- match.arg(p_method)

  if (inherits(data, "ggforestplot_bound_models") && !is.null(exponentiate)) {
    abort_forest(
      "`exponentiate` is set by `bind_forest_models()`; pass it there instead.",
      class = "ggforestplotR_invalid_plot"
    )
  }
  if (inherits(data, "forest_data") && !conf_level_missing) {
    abort_forest(
      "`conf.level` is already defined by the `forest_data` metadata.",
      class = "ggforestplotR_invalid_plot"
    )
  }
  if (inherits(data, "forest_data") && !p_method_missing) {
    abort_forest(
      "`p_method` is already defined by the `forest_data` metadata.",
      class = "ggforestplotR_invalid_plot"
    )
  }
  if (!is.null(row_type) && !is.data.frame(data)) {
    abort_forest(
      "`row_type` is only a mapping for data-frame input.",
      class = "ggforestplotR_invalid_plot"
    )
  }
  if (!is.null(row_type) && inherits(data, "forest_data")) {
    abort_forest(
      "`row_type` is already defined by the `forest_data` object.",
      class = "ggforestplotR_invalid_plot"
    )
  }

  forest_data <- if (inherits(data, "forest_data")) {
    as_forest_data(
      data,
      exponentiate = exponentiate,
      term_labels = term_labels,
      sort_terms = sort_terms
    )
  } else if (is_forest_result(data)) {
    # Post-estimation and summary-table objects carry their own estimates,
    # intervals, and confidence level, so only explicit choices are forwarded.
    result_args <- list(
      exponentiate = exponentiate,
      term_labels = term_labels,
      sort_terms = sort_terms
    )
    if (!conf_level_missing) {
      result_args$conf.level <- conf.level
    }
    if (!p_method_missing) {
      result_args$p_method <- p_method
    }
    mapped_columns <- list(group = group, facet = facet, subgroup = subgroup)
    mapped_columns <- mapped_columns[!vapply(mapped_columns, is.null, logical(1))]
    rlang::exec(as_forest_data, data, !!!result_args, !!!mapped_columns)
  } else if (is.data.frame(data)) {
    as_forest_data(
      data = data,
      term = term,
      estimate = estimate,
      conf.low = conf.low,
      conf.high = conf.high,
      label = label,
      term_labels = term_labels,
      group = group,
      subgroup = subgroup,
      row_type = row_type,
      facet = facet,
      separate_groups = separate_groups,
      n = n,
      events = events,
      p.value = p.value,
      p_method = p_method,
      exponentiate = exponentiate,
      conf.level = conf.level,
      sort_terms = sort_terms
    )
  } else {
    if (!is.null(subgroup)) {
      abort_forest(
        paste0(
          "For fitted models, estimate subgroup effects with ",
          "`tidy_forest_model(model, subgroup = ..., focal = ...)` before ",
          "calling `ggforestplot()`."
        ),
        class = "ggforestplotR_invalid_plot"
      )
    }
    as_forest_data(
      data,
      exponentiate = exponentiate,
      conf.level = conf.level,
      term_labels = term_labels,
      sort_terms = sort_terms
    )
  }
  metadata <- forest_metadata(forest_data)
  plot_exponentiate <- identical(metadata$axis_transform, "log10")
  estimate_label <- metadata$effect_label
  axis_label <- forest_axis_label(metadata)
  column_mapping <- metadata$column_mapping
  group_title <- default_group_table_header(forest_data)
  point_size_column <- resolve_point_size_column(forest_data, point_size)
  point_shape_column <- resolve_point_shape_column(forest_data, point_shape)

  default_ref_line <- metadata$reference_value

  if (ref_line_missing) {
    ref_line <- default_ref_line
  }

  draw_ref_line <- !is.null(ref_line)

  if (isTRUE(draw_ref_line) && (!is.numeric(ref_line) || length(ref_line) != 1L || is.na(ref_line))) {
    abort_forest(
      "`ref_line` must be a single numeric value or `NULL`.",
      class = "ggforestplotR_invalid_plot"
    )
  }

  if (isTRUE(plot_exponentiate) && isTRUE(draw_ref_line) && ref_line <= 0) {
    abort_forest(
      "`ref_line` must be positive for exponentiated plots.",
      class = "ggforestplotR_invalid_plot"
    )
  }

  ci_limits <- validate_ci_limits(ci_limits, exponentiate = plot_exponentiate)

  if (!is.logical(ci_arrows) || length(ci_arrows) != 1L || is.na(ci_arrows)) {
    abort_forest(
      "`ci_arrows` must be `TRUE` or `FALSE`.",
      class = "ggforestplotR_invalid_plot"
    )
  }

  if (!is.numeric(ci_arrow_length) || length(ci_arrow_length) != 1L ||
    is.na(ci_arrow_length) || ci_arrow_length <= 0) {
    abort_forest(
      "`ci_arrow_length` must be a single positive number.",
      class = "ggforestplotR_invalid_plot"
    )
  }

  display_data <- build_forest_plot_data(forest_data)
  forest_data <- display_data$forest_data
  plot_data <- display_data$plot_data
  geometry_data <- plot_data[
    plot_data$row_type %in% forest_geometry_row_types(), , drop = FALSE
  ]
  stripe_data <- display_data$stripe_data
  separator_data <- display_data$separator_data
  plot_stripe_data <- stripe_data
  plot_x_limits <- NULL
  stripe_layer_index <- NULL
  separator_layer_index <- NULL

  if (!is.null(ci_limits)) {
    plot_x_limits <- ci_limits
  } else if (isTRUE(plot_exponentiate)) {
    plot_x_limits <- default_plot_background_limits(
      geometry_data,
      exponentiate = plot_exponentiate,
      include_zero = draw_ref_line,
      ref_line = ref_line
    )
  }

  if (isTRUE(plot_exponentiate)) {
    plot_stripe_data$xmin <- plot_x_limits[1]
    plot_stripe_data$xmax <- plot_x_limits[2]
  }

  ci_plot_data <- build_ci_plot_data(
    geometry_data,
    ci_limits = ci_limits,
    exponentiate = plot_exponentiate
  )
  has_groups <- has_table_values(geometry_data, "group")
  dodge <- position_forest_dodge(width = dodge_width)
  point_mapping <- if (has_groups) {
    ggplot2::aes(
      x = .data$estimate,
      y = .data$row_key,
      colour = .data$group
    )
  } else {
    ggplot2::aes(
      x = .data$estimate,
      y = .data$row_key
    )
  }
  ci_mapping <- if (has_groups) {
    ggplot2::aes(
      x = .data$ci_estimate,
      y = .data$row_key,
      xmin = .data$ci_low,
      xmax = .data$ci_high,
      colour = .data$group
    )
  } else {
    ggplot2::aes(
      x = .data$ci_estimate,
      y = .data$row_key,
      xmin = .data$ci_low,
      xmax = .data$ci_high
    )
  }

  p <- ggplot2::ggplot(ci_plot_data, point_mapping)
  if (any(plot_data$row_type != "estimate")) {
    p <- p + ggplot2::geom_blank(
      data = plot_data,
      mapping = ggplot2::aes(y = .data$row_key),
      inherit.aes = FALSE
    )
  }

  if (isTRUE(striped_rows)) {
    p <- p + ggplot2::geom_rect(
      data = plot_stripe_data[plot_stripe_data$fill_key == "stripe", , drop = FALSE],
      mapping = ggplot2::aes(
        xmin = .data$xmin,
        xmax = .data$xmax,
        ymin = .data$ymin,
        ymax = .data$ymax
      ),
      inherit.aes = FALSE,
      fill = stripe_fill,
      colour = stripe_colour,
      alpha = stripe_alpha
    )
    stripe_layer_index <- length(p$layers)
  }

  if (isTRUE(separate_lines) && nrow(separator_data) > 0L) {
    p <- p + ggplot2::geom_hline(
      data = separator_data,
      mapping = ggplot2::aes(yintercept = .data$yintercept),
      linetype = separator_line_linetype,
      colour = separator_line_colour,
      linewidth = separator_linewidth
    )
    separator_layer_index <- length(p$layers)
  }

  left_arrow_data <- ci_plot_data[ci_plot_data$ci_truncated_left, , drop = FALSE]
  right_arrow_data <- ci_plot_data[ci_plot_data$ci_truncated_right, , drop = FALSE]
  arrow_caps <- isTRUE(ci_arrows) &&
    any(ci_plot_data$ci_truncated_left | ci_plot_data$ci_truncated_right)
  arrow_spec <- grid::arrow(
    length = grid::unit(ci_arrow_length, "inches"),
    type = ci_arrow_type
  )

  if (isTRUE(arrow_caps)) {
    complete_ci_data <- ci_plot_data[
      !ci_plot_data$ci_truncated_left & !ci_plot_data$ci_truncated_right,
      ,
      drop = FALSE
    ]
    truncated_ci_data <- ci_plot_data[
      ci_plot_data$ci_truncated_left | ci_plot_data$ci_truncated_right,
      ,
      drop = FALSE
    ]

    if (nrow(complete_ci_data) > 0L) {
      p <- p + ggplot2::geom_errorbar(
        data = ci_plot_data,
        mapping = ci_mapping,
        width = staple_width,
        linewidth = linewidth,
        position = position_forest_dodge(
          dodge_width,
          !ci_plot_data$ci_truncated_left & !ci_plot_data$ci_truncated_right
        ),
        orientation = "y"
      )
    }

    if (nrow(truncated_ci_data) > 0L) {
      p <- p + ggplot2::geom_errorbar(
        data = ci_plot_data,
        mapping = ci_mapping,
        width = 0,
        linewidth = linewidth,
        position = position_forest_dodge(
          dodge_width,
          ci_plot_data$ci_truncated_left | ci_plot_data$ci_truncated_right
        ),
        orientation = "y"
      )
    }

    low_staple_data <- truncated_ci_data[!truncated_ci_data$ci_truncated_left, , drop = FALSE]
    high_staple_data <- truncated_ci_data[!truncated_ci_data$ci_truncated_right, , drop = FALSE]
    low_staple_mapping <- if (has_groups) {
      ggplot2::aes(
        x = .data$ci_low,
        y = .data$row_key,
        xmin = .data$ci_low,
        xmax = .data$ci_low,
        colour = .data$group
      )
    } else {
      ggplot2::aes(
        x = .data$ci_low,
        y = .data$row_key,
        xmin = .data$ci_low,
        xmax = .data$ci_low
      )
    }
    high_staple_mapping <- if (has_groups) {
      ggplot2::aes(
        x = .data$ci_high,
        y = .data$row_key,
        xmin = .data$ci_high,
        xmax = .data$ci_high,
        colour = .data$group
      )
    } else {
      ggplot2::aes(
        x = .data$ci_high,
        y = .data$row_key,
        xmin = .data$ci_high,
        xmax = .data$ci_high
      )
    }

    if (nrow(low_staple_data) > 0L) {
      p <- p + ggplot2::geom_errorbar(
        data = ci_plot_data,
        mapping = low_staple_mapping,
        width = staple_width,
        linewidth = linewidth,
        position = position_forest_dodge(
          dodge_width,
          !ci_plot_data$ci_truncated_left & ci_plot_data$ci_truncated_right
        ),
        orientation = "y"
      )
    }

    if (nrow(high_staple_data) > 0L) {
      p <- p + ggplot2::geom_errorbar(
        data = ci_plot_data,
        mapping = high_staple_mapping,
        width = staple_width,
        linewidth = linewidth,
        position = position_forest_dodge(
          dodge_width,
          ci_plot_data$ci_truncated_left & !ci_plot_data$ci_truncated_right
        ),
        orientation = "y"
      )
    }
  } else {
    p <- p + ggplot2::geom_errorbar(
      mapping = ci_mapping,
      width = staple_width,
      linewidth = linewidth,
      position = dodge,
      orientation = "y"
    )
  }

  if (isTRUE(ci_arrows) && nrow(left_arrow_data) > 0L) {
    left_arrow_mapping <- if (has_groups) {
      ggplot2::aes(
        x = .data$ci_arrow_left_start,
        xend = .data$ci_low,
        y = .data$row_key,
        yend = .data$row_key,
        colour = .data$group
      )
    } else {
      ggplot2::aes(
        x = .data$ci_arrow_left_start,
        xend = .data$ci_low,
        y = .data$row_key,
        yend = .data$row_key
      )
    }
    p <- p + ggplot2::geom_segment(
      data = ci_plot_data,
      mapping = left_arrow_mapping,
      inherit.aes = FALSE,
      linewidth = linewidth,
      arrow = arrow_spec,
      position = position_forest_dodge(
        dodge_width, ci_plot_data$ci_truncated_left
      )
    )
  }

  if (isTRUE(ci_arrows) && nrow(right_arrow_data) > 0L) {
    right_arrow_mapping <- if (has_groups) {
      ggplot2::aes(
        x = .data$ci_arrow_right_start,
        xend = .data$ci_high,
        y = .data$row_key,
        yend = .data$row_key,
        colour = .data$group
      )
    } else {
      ggplot2::aes(
        x = .data$ci_arrow_right_start,
        xend = .data$ci_high,
        y = .data$row_key,
        yend = .data$row_key
      )
    }
    p <- p + ggplot2::geom_segment(
      data = ci_plot_data,
      mapping = right_arrow_mapping,
      inherit.aes = FALSE,
      linewidth = linewidth,
      arrow = arrow_spec,
      position = position_forest_dodge(
        dodge_width, ci_plot_data$ci_truncated_right
      )
    )
  }

  point_args <- list(shape = point_shape, position = dodge)
  point_aes <- list()

  if (is.null(point_size_column)) {
    point_args$size <- point_size
  } else {
    point_aes$size <- rlang::expr(.data[[!!point_size_column]])
  }

  if (!is.null(point_shape_column)) {
    point_args$shape <- NULL
    point_aes$shape <- rlang::expr(.data[[!!point_shape_column]])
    # Keep shape categories from changing the interval dodge positions.
    dodge_group <- if (has_groups) "group" else "row_key"
    point_aes$group <- rlang::expr(.data[[!!dodge_group]])
  }

  if (length(point_aes) > 0L) {
    # Use source values before CI clipping adds its own derived columns.
    point_args$data <- geometry_data
    point_args$mapping <- ggplot2::aes(!!!point_aes)
  }

  p <- p + rlang::exec(ggplot2::geom_point, !!!point_args)
  if (sig_stars) {
    geometry_data$.forest_stars <- forest_significance_stars(geometry_data$p.value)
    p <- p + ggplot2::geom_text(
      ggplot2::aes(label = .data$.forest_stars),
      data = geometry_data, position = dodge, vjust = -0.4,
      show.legend = FALSE
    )
  }

  if (!is.null(point_size_column)) {
    p <- p + ggplot2::labs(size = point_size)
  }
  if (!is.null(point_shape_column)) {
    p <- p + ggplot2::labs(shape = point_shape)
    if (is.numeric(geometry_data[[point_shape_column]])) {
      p <- p + ggplot2::scale_shape_identity()
    }
  }

  p <- p +
    ggplot2::scale_y_discrete(
      labels = display_data$axis_labels,
      drop = TRUE
    ) +
    ggplot2::theme_bw() +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      strip.placement = "outside"
    )

  if (isTRUE(draw_ref_line)) {
    p <- p + ggplot2::geom_vline(
      xintercept = ref_line,
      linetype = ref_linetype,
      colour = ref_colour
    )

    if (!is.null(ref_label)) {
      p <- p + ggplot2::annotate(
        "text",
        x = ref_line,
        y = Inf,
        label = ref_label,
        angle = 90,
        hjust = 1.1,
        vjust = -0.4,
        colour = ref_colour
      )
    }
  }

  if (isTRUE(plot_exponentiate)) {
    p <- p + ggplot2::scale_x_log10(
      limits = plot_x_limits,
      expand = ggplot2::expansion(mult = 0)
    )
  } else if (!is.null(plot_x_limits)) {
    p <- p + ggplot2::scale_x_continuous(
      limits = plot_x_limits,
      expand = ggplot2::expansion(mult = 0)
    )
  }

  if (isTRUE(display_data$has_groupings)) {
    p <- p + ggplot2::facet_wrap(
      ggplot2::vars(grouping_panel),
      ncol = 1,
      scales = "free_y",
      strip.position = facet_strip_position
    )
  }

  if (isTRUE(has_groups)) {
    p <- p + ggplot2::scale_colour_discrete(
      breaks = function(values) values[!is.na(values)],
      na.translate = TRUE,
      na.value = "black"
    )
  }

  p <- p + ggplot2::labs(
    x = axis_label,
    y = NULL,
    colour = if (has_groups) group_title else NULL
  )

  p$ggforestplotR_state <- list(
    forest_data = forest_data,
    display_data = plot_data,
    full_forest_data = forest_data,
    full_display_data = plot_data,
    column_mapping = column_mapping,
    stripe_data = stripe_data,
    stripe_layer_index = stripe_layer_index,
    separator_data = separator_data,
    separator_layer_index = separator_layer_index,
    has_groupings = display_data$has_groupings,
    facet_strip_position = facet_strip_position,
    defaults = list(
      striped_rows = striped_rows,
      stripe_fill = stripe_fill,
      stripe_colour = stripe_colour,
      stripe_alpha = stripe_alpha,
      exponentiate = plot_exponentiate,
      estimate_label = estimate_label,
      axis_label = axis_label,
      conf.level = metadata$conf_level,
      ref_line = ref_line,
      ref_label = ref_label,
      ci_limits = ci_limits,
      ci_arrows = ci_arrows,
      dodge_width = dodge_width
    )
  )

  p
}
