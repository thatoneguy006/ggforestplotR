# Changelog

## ggforestplotR 1.0.0

### Bug Fixes

- Forest plots of `emmeans` contrasts now draw the reference line at the
  tested null, including after conversion between log and ratio scales
  ([\#53](https://github.com/thatoneguy006/ggforestplotR/issues/53)).

### Major Changes

- Both forest table helpers accept `tab_spanner` to add headings across
  adjacent columns, e.g. `list(Results = c("estimate", "ci"))`
  ([\#56](https://github.com/thatoneguy006/ggforestplotR/issues/56)).

- Both forest table helpers accept `cell_formatters` to wrap row labels,
  source text, and formatted estimates, including per-group cells
  ([\#55](https://github.com/thatoneguy006/ggforestplotR/issues/55)).

- Table headers can be wrapped with expressions such as
  `column_labels = c(estimate = stringr::str_wrap(estimate, 12))` in
  [`add_forest_table()`](https://thatoneguy006.github.io/ggforestplotR/reference/add_forest_table.md)
  and
  [`add_split_table()`](https://thatoneguy006.github.io/ggforestplotR/reference/add_split_table.md)
  ([\#55](https://github.com/thatoneguy006/ggforestplotR/issues/55)).

- [`add_forest_table()`](https://thatoneguy006.github.io/ggforestplotR/reference/add_forest_table.md)
  and
  [`add_split_table()`](https://thatoneguy006.github.io/ggforestplotR/reference/add_split_table.md)
  accept `align` to set the horizontal alignment of cells and headers
  globally or by column. Use `align_headers = FALSE` to align only the
  body
  ([\#54](https://github.com/thatoneguy006/ggforestplotR/issues/54)).

- [`ggforestplot()`](https://thatoneguy006.github.io/ggforestplotR/reference/ggforestplot.md),
  [`add_forest_table()`](https://thatoneguy006.github.io/ggforestplotR/reference/add_forest_table.md),
  and
  [`add_split_table()`](https://thatoneguy006.github.io/ggforestplotR/reference/add_split_table.md)
  now accept `sig_stars = TRUE` to mark estimates by p-value
  independently in the plot and table
  ([\#49](https://github.com/thatoneguy006/ggforestplotR/issues/49)).

- [`as_forest_data()`](https://thatoneguy006.github.io/ggforestplotR/reference/as_forest_data.md),
  [`ggforestplot()`](https://thatoneguy006.github.io/ggforestplotR/reference/ggforestplot.md),
  and
  [`bind_forest_models()`](https://thatoneguy006.github.io/ggforestplotR/reference/bind_forest_models.md)
  now integrate with common post-estimation packages
  ([\#8](https://github.com/thatoneguy006/ggforestplotR/issues/8)):

  - `marginaleffects` results from `comparisons()`, `avg_comparisons()`,
    `predictions()`, `avg_predictions()`, `slopes()`, `avg_slopes()`,
    and `hypotheses()`. The effect scale is inferred from the
    comparison, type, and transformation, and `group`, `facet`, and
    `subgroup` can map `term`, `contrast`, or `by` columns.
  - `emmeans` results from `emmeans()`,
    [`pairs()`](https://rdrr.io/r/graphics/pairs.html), `contrast()`,
    [`summary()`](https://rdrr.io/r/base/summary.html),
    [`confint()`](https://rdrr.io/r/stats/confint.html), and `emm_list`
    objects. Log odds ratio and log ratio contrasts can be shown as
    ratios with `exponentiate = TRUE`.
  - `gtsummary` regression tables from `tbl_regression()`,
    `tbl_uvregression()`, `tbl_merge()`, and `tbl_stack()`. Categorical
    variables become subgroup blocks with reference rows, merged tables
    become grouped estimates, stacked group headers become facets, and
    global p-values from `add_global_p()` are shown on subgroup headers.
  - [`parameters::model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html)
    tables.

- Added
  [`forest_theme()`](https://thatoneguy006.github.io/ggforestplotR/reference/forest_theme.md)
  for coordinated plot and table typography. Both table helpers now
  accept body, column-header, reference-row, and section/subgroup header
  text styling, with explicit table settings overriding theme defaults.

### Minor Changes

- Added a website gallery with eleven single-study forest tables and
  their reproducible source code.
- Reorganized the vignettes into customization, fitted-model workflows,
  and forest-data preparation guides. Added a supported-model overview
  and examples for marker sizes, CI truncation, panel widths, and
  directional labels.
- [`ggforestplot()`](https://thatoneguy006.github.io/ggforestplotR/reference/ggforestplot.md)
  now accepts a source column in `point_shape` to vary marker shapes
  across estimates and summary rows.

## ggforestplotR 0.6.0

CRAN release: 2026-11-04

### Major Changes

- Mixed-model subgroup effects are now population-level, excluding
  cluster-specific random slopes.
- Quasibinomial models now default to odds ratios (logit link) or risk
  ratios (log link), matching binomial models.
- [`bind_forest_models()`](https://thatoneguy006.github.io/ggforestplotR/reference/bind_forest_models.md)
  now stores model labels as a factor, so legends and dodge order follow
  the order models were supplied in rather than alphabetical order.
- Fitted `glmmTMB` models now plot only conditional-model coefficients;
  zero-inflation and dispersion coefficients were previously included
  and mislabelled.
- `point_size` now accepts a numeric source column name, such as `"N"`,
  to map marker sizes through a customizable ggplot2 size scale
  ([\#38](https://github.com/thatoneguy006/ggforestplotR/issues/38)).
- Fixed table alignment when `subgroup` and `group` are both mapped.
  Split tables now keep estimates and subgroup p-values on their
  intended rows
  ([\#40](https://github.com/thatoneguy006/ggforestplotR/issues/40)).
- Added vectorized `formatters` to both table helpers for estimates,
  confidence bounds, p-values, and preserved source columns. Digit
  settings and text templates remain available.
- Added semantic forest row types (`estimate`, `reference`, `header`,
  `summary`, and `spacer`) so tables can contain reference categories
  and structural rows without fabricated plot geometry.
- Added `reference_text` to both table helpers to customize reference
  cells.

### Minor Changes

- Building table compositions no longer opens a graphics device
  (e.g. creating `Rplots.pdf` in scripts).
- Unsupported inputs to
  [`ggforestplot()`](https://thatoneguy006.github.io/ggforestplotR/reference/ggforestplot.md)
  now fail with a clear error identifying the expected data frame or
  fitted model.
- Subgroup contrast labels no longer depend on the installed
  `marginaleffects` version’s label format.
- Numeric source columns shown in tables are now rounded to
  `estimate_digits` by default.
- Subsetting a `forest_data` object to fewer columns now drops metadata
  for removed source columns instead of erroring.
- The colour legend title now matches the table’s group header (“Model”
  for
  [`bind_forest_models()`](https://thatoneguy006.github.io/ggforestplotR/reference/bind_forest_models.md),
  otherwise the mapped group column name).
- [`as_forest_data()`](https://thatoneguy006.github.io/ggforestplotR/reference/as_forest_data.md)
  for data frames now defaults to `term`, `estimate`, `conf.low`, and
  `conf.high` column names, matching
  [`ggforestplot()`](https://thatoneguy006.github.io/ggforestplotR/reference/ggforestplot.md).
- Clarified that `exponentiate` transforms fitted-model coefficients but
  only declares the scale of data-frame columns.
- Fitted-model
  [`as_forest_data()`](https://thatoneguy006.github.io/ggforestplotR/reference/as_forest_data.md)
  methods now error on unknown arguments instead of silently ignoring
  them.
- Removed redundant `inherit.aes` arguments from horizontal separators
  to avoid warnings on older ggplot2 releases.
- Adding scales or tables to a forest plot no longer modifies the
  original plot object’s stripe and separator layers.
- Fixed breaks in row stripes at table borders when adding a favors
  footer to a split-table composition
  ([\#43](https://github.com/thatoneguy006/ggforestplotR/issues/43)).
- CI truncation arrows and interval caps now keep the same vertical
  dodge positions as their points, including grouped subgroup plots
  ([\#45](https://github.com/thatoneguy006/ggforestplotR/issues/45)).

### Breaking changes

- Renamed `ref_color` to `ref_colour` and `separator_line_size` to
  `separator_linewidth` in
  [`ggforestplot()`](https://thatoneguy006.github.io/ggforestplotR/reference/ggforestplot.md),
  `grid_line_size` to `grid_linewidth` in
  [`add_forest_table()`](https://thatoneguy006.github.io/ggforestplotR/reference/add_forest_table.md),
  and the data-frame `grouping` argument to `facet`. The former names
  remain as deprecated aliases; supplying both names errors.
- Forest-plot rows now always read top-to-bottom in data order.
  Previously, plots without structured rows or subgroups were drawn
  bottom-to-top, so adding a single header or subgroup inverted the
  plot, and `sort_terms = "descending"` placed the largest estimate at
  the bottom.

## ggforestplotR 0.5.0

CRAN release: 2026-09-14

### Breaking Changes

- Removed the deprecated `grouping` and `grouping_strip_position`
  arguments from
  [`ggforestplot()`](https://thatoneguy006.github.io/ggforestplotR/reference/ggforestplot.md).
  Use `facet` and `facet_strip_position` instead.

### Major Changes

- Implemented
  [`add_favors()`](https://thatoneguy006.github.io/ggforestplotR/reference/add_favors.md)
  for composing two-sided directional arrows and labels beneath the
  forest-plot panel.
- Added explicit `subgroup` mappings for mixed hierarchical displays,
  allowing standalone covariates and categorical subgroups to share a
  forest plot. Subgroup p-values can be delegated as “overall” or
  “level” via `p_method` in
  [`tidy_forest_model()`](https://thatoneguy006.github.io/ggforestplotR/reference/tidy_forest_model.md)
  ([\#11](https://github.com/thatoneguy006/ggforestplotR/issues/11))
- Added covariance-aware subgroup effects for fitted interaction models.
  [`tidy_forest_model()`](https://thatoneguy006.github.io/ggforestplotR/reference/tidy_forest_model.md)
  and fitted-model
  [`as_forest_data()`](https://thatoneguy006.github.io/ggforestplotR/reference/as_forest_data.md)
  methods now use `marginaleffects` to derive average slopes or
  comparisons from the original fit. Specify subgroups via either
  `subgroup = "auto"` or `subgroup = "var"`. Currently,
  continuous-by-factor and factor-by-factor interactions are supported.

### Minor Changes

- Grouped values in
  [`add_forest_table()`](https://thatoneguy006.github.io/ggforestplotR/reference/add_forest_table.md)
  and
  [`add_split_table()`](https://thatoneguy006.github.io/ggforestplotR/reference/add_split_table.md)
  now use the same vertical dodge as their plotted points, keeping table
  text aligned at different output sizes and with custom `dodge_width`
  values.
- Factor-valued `group` columns now retain their level order in legends,
  vertically dodged estimates, and aligned forest-table values.
- Deprecated `term_header`, `n_header`, `events_header`, and `p_header`
  in
  [`add_forest_table()`](https://thatoneguy006.github.io/ggforestplotR/reference/add_forest_table.md)
  and
  [`add_split_table()`](https://thatoneguy006.github.io/ggforestplotR/reference/add_split_table.md).
  Relabel displayed headers with the `column_labels` named vector
  instead.

## ggforestplotR 0.4.0

### Major Changes

- Added the `forest_data` S3 class as the package’s stable interchange
  format. It stores validated effect-scale, axis, confidence-level,
  reference-value, source-model, source-package, and source-column
  metadata.
  ([\#17](https://github.com/thatoneguy006/ggforestplotR/issues/17))
- Converted
  [`as_forest_data()`](https://thatoneguy006.github.io/ggforestplotR/reference/as_forest_data.md)
  into an S3 generic with methods for data frames, existing
  `forest_data` objects, linear and generalized linear models, Cox
  models, and supported mixed-model classes.
  ([\#19](https://github.com/thatoneguy006/ggforestplotR/issues/19))
- Refactored
  [`ggforestplot()`](https://thatoneguy006.github.io/ggforestplotR/reference/ggforestplot.md)
  to consume the `forest_data` contract instead of determining plotting
  behavior from the original model class.
- Added
  [`forest_metadata()`](https://thatoneguy006.github.io/ggforestplotR/reference/forest_metadata.md)
  for inspecting the semantic and provenance metadata associated with a
  `forest_data` object.

### Minor Changes

- Separated the semantic estimate scale from the plotting-axis
  transformation. Ratio estimates now use `estimate_scale = "ratio"` and
  `axis_transform = "log10"`; unexponentiated log-link coefficients use
  `estimate_scale = "log"` and an identity axis.
- [`bind_forest_models()`](https://thatoneguy006.github.io/ggforestplotR/reference/bind_forest_models.md)
  now returns `forest_data` and validates compatible estimate scales,
  axis transformations, reference values, and confidence levels before
  combining models.
- Fitted model objects and duplicate source data frames are not retained
  in `forest_data`; provenance records model classes, package names, and
  source column mappings instead.
- [`tidy_forest_model()`](https://thatoneguy006.github.io/ggforestplotR/reference/tidy_forest_model.md)
  remains available as a compatibility wrapper around the new
  [`as_forest_data()`](https://thatoneguy006.github.io/ggforestplotR/reference/as_forest_data.md)
  model methods.
- Legends positioned at the top or bottom are now collected at the
  patchwork level, centering them across the complete table-and-plot
  composition.
- Grouped tables now display model or group names in a dedicated,
  multiline column instead of prefixing every value. Include `"group"`
  wherever desired in `columns`, `left_columns`, or `right_columns`, and
  rename it through `column_labels` like any other table column.
- [`add_forest_table()`](https://thatoneguy006.github.io/ggforestplotR/reference/add_forest_table.md)
  now supports `table_width` and `plot_width` for controlling the
  relative widths of the two composed panels.

## ggforestplotR 0.3.1

CRAN release: 2026-08-04

### Minor Changes

- Fixed unintended behavior when passing custom columns to
  [`add_forest_table()`](https://thatoneguy006.github.io/ggforestplotR/reference/add_forest_table.md)
  specific to data-frame/plot inheritance.

## ggforestplotR 0.3.0

CRAN release: 2026-07-07

### Breaking Changes

- Removed the deprecated table-display shortcut arguments `show_terms`,
  `show_n`, `show_events`, `show_estimate`, and `show_p` from
  [`add_forest_table()`](https://thatoneguy006.github.io/ggforestplotR/reference/add_forest_table.md)
  and
  [`add_split_table()`](https://thatoneguy006.github.io/ggforestplotR/reference/add_split_table.md).
  Use `columns`, `left_columns`, and `right_columns` to choose table
  columns explicitly.
- Numeric table column positions now resolve against the supplied/source
  data columns in their original order, rather than the previous fixed
  built-in table-column order.

### Major Changes

- Added mixed-model support for
  [`tidy_forest_model()`](https://thatoneguy006.github.io/ggforestplotR/reference/tidy_forest_model.md)
  and
  [`ggforestplot()`](https://thatoneguy006.github.io/ggforestplotR/reference/ggforestplot.md)
  when `broom.mixed` is installed. Mixed-model tidiers are restricted to
  fixed effects so random-effect parameter rows are not plotted as
  terms.
  ([\#21](https://github.com/thatoneguy006/ggforestplotR/issues/21))
- Added confidence interval truncation support to
  [`ggforestplot()`](https://thatoneguy006.github.io/ggforestplotR/reference/ggforestplot.md)
  via `ci_limits`, with optional arrowheads for intervals extending
  beyond the displayed range.
  ([\#18](https://github.com/thatoneguy006/ggforestplotR/issues/18))
- Added
  [`bind_forest_models()`](https://thatoneguy006.github.io/ggforestplotR/reference/bind_forest_models.md)
  to stack multiple fitted models into one grouped forest-plot data
  frame.
  ([\#16](https://github.com/thatoneguy006/ggforestplotR/issues/16))

### Minor Changes

- Relaxed forest-data validation so only the core plot geometry columns
  `term`, `estimate`, `conf.low`, and `conf.high` are required. Optional
  table and grouping columns are validated only when used.

## ggforestplotR 0.2.2

CRAN release: 2026-06-05

### Minor Changes

- Faceted
  [`ggforestplot()`](https://thatoneguy006.github.io/ggforestplotR/reference/ggforestplot.md)
  output now respects factor level order in the `facet` column, allowing
  users to control facet ordering directly from their data.
- Fixed faceted
  [`ggforestplot()`](https://thatoneguy006.github.io/ggforestplotR/reference/ggforestplot.md)
  output when users add `scale_y_discrete(limits = ...)`, preserving
  per-facet row filtering while accepting visible term labels.
  ([\#20](https://github.com/thatoneguy006/ggforestplotR/issues/20))

## ggforestplotR 0.2.1

CRAN release: 2026-05-30

### Breaking Changes

- Simplified the reference-line API in
  [`ggforestplot()`](https://thatoneguy006.github.io/ggforestplotR/reference/ggforestplot.md):
  `ref_line` now takes the numeric reference value directly, and `NULL`
  hides the line.
- Replaced the older reference-line arguments with `ref_label`,
  `ref_linetype`, and `ref_color`.

### Major Changes

- Added `facet` and `facet_strip_position` as clearer names for grouped
  plot panels. The older `grouping` and `grouping_strip_position`
  arguments now warn and continue to work.
- Added `linewidth` for confidence interval widths. The older
  `line_size` argument now warns and continues to work.
- Added deprecation warnings for table-display shortcuts in favor of
  explicit `columns`, `left_columns`, and `right_columns` selections.

### Minor Changes

- Added `stripe_alpha` to control row stripe transparency across plots,
  side tables, and split tables.
  ([\#7](https://github.com/thatoneguy006/ggforestplotR/issues/7))
- Updated table helpers so they inherit custom y-axis ordering and
  filtering from the trained forest plot scale.
  ([\#9](https://github.com/thatoneguy006/ggforestplotR/issues/9))
- Updated vignettes and tests to use the clearer faceting and geometry
  argument names.

## ggforestplotR 0.2.0

CRAN release: 2026-05-20

### Major Changes

- Added separate table formatting controls for point estimates,
  confidence interval bounds, and p-values via `estimate_digits`,
  `interval_digits`, and `p_digits`.
- Added `ref_line`, `ref_line_value`, and `ref_line_label` to
  standardize reference-line naming while keeping `zero_line` arguments
  backward compatible.
- Added `term_labels`, a named-vector relabeling helper for displayed
  model terms.
- Expanded `add_forest_table(columns = ...)` and split-table column
  selection to support arbitrary preserved data columns in addition to
  built-in columns.
- Added `column_labels`, a named-vector helper for relabeling displayed
  table column headers.
- Added a built-in `ci` table column and `ci_fmt` so users can display
  point estimates and confidence intervals in separate columns.
  `conf.low` and `conf.high` are accepted as aliases for `ci`.

### Minor Changes

- Added model-aware default effect labels and scales, including odds
  ratios for binomial logit models and hazard ratios for Cox models.

## ggforestplotR 0.1.1

CRAN release: 2026-04-22

### Minor Changes

- Added `events` column support across
  [`ggforestplot()`](https://thatoneguy006.github.io/ggforestplotR/reference/ggforestplot.md),
  [`as_forest_data()`](https://thatoneguy006.github.io/ggforestplotR/reference/as_forest_data.md),
  [`add_forest_table()`](https://thatoneguy006.github.io/ggforestplotR/reference/add_forest_table.md),
  and
  [`add_split_table()`](https://thatoneguy006.github.io/ggforestplotR/reference/add_split_table.md).
  ([\#2](https://github.com/thatoneguy006/ggforestplotR/issues/2))
  ([\#3](https://github.com/thatoneguy006/ggforestplotR/issues/3))
  (Thanks [@sritchie73](https://github.com/sritchie73) for the
  suggestion)
- Added table header styling controls for font size, font face, and font
  family in both table helpers. (Thanks
  [@sritchie73](https://github.com/sritchie73) for the suggestion)
- Split table composition code into dedicated source files to simplify
  maintenance of the public API.
- Refined split-table examples and documentation to match the expanded
  numeric column mapping.

## ggforestplotR 0.1.0

CRAN release: 2026-03-25

### Major Changes

- Refined split-table layout logic, including dynamic panel widths from
  column counts, alignment controls, and cleaner stripe/background
  handling.
- [`add_forest_table()`](https://thatoneguy006.github.io/ggforestplotR/reference/add_forest_table.md)
  now allows for custom column ordering via the `columns` argument.
- Converted package documentation to roxygen-generated `NAMESPACE` and
  `.Rd` files.
- Reworked package documentation, including pkgdown configuration,
  README installation guidance, and the vignette set.

## ggforestplotR 0.0.0.9000

### Initial development version

- Added grouped section support for forest plots.
- Added
  [`add_forest_table()`](https://thatoneguy006.github.io/ggforestplotR/reference/add_forest_table.md)
  and
  [`add_split_table()`](https://thatoneguy006.github.io/ggforestplotR/reference/add_split_table.md)
  for plot-table composition.
- Added various plot and table customization options.
- Added package documentation, tests, and a getting-started vignette.
