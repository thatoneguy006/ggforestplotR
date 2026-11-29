test_that("spanners render above the selected columns on each table panel", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  plot <- ggforestplot(data.frame(
    term = "Age", n = 80, estimate = 2, conf.low = 1, conf.high = 3
  ), n = "n")
  groups <- list(Sample = c("term", "n"), Results = c("estimate", "ci"))
  columns <- unlist(groups, use.names = FALSE)
  side <- plot + add_forest_table(
    columns = columns, tab_spanner = groups,
    column_labels = c(estimate = "Effect"), align = "right"
  )
  split <- add_split_table(plot, left_columns = groups$Sample,
                           right_columns = groups$Results, tab_spanner = groups)
  get_title <- function(panel) {
    grobs <- ggplot2::ggplotGrob(panel)
    grobs$grobs[[match("xlab-t", grobs$layout$name)]]$children
  }
  for (panel in list(side[[1]], split[[1]], split[[3]])) {
    title <- get_title(panel)
    expect_s3_class(title[[2]], "segments")
    expect_equal(as.numeric(title[[1]]$x),
                 (as.numeric(title[[2]]$x0) + as.numeric(title[[2]]$x1)) / 2)
    built <- ggplot2::ggplot_build(panel)$layout$panel_params[[1L]]$x
    for (i in seq_along(title[[1]]$label)) {
      keys <- groups[[title[[1]]$label[i]]]
      cells <- panel$data
      x <- built$rescale(cells$column_position[cells$column_key %in% keys])
      expect_true(all(x >= as.numeric(title[[2]]$x0)[i] - 1e-8))
      expect_true(all(x <= as.numeric(title[[2]]$x1)[i] + 1e-8))
    }
  }
  expect_equal(get_title(side[[1]])[[1]]$label, names(groups))
  expect_equal(get_title(split[[1]])[[1]]$label, "Sample")
  expect_equal(get_title(split[[3]])[[1]]$label, "Results")
})

test_that("spanners reject ambiguous or unavailable column groups", {
  panels <- list(c("term", "n", "events"), c("estimate", "ci"))
  for (invalid in list(list("n"), list(A = "missing"), list(A = c("n", "ci")),
                       list(A = c("term", "events")), list(A = "n", B = "n"))) {
    expect_error(resolve_table_spanners(invalid, panels), "tab_spanner",
                 class = "ggforestplotR_invalid_table")
  }
})
