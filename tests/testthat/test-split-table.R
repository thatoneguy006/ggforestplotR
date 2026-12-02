test_that("add_split_table requires left and right table columns", {
  raw <- make_simple_forest_data(
    sample_size = c(120, 115)
  )

  p <- ggforestplot(raw, n = "sample_size")

  expect_error(
    add_split_table(p, left_columns = character()),
    "left-side column"
  )

  expect_error(
    add_split_table(p, right_columns = character()),
    "right-side column"
  )
})

test_that("add_split_table accepts split columns by name or position", {
  raw <- make_table_forest_data()
  p <- ggforestplot(
    raw,
    n = "sample_size",
    events = "event_count",
    p.value = "p_value"
  )

  named <- p + add_split_table(
    left_columns = c("term", "sample_size", "event_count"),
    right_columns = c("estimate", "p")
  )
  positioned <- p + add_split_table(
    left_columns = c(1, 5, 6),
    right_columns = c(2, 7)
  )

  expect_equal(positioned$patches$plots[[1L]]$data, named$patches$plots[[1L]]$data)
  expect_equal(positioned$data, named$data)
})

test_that("add_split_table removes panel border and keeps x-axis line", {
  raw <- make_table_forest_data()

  out <- add_split_table(
    ggforestplot(
      raw,
      n = "sample_size",
      events = "event_count",
      p.value = "p_value"
    ) + ggplot2::labs(title = "Split"),
    left_columns = c("term", "n", "events"),
    right_columns = c("estimate", "p")
  )

  center_plot <- out$patches$plots[[2]]

  expect_s3_class(center_plot$theme$panel.border, "element_blank")
  expect_s3_class(center_plot$theme$axis.line.x, "element_line")
  expect_s3_class(center_plot$theme$axis.line.y, "element_blank")
  expect_s3_class(center_plot$theme$panel.grid.major, "element_blank")
  expect_s3_class(center_plot$theme$panel.grid.minor, "element_blank")
})

test_that("add_split_table uses split-specific alignment and no grid lines", {
  raw <- make_table_forest_data()

  p <- ggforestplot(
    raw,
    n = "sample_size",
    events = "event_count",
    p.value = "p_value"
  )
  out <- add_split_table(
    p,
    left_columns = c("term", "n", "events"),
    right_columns = c("estimate", "p"),
    striped_rows = TRUE
  )
  panels <- attr(out, "ggforestplotR_composition")$panels
  left_plot <- panels[[1L]]
  right_plot <- panels[[3L]]

  left_built <- ggplot2::ggplot_build(left_plot)
  right_built <- ggplot2::ggplot_build(right_plot)

  expect_equal(left_plot$layers[[2]]$aes_params$hjust, 0)
  expect_equal(right_plot$layers[[2]]$aes_params$hjust, 1)
  expect_equal(left_plot$theme$axis.text.x.top$hjust, 0)
  expect_equal(right_plot$theme$axis.text.x.top$hjust, 1)
  expect_length(
    Filter(function(x) "yintercept" %in% names(x), left_built$data),
    0L
  )
  expect_length(
    Filter(function(x) "yintercept" %in% names(x), right_built$data),
    0L
  )
})

test_that("add_split_table propagates header styling to both side tables", {
  raw <- make_table_forest_data()
  p <- ggforestplot(
    raw,
    n = "sample_size",
    events = "event_count",
    p.value = "p_value"
  )
  out <- add_split_table(
    p,
    left_columns = c("term", "n"),
    right_columns = c("estimate", "p"),
    header_text_size = 13,
    header_fontface = "plain",
    header_family = "serif"
  )
  side_tables <- c(out$patches$plots[1], list(out))

  for (table_plot in side_tables) {
    expect_equal(table_plot$theme$axis.text.x.top$size, 13)
    expect_equal(table_plot$theme$axis.text.x.top$face, "plain")
    expect_equal(table_plot$theme$axis.text.x.top$family, "serif")
  }
})

test_that("add_split_table sizes panels from split column counts", {
  raw <- make_table_forest_data()
  raw$term[1L] <- "Very long predictor name"
  p <- ggforestplot(raw, n = "sample_size", events = "event_count", p.value = "p_value")

  out_equal <- p +
    add_split_table(left_columns = c("term", "events"), right_columns = c("estimate", "p"))
  widths_equal <- out_equal$patches$layout$widths

  out_unequal <- p +
    add_split_table(left_columns = "term", right_columns = c("estimate", "p"))
  widths_unequal <- out_unequal$patches$layout$widths

  out_three <- p +
    add_split_table(left_columns = c("term", "n", "events"), right_columns = "estimate")
  widths_three <- out_three$patches$layout$widths

  expect_equal(widths_equal, c(2.5, 2.5, 2.5))
  expect_equal(widths_unequal, c(1.25, 2.5, 2.5))
  expect_equal(widths_three, c(2.5 * (4 / 3), 2.5, 1.25))
})

test_that("add_split_table validates events requests", {
  raw <- make_simple_forest_data()

  p <- ggforestplot(raw)

  expect_error(
    add_split_table(p, left_columns = c("term", "events"), right_columns = "estimate"),
    "An `events` column is required"
  )
})
