rendered_table_headers <- function(panel) {
  layout <- ggplot2::ggplotGrob(panel)
  axis <- layout$grobs[[match("axis-t", layout$layout$name)]]$children$axis
  title <- Filter(function(grob) inherits(grob, "titleGrob"), axis$grobs)
  title[[1L]]$children[[1L]]
}

test_that("explicit alignment applies to subgroup labels and each displayed column", {
  raw <- data.frame(
    term = c("Younger", "Older"), subgroup = "Age", estimate = c(1, 2),
    conf.low = c(0, 1), conf.high = c(2, 3)
  )
  plot <- ggforestplot(raw, subgroup = "subgroup")
  columns <- c("term", "estimate", "ci")
  align <- c("right", "left", "center")
  side <- plot + add_forest_table(columns = columns, align = align)
  split <- add_split_table(
    plot, left_columns = columns[1:2], right_columns = columns[3], align = align
  )
  expected <- c(term = 1, estimate = 0, ci = 0.5)
  for (panel in list(side[[1]], split[[1]], split[[3]])) {
    cells <- panel$data
    expect_equal(cells$text_hjust, unname(expected[cells$column_key]))
    layer <- ggplot2::ggplot_build(panel)$data[[1L]]
    expect_equal(layer$hjust, cells$text_hjust)
    expect_equal(layer$x, cells$column_position)
    headers <- rendered_table_headers(panel)
    first_row <- !duplicated(cells$column_key)
    expect_equal(rep_len(headers$hjust, sum(first_row)), cells$text_hjust[first_row])
    x_scale <- ggplot2::ggplot_build(panel)$layout$panel_params[[1L]]$x
    expect_equal(as.numeric(headers$x), x_scale$rescale(cells$column_position[first_row]))
  }
  single <- add_forest_table(plot, columns = columns, align = "left")
  expect_true(all(single[[1]]$data$text_hjust == 0))
  left <- single[[1]]$data$column_position
  mixed <- side[[1]]$data$column_position
  keys <- side[[1]]$data$column_key
  expect_true(all(left[keys == "term"] < mixed[keys == "term"]))
  expect_equal(left[keys == "estimate"], mixed[keys == "estimate"])
  expect_error(add_forest_table(plot, columns = columns, align = "middle"), "align")
  expect_error(add_split_table(
    plot, left_columns = columns[1:2], right_columns = columns[3], align = align[1:2]
  ), "align")
})

test_that("headers can keep the original layout while body cells follow align", {
  plot <- ggforestplot(data.frame(term = "Age", estimate = 2, conf.low = 1, conf.high = 3))
  for (adder in list(add_forest_table, add_split_table)) {
    expect_error(adder(align_headers = NA), "align_headers")
    args <- if (identical(adder, add_split_table)) {
      list(left_columns = "term", right_columns = "estimate")
    } else {
      list(columns = c("term", "estimate"))
    }
    default <- do.call(adder, c(list(plot), args))
    body_only <- do.call(adder, c(list(plot, align = c("right", "left"),
                                       align_headers = FALSE), args))
    panels <- if (identical(adder, add_split_table)) c(1L, 3L) else 1L
    for (i in panels) {
      header <- rendered_table_headers(body_only[[i]])
      original <- rendered_table_headers(default[[i]])
      expect_equal(header$x, original$x)
      expect_equal(header$hjust, original$hjust)
      cells <- body_only[[i]]$data
      expect_equal(cells$text_hjust, as.numeric(cells$column_key == "term"))
    }
  }
})
