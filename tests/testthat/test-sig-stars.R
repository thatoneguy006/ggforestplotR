test_that("significance stars use strict cutoffs on raw p-values", {
  p <- c(0, 0.00099, 0.001, 0.00999, 0.01, 0.04999, 0.05, 1, NA)
  expect_identical(
    forest_significance_stars(p),
    c("***", "***", "**", "**", "*", "*", "", "", "")
  )
  expect_error(add_forest_table(sig_stars = NA), "sig_stars")
  expect_error(add_split_table(sig_stars = 1), "sig_stars")
})

test_that("plot and table stars can be toggled independently for grouped rows", {
  raw <- data.frame(
    term = "Age", model = c("A", "B"), estimate = c(1, 2),
    conf.low = c(0, 1), conf.high = c(2, 3), p = c(0.00999, NA)
  )
  plain <- ggforestplot(raw, group = "model", p.value = "p")
  starred <- ggforestplot(raw, group = "model", p.value = "p", sig_stars = TRUE)
  built <- ggplot2::ggplot_build(starred)
  layer_data <- function(geom) {
    idx <- which(vapply(starred$layers, function(layer) {
      inherits(layer$geom, geom)
    }, logical(1)))
    built$data[[idx]]
  }
  points <- layer_data("GeomPoint")
  stars <- layer_data("GeomText")
  expect_equal(stars$y, points$y)
  expect_equal(stars$x, points$x)
  expect_identical(stars$label, c("**", ""))
  expect_length(plain$layers, length(starred$layers) - 1L)

  labels <- function(plot) {
    unlist(lapply(ggplot2::ggplot_build(plot)$data, "[[", "label"))
  }
  plain_table <- starred + add_forest_table(position = "left")
  expect_false(any(grepl("[*]", labels(plain_table[[1]]))))
  side <- plain + add_forest_table(position = "left", sig_stars = TRUE)
  split <- add_split_table(plain, sig_stars = TRUE)
  for (panel in list(side[[1]], split[[3]])) {
    expect_true(any(grepl("1.00**", labels(panel), fixed = TRUE)))
  }
})

test_that("an overall subgroup test does not mark individual level estimates", {
  raw <- data.frame(
    term = c("A", "B"), subgroup = "Treatment", estimate = c(1, 2),
    conf.low = c(0, 1), conf.high = c(2, 3), p = 0.001
  )
  plot <- ggforestplot(
    raw, subgroup = "subgroup", p.value = "p", p_method = "overall",
    sig_stars = TRUE
  )
  table <- plot + add_forest_table(position = "left", sig_stars = TRUE)
  for (panel in list(plot, table[[1]])) {
    labels <- unlist(lapply(ggplot2::ggplot_build(panel)$data, "[[", "label"))
    expect_false(any(grepl("[*]", labels)))
  }
})
