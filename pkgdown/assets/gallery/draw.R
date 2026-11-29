# From the package checkout: source("pkgdown/assets/gallery/draw.R")
# Source render.R to regenerate the website illustrations.
library(ggforestplotR)
library(ggplot2)

gallery_dir <- "pkgdown/assets/gallery"

# Put the treatment names above a shared units row, using the x positions
# already measured by the table panel. Other labels stay on the lower row.
arm_headers <- function(plot, columns, groups, units, italic = TRUE, forest_title = NULL) {
  gt <- patchwork::patchworkGrob(plot)
  at <- function(name) match(paste0(name, "-1"), gt$layout$name)
  ax <- gt$grobs[[at("axis-t")]]$children$axis
  title <- Filter(function(x) inherits(x, "titleGrob"), ax$grobs)[[1]]
  ticks <- title$children[[1]]
  x <- as.numeric(ticks$x)
  gp <- function(face) grid::gpar(fontsize = ticks$gp$fontsize, fontface = face)
  arms <- unlist(groups, use.names = FALSE)
  top <- grid::textGrob(ticks$label[arms], x = x[arms], gp = gp("bold"))
  other <- setdiff(seq_along(columns), arms)
  bottom <- grid::grobTree(
    grid::textGrob(ticks$label[other], x = x[other],
                   hjust = rep_len(ticks$hjust, length(x))[other], gp = gp("bold")),
    grid::textGrob(units, x = vapply(groups, function(i) mean(x[i]), numeric(1)),
                   gp = gp(if (italic) "italic" else "plain"))
  )
  gt$grobs[[at("xlab-t")]] <- top
  gt$grobs[[at("axis-t")]] <- bottom
  row <- gt$layout$t[at("xlab-t")]
  gt$heights[row] <- grid::grobHeight(top) + grid::unit(4, "pt")
  if (!is.null(forest_title)) {
    forest <- gt$layout[gt$layout$name == "axis-t-2", ]
    gt <- gtable::gtable_add_grob(gt, grid::textGrob(forest_title, gp = gp("bold")),
                                  t = forest$t, l = forest$l, clip = "off")
  }
  patchwork::wrap_elements(full = gt)
}

gallery_plot <- function(id, left, right, headings, ticks, widths,
                         log_axis = TRUE, colour = "black", shape = 15,
                         stripes = FALSE, ref_lty = 1, diamonds = NULL,
                         fill = "white", favors = NULL, units = NULL,
                         spanners = NULL, axis_label = NULL, extra_ref = NULL,
                         digits = 2, marker_sizes = NULL, ci_sep = "–",
                         header_face = "plain", cap = 0.15, limits = range(ticks)) {
  d <- read.delim(file.path(gallery_dir, paste0(id, ".txt")), sep = "|",
                  colClasses = "character", check.names = FALSE,
                  fileEncoding = "UTF-8", quote = "", na.strings = NULL)
  d$stub <- d$label
  d$id <- sprintf("row-%02d", seq_len(nrow(d)))
  d$conf.low <- as.numeric(d$low)
  d$conf.high <- as.numeric(d$high)
  d$estimate <- as.numeric(d$estimate)
  d$type <- ifelse(is.na(d$estimate), "header", "estimate")
  valid <- !is.na(d$estimate)
  d$result <- ""
  d$result[valid] <- sprintf(paste0("%.", digits, "f (%.", digits, "f", ci_sep,
                                    "%.", digits, "f)"),
                             d$estimate[valid], d$conf.low[valid], d$conf.high[valid])
  if (id == "isaric") {
    # The reference age group is a point with no printed confidence limits.
    d$result[1] <- ""
    d$conf.low[1] <- d$conf.high[1] <- d$estimate[1]
  }
  if (id == "topcat") {
    d$hr <- sprintf("%.2f", d$estimate)
    d$interval <- paste(d$low, d$high, sep = "   ")
  }
  summary <- d$label %in% diamonds | startsWith(d$label, "Subtotal")
  d$type[summary] <- "summary"
  d$marker <- if (is.null(marker_sizes)) rep(2.2, nrow(d)) else marker_sizes
  if (id == "aquamat") {
    totals <- function(x) as.numeric(sub(".*?/(\\d+).*", "\\1", x, perl = TRUE))
    n <- totals(d$tx) + totals(d$control)
    d$marker <- 4 * sqrt(n / max(n, na.rm = TRUE))
  }
  d$marker[summary] <- 0
  d$series <- id
  p <- ggforestplot(d, term = "id", row_type = "type", group = "series",
                    point_shape = shape, point_size = "marker", ref_line = 1,
                    ref_linetype = ref_lty, ref_colour = "grey40",
                    ci_limits = limits, staple_width = cap, linewidth = 0.45,
                    striped_rows = stripes, stripe_fill = "#f2f3f3")
  if (stripes && log_axis) {
    i <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomRect"), logical(1)))
    p$layers[[i]]$data$xmin <- limits[1]
    p$layers[[i]]$data$xmax <- limits[2]
  }
  scale_x <- if (log_axis) scale_x_log10 else scale_x_continuous
  p <- p + scale_x(breaks = ticks, limits = limits, labels = as.character(ticks),
                   expand = expansion(0)) +
    scale_size_identity() + scale_colour_manual(values = colour, guide = "none") +
    forest_theme(base_size = 10, text_size = 3.2, row_header_fontface = header_face) +
    labs(x = axis_label) + theme(panel.grid = element_blank(), panel.border = element_blank(),
                                 legend.position = "none")
  if (id %in% c("monarch", "topcat")) {
    for (i in seq_along(p$layers)) {
      if (inherits(p$layers[[i]]$geom, "GeomErrorbar")) {
        p$layers[[i]]$aes_params$colour <- "black"
      }
    }
  }
  if (!is.null(extra_ref)) {
    p <- p + geom_vline(xintercept = extra_ref, linetype = 3, colour = "grey55")
  }
  if (any(summary)) {
    vertices <- lapply(which(summary), function(i) {
      y <- nrow(d) + 1L - i
      data.frame(id = i, x = c(d$conf.low[i], d$estimate[i], d$conf.high[i], d$estimate[i]),
                 y = y + c(0, 0.29, 0, -0.29))
    })
    p <- p + geom_polygon(data = do.call(rbind, vertices), aes(x, y, group = id),
                          inherit.aes = FALSE, fill = fill, colour = colour, linewidth = 0.45)
  }
  aligns <- ifelse(c(left, right) == "stub", "left", "center")
  if (is.null(right)) {
    out <- p + add_forest_table(columns = left, column_labels = headings,
                                align = aligns, table_width = widths[1], plot_width = widths[2])
    out[[2]] <- out[[2]] + theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
  } else {
    out <- p + add_split_table(left_columns = left, right_columns = right, align = aligns,
                               column_labels = headings, tab_spanner = spanners,
                               left_width = widths[1], plot_width = widths[2], right_width = widths[3])
  }
  if (!is.null(favors)) {
    out <- out + add_favors(left = favors[1], right = favors[2], text_size = 2.6,
                            footer_height = 0.36)
    if (!nzchar(favors[2])) {
      footer <- out[[5L]]
      footer$layers[[1]]$data <- footer$layers[[1]]$data[1, , drop = FALSE]
      out[[5L]] <- footer
    }
  }
  if (!is.null(units)) {
    out <- arm_headers(out, left, lapply(unname(spanners), match, table = left), units)
  }
  out
}
