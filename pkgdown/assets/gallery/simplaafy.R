# Source: Reddy et al., JAMA, doi:10.1001/jama.2026.21361, Supplement 3,
# eFigure 3 (PDF page 16). The endpoint is the 6-month primary composite.

library(ggplot2)

# Each event count uses the subgroup denominator printed in the figure.
# Relative risks, confidence bounds and interaction tests are transcribed.
results <- read.table(header = TRUE, sep = "|", text = "
section|level|d|dn|n|nn|a|an|rr_n|lo_n|hi_n|rr_a|lo_a|hi_a|p_n|p_a
Age|<75 years|7|229|13|238|8|216|1.79|0.73|4.40|1.21|0.45|3.28|0.03|0.03
Age|≥75 years|34|367|18|365|12|382|0.53|0.31|0.93|0.34|0.18|0.64|NA|NA
Sex|Male|20|352|19|341|13|333|0.98|0.53|1.80|0.69|0.35|1.36|0.20|0.15
Sex|Female|21|244|12|262|7|265|0.53|0.27|1.06|0.31|0.13|0.71|NA|NA
CHA₂DS₂-VASc|Score 2–3|6|207|4|187|5|200|0.74|0.21|2.57|0.86|0.27|2.78|0.57|NA
CHA₂DS₂-VASc|Score 4–5|21|284|21|324|11|312|0.88|0.49|1.57|0.48|0.23|0.97|NA|NA
CHA₂DS₂-VASc|Score ≥6|14|103|6|92|4|85|0.48|0.19|1.20|0.35|0.12|1.01|NA|NA
HAS-BLED|Score 0|0|8|0|8|0|3|NA|NA|NA|NA|NA|NA|0.38|0.58
HAS-BLED|Score 1–2|18|271|9|281|7|287|0.48|0.22|1.05|0.37|0.16|0.87|NA|NA
HAS-BLED|Score ≥3|23|317|22|313|13|308|0.97|0.55|1.70|0.58|0.30|1.13|NA|NA
Race/ethnicity|Caucasian|34|499|28|515|19|500|0.80|0.49|1.30|0.56|0.32|0.96|0.62|0.85
Race/ethnicity|Black|1|18|2|19|0|17|1.89|0.19|19.13|NA|NA|NA|NA|NA
Race/ethnicity|Hispanic|0|13|0|16|0|21|NA|NA|NA|NA|NA|NA|NA|NA
Race/ethnicity|Multiracial|6|66|1|53|1|60|0.21|0.03|1.67|0.18|0.02|1.48|NA|NA
", stringsAsFactors = FALSE)

rate <- function(events, total) {
  sprintf("%.1f%% (%d/%d)", 100 * events / total, events, total)
}

make_panel <- function(arm, arm_label, colour) {
  data <- data.frame(
    term = paste(results$section, results$level),
    label = paste0("    ", results$level),
    section = results$section,
    estimate = results[[paste0("rr_", arm)]],
    conf.low = results[[paste0("lo_", arm)]],
    conf.high = results[[paste0("hi_", arm)]],
    dapt = rate(results$d, results$dn),
    active = rate(results[[arm]], results[[paste0(arm, "n")]]),
    interaction = formatC(results[[paste0("p_", arm)]], format = "f", digits = 2)
  )
  data$interaction[is.na(results[[paste0("p_", arm)]])] <- ""
  # Use a text-only row when the source gives no risk estimate.
  data$type <- ifelse(is.na(data$estimate), "reference", "estimate")
  headers <- data[!duplicated(data$section), ]
  headers$term <- headers$label <- headers$section
  if (arm == "a") headers$label[3] <- paste0(headers$label[3], "*")
  headers[c("estimate", "conf.low", "conf.high")] <- NA_real_
  headers[c("dapt", "active", "interaction")] <- ""
  headers$type <- "header"
  rows <- do.call(rbind, lapply(headers$section, function(key) {
    rbind(headers[headers$section == key, ], data[data$section == key, ])
  }))
  rows$series <- arm_label
  p <- ggforestplot(
    rows, label = "label", group = "series", row_type = "type",
    ref_line = 1, ref_colour = "grey45", ref_linetype = "dashed",
    striped_rows = TRUE, stripe_fill = "grey95", point_size = 2.4,
    linewidth = 0.55, staple_width = 0
  )
  # The forest stripe layer normally spans -Inf to Inf. Give the logarithmic
  # axis finite, positive bounds while the adjacent tables keep their own scale.
  stripe <- which(vapply(p$layers, function(x) inherits(x$geom, "GeomRect"), logical(1)))
  p$layers[[stripe]]$data$xmin <- 0.01
  p$layers[[stripe]]$data$xmax <- 100
  p <- p +
    scale_colour_manual(values = colour, guide = "none") +
    scale_x_log10(limits = c(0.01, 100), breaks = c(0.01, 1, 100),
                  labels = c("0.01", "1", "100"), expand = expansion(mult = 0)) +
    forest_theme(base_size = 10, row_header_fontface = "plain") +
    labs(x = NULL) +
    theme(legend.position = "none", panel.grid = element_blank())

  out <- p + add_split_table(
    left_columns = c("term", "dapt", "active"),
    right_columns = c("estimate", "interaction"),
    column_labels = c(term = "Subgroup", dapt = "DAPT\n(N = 624)",
                      active = arm_label, estimate = "",
                      interaction = "Interaction\nP value"),
    tab_spanner = list("Event rate, % (n/N)" = c("dapt", "active")),
    align = c("left", "center", "center", "center", "center"),
    estimate_fmt = "{estimate} [{conf.low}, {conf.high}]",
    reference_text = "-", left_width = 4.7, plot_width = 2.1, right_width = 3.5
  ) + add_favors(
    left = if (arm == "n") "Favors NOAC" else "Favors aspirin",
    right = "Favors DAPT", text_size = 2.6
  )
  arm_headers(out, c("term", "dapt", "active"), list(2:3), "Binary event rate % (n/N)",
              forest_title = "Relative risk (95% CI)")
}

simplaafy_figure <- function() {
  patchwork::wrap_plots(
    list(make_panel("n", "Reduced-dose NOAC\n(N=620)", "#243E68"),
         make_panel("a", "Aspirin\n(N=613)", "#365D24")), ncol = 1
  ) + patchwork::plot_annotation(caption = paste(
    "* The CHA₂DS₂-VASc interaction test in the aspirin comparison",
    "could not be estimated reliably because of sparse events."
  ), theme = theme(plot.caption = element_text(hjust = 0)))
}
