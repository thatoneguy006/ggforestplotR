# Run from the ggforestplotR checkout. Uses the development table API (#56).
pkgload::load_all(".", quiet = TRUE)
source("pkgdown/assets/gallery/draw.R", encoding = "UTF-8")
source("pkgdown/assets/gallery/simplaafy.R", encoding = "UTF-8")

save_panel <- function(name, plot, width, height) {
  ggsave(file.path(gallery_dir, paste0(name, ".png")), plot, width = width,
         height = height, dpi = 150, bg = "white", device = ragg::agg_png)
}

save_panel("simplaafy", simplaafy_figure(), 10, 12)

arms <- c("stub", "tx", "control")
rates <- list("Event rate" = c("tx", "control"))
save_panel("recovery", gallery_plot(
  "recovery", arms, "result",
  c(stub = "Respiratory support\nat randomization", tx = "Dexamethasone",
    control = "Usual care", result = "Rate ratio (95% CI)"),
  c(0.5, 0.75, 1, 1.5, 2), c(5, 2.8, 2), stripes = TRUE, cap = 0,
  diamonds = "All patients", marker_sizes = c(2.4, 4.4, 2.0, 0),
  spanners = rates, units = "No. of events/total no. (%)",
  favors = c("Dexamethasone better", "Usual care better")
), 10, 2.7)
save_panel("crash", gallery_plot(
  "crash", arms, "result",
  c(stub = "", tx = "Tranexamic acid\n(n=4613)", control = "Placebo\n(n=4514)",
    result = "RR (95% CI)"),
  c(.75, .8, .85, .9, .95, 1, 1.1), c(5.5, 3, 2), diamonds = "Overall",
  cap = 0, marker_sizes = c(0, 2, 3.8, 0, 0, 3.3, 3.7, 0, 0),
  favors = c("Favours tranexamic acid", "")
), 10, 3.7)
save_panel("woman", gallery_plot(
  "woman", arms, "result",
  c(stub = "", tx = "Tranexamic\nacid group", control = "Placebo group†",
    result = "Risk ratio\n(95% CI)"),
  seq(.4, 1.6, .2), c(5.5, 4, 2), log_axis = FALSE, extra_ref = .81,
  diamonds = "All patients", fill = "black", cap = 0,
  marker_sizes = c(0, 2.1, 2.2, 2.5, 0, 0, 3.8, 2, 0, 0, 3, 2.9, 0, 0, 0),
  favors = c("Favours tranexamic acid", "Favours placebo")
), 10.8, 5.1)
save_panel("sprint", gallery_plot(
  "sprint", arms, c("result", "interaction"),
  c(stub = "Subgroup", tx = "Intensive", control = "Standard",
    result = "Hazard ratio (95% CI)", interaction = "P value"),
  c(.5, .75, 1, 1.2), c(6, 2, 3), stripes = TRUE, cap = 0,
  spanners = rates, units = "No. of participants/total no. (%)",
  marker_sizes = c(3.4,0,3,2.3,0,2.9,2.6,0,2.2,3.1,0,2,3.1,0,3,2.3,0,2.2,2.3,2.4)
), 10.8, 6.6)
save_panel("point", gallery_plot(
  "point", c("stub", "patients", "tx", "control"), c("result", "interaction"),
  c(stub = "Subgroup", patients = "No. of\npatients", tx = "Clopidogrel\nplus aspirin",
    control = "Aspirin", result = "Hazard ratio (95% CI)", interaction = "P value for\ninteraction"),
  c(.1, .5, 1, 2, 4), c(6, 3, 3.4), stripes = TRUE, ref_lty = 2,
  spanners = rates, units = "No. of patients with event (%)",
  favors = c("Clopidogrel plus aspirin better", "Aspirin better")
), 11, 11)
save_panel("aquamat", gallery_plot(
  "aquamat", arms, "result",
  c(stub = "", tx = "Artesunate", control = "Quinine", result = "OR (95% CI)"),
  c(.4, .5, .75, 1, 1.25), c(5.6, 3, 2), cap = 0,
  spanners = list("Artesunate" = "tx", "Quinine" = "control"),
  units = rep("Events/total (%)", 2), header_face = "bold",
  diamonds = c("Subtotal (I²=8.9%, p=0.33)", "Subtotal (I²=0.0%, p=0.52)",
               "Subtotal (I²=0.0%, p=0.99)"),
  favors = c("Favours artesunate", "Favours quinine")
), 10.7, 10)
save_panel("kidney", gallery_plot(
  "kidney", c(arms, "rate_tx", "rate_control"), c("result", "interaction", "difference", "p_diff"),
  c(stub = "", tx = "Dapagliflozin", control = "Placebo", rate_tx = "Dapagliflozin",
    rate_control = "Placebo", result = "Hazard ratio\n(95% CI)", interaction = "P value for\ninteraction",
    difference = "Absolute risk\ndifference (95% CI)", p_diff = "P value for\ninteraction"),
  c(.1, .5, 1, 2), c(6.3, 2.5, 5.1), ref_lty = 2, ci_sep = ", ",
  spanners = list("Participants" = c("tx", "control"), "Rates" = c("rate_tx", "rate_control")),
  units = c("No. of participants/total no.", "Events per 100 patient-years"),
  favors = c("Dapagliflozin better", "Placebo better")
), 14.2, 9)
save_panel("monarch", gallery_plot(
  "monarch", c("stub", "tx", "tx_rate", "control", "control_rate"), c("result", "interaction"),
  c(stub = "", tx = "n/Events", tx_rate = "4-year IDFS rate", control = "n/Events",
    control_rate = "4-year IDFS rate", result = "HR (95% CI)", interaction = "Interaction P value"),
  c(.5, 1, 2), c(7.5, 2.2, 3), shape = 18, colour = "#CB2638", ref_lty = 2,
  spanners = list("Abemaciclib + ET" = c("tx", "tx_rate"), "ET" = c("control", "control_rate")),
  digits = 3, ci_sep = ", ", header_face = "bold", limits = c(.3, 2.1)
), 12.9, 10.5)
save_panel("isaric", gallery_plot(
  "isaric", c("stub", "category"), c("result", "p_text"),
  c(stub = "", category = "", result = "Hazard ratio\n(95% CI)", p_text = "P value"),
  c(1, 2, 5, 10), c(3.6, 2.8, 2.8), colour = "#6F5AAB", shape = 18,
  ci_sep = " to ", cap = 0, limits = c(.65, 16)
), 9, 5.1)
save_panel("topcat", gallery_plot(
  "topcat", c("stub", "region", "hr", "interval", "p_text", "cases"), NULL,
  c(stub = "", region = "", hr = "HR", interval = "95% CI", p_text = "p", cases = "Cases"),
  c(.1, .25, .5, 1, 2, 5), c(6.2, 3.5), colour = "#528557",
  axis_label = "Hazard ratio", cap = 0
), 9, 2.2)

sources <- list.files(gallery_dir, pattern = "\\.(R|txt)$", full.names = TRUE)
zip::zipr(file.path(gallery_dir, "gallery-source.zip"), sources, mode = "mirror")
