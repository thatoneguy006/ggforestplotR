# Run from the ggforestplotR checkout.
pkgload::load_all(".", quiet = TRUE)
source("pkgdown/assets/gallery/draw.R", encoding = "UTF-8")
source("pkgdown/assets/gallery/simplaafy.R", encoding = "UTF-8")
ggsave("paper/simplaafy/forest-table.png", simplaafy_figure(),
       width = 10, height = 12, dpi = 150, bg = "white", device = ragg::agg_png)
