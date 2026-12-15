# The figure width equals 0.955 times the 6.5-inch text width.
library(ggplot2)
paper_font <- "Times New Roman"
paper_width <- 6.2075

paper_theme <- function() {
  theme_classic(base_size = 10.5, base_family = paper_font) +
    theme(
      text = element_text(family = paper_font, face = "plain", colour = "black"),
      axis.text = element_text(size = 9.5, colour = "black"),
      axis.title = element_text(size = 10.5, colour = "black"),
      axis.title.y = element_text(margin = margin(r = 5)),
      axis.title.x = element_text(margin = margin(t = 5)),
      axis.line = element_line(colour = "black", linewidth = .30),
      axis.ticks = element_line(colour = "black", linewidth = .30),
      axis.ticks.length = grid::unit(2.4, "pt"),
      panel.grid = element_blank(),
      panel.border = element_blank(),
      panel.background = element_rect(fill = "white", colour = NA),
      plot.background = element_rect(fill = "white", colour = NA),
      strip.background = element_blank(),
      strip.text = element_text(hjust = .5, colour = "black", size = 10.5,
                                margin = margin(t = 0, b = 5)),
      legend.position = "bottom", legend.justification = "center",
      legend.title = element_blank(),
      legend.key = element_blank(),
      legend.background = element_blank(),
      legend.text = element_text(colour = "black", size = 9.5, margin = margin(l = 1, r = 6)),
      legend.margin = margin(0, 0, 0, 0),
      legend.box.spacing = grid::unit(3, "pt"),
      legend.key.height = grid::unit(12, "pt"),
      plot.margin = margin(3, 6, 3, 3)
    )
}

save_figure <- function(plot, name, height) {
  stopifnot(capabilities("cairo"))
  check_marks(plot, name)
  ggsave(filename = file.path("figures", paste0(name, ".pdf")), plot = plot,
         width = paper_width, height = height, units = "in",
         device = cairo_pdf, family = paper_font, bg = "white")
}

# Keep the steps and the full distribution in the same editable vector PDF.
save_frontier_pair <- function(top, bottom, height) {
  stopifnot(capabilities("cairo"))
  check_marks(top, "frontier")
  check_marks(bottom, "score_distribution")
  heading <- function(label) grid::textGrob(label, gp = grid::gpar(
    fontsize = 10.5, fontfamily = paper_font, fontface = "plain"))
  panel <- gtable::gtable(widths = grid::unit(1, "null"),
                          heights = grid::unit(c(13, 206, 15, 129), "null"))
  # Construct the ggplot grobs on a font-aware device rather than pdf().
  tmp <- tempfile(fileext = ".pdf")
  on.exit(unlink(tmp), add = TRUE)
  grDevices::cairo_pdf(tmp, width = paper_width,
                       height = height, family = paper_font)
  grobs <- tryCatch(list(heading("(a) Highest score to date by origin and weight access"),
                ggplotGrob(top), heading("(b) Scores of all indexed Chinese open models"),
                ggplotGrob(bottom)), finally = grDevices::dev.off())

  panel <- gtable::gtable_add_grob(panel, grobs, t = 1:4, l = 1)
  ggsave("figures/frontier.pdf", plot = panel, width = paper_width, height = height,
         units = "in", device = cairo_pdf, family = paper_font, bg = "white")
}

# Align three ggplots at their panel boundaries, allowing for one label column.
save_market_panels <- function(a, b, cplot, height) {
  check_marks(a, "market_volume")
  check_marks(b, "market_tokens")
  check_marks(cplot, "market_spending")
  unit <- grid::unit
  tmp <- tempfile(fileext = ".pdf")
  on.exit(unlink(tmp), add = TRUE)
  grDevices::cairo_pdf(tmp, width = paper_width, height = height, family = paper_font)
  panel <- tryCatch({
    key <- ggplotGrob(b + theme(legend.position = "bottom"))
    key <- key$grobs[[which(key$layout$name == "guide-box-bottom")]]
    plots <- lapply(list(a, b, cplot), ggplotGrob)
    common <- do.call(grid::unit.pmax, lapply(plots, function(g) g$heights))
    for (i in 1:3) plots[[i]]$heights <- common
    extra <- grid::convertWidth(sum(plots[[1]]$widths) - sum(plots[[2]]$widths),
                                "pt", valueOnly = TRUE)
    pad <- 22
    width <- (paper_width * 72.27 - extra - 2 * pad - 18) / 3
    layout <- gtable::gtable(
      widths = unit(c(4, width + extra, pad, width, pad, width, 14), "pt"),
      heights = grid::unit.c(unit(3, "pt"), unit(1, "null"), unit(5, "pt"),
                             unit(15, "pt"), unit(1, "pt")))
    layout <- gtable::gtable_add_grob(layout, plots, t = 2, l = c(2, 4, 6), clip = "off")
    gtable::gtable_add_grob(layout, key, t = 4, l = 4, r = 6, clip = "off")
  }, finally = grDevices::dev.off())
  ggsave("figures/market.pdf", plot = panel, width = paper_width, height = height,
         units = "in", device = cairo_pdf, family = paper_font, bg = "white")
}
