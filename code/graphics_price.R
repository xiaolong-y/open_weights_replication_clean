# Appendix Figure A1. Compare quoted prices per million tokens at similar
# capability scores. Each model keeps its exact coordinates from prepare_price.R.
local({
  listings <- read.csv("outputs/price_listings.csv", stringsAsFactors = FALSE)
  groups <- c("China Open weights" = "China, open weights (30)",
              "United States of America Closed weights" = "US, closed weights (61)")
  symbols <- c("China Open weights" = 16, "United States of America Closed weights" = 1)
  ink <- c("China Open weights" = "black", "United States of America Closed weights" = "grey15")
  stopifnot(identical(as.integer(table(factor(listings$group, levels = names(groups)))), c(30L, 61L)))

  # Label selected listings without moving any observed point.
  labels <- data.frame(
    Model = c("Kimi K3.1 Pro", "Claude Fable 5.2", "DeepSeek V4.1 Flash 1017", "Muse Spark 1.2"),
    tx = c(162.8, 174, 160.5, 149.0), ty = c(.81, 37, .135, 2.75), align = c(0, 1, 0, 1),
    lx = c(162.5, 172.8, 160.2, 149.3), ly = c(.88, 28, .13, 2.61)
  )
  labels <- rbind(labels, data.frame(Model="Qwen4-35B-A3B", tx=149, ty=.051, align=1, lx=149.3, ly=.051))
  tags <- merge(labels, listings, by = "Model")
  stopifnot(nrow(tags) == nrow(labels))
  # Two Muse versions share a quote and differ by just 0.09 ECI point.
  # Name them together while leaving both plotted at their real coordinates.
  muse <- subset(listings, Model %in% c("Muse Spark 1.1", "Muse Spark 1.2"))
  stopifnot(nrow(muse) == 2, all(muse$price == 1.85), diff(range(muse$eci)) < .1)
  tags$Model[tags$Model == "Muse Spark 1.2"] <- "Muse Spark 1.1 and 1.2"
  # Leave a hairline gap between each leader and its circle.
  tags$start_x <- tags$eci + .13 * (tags$lx - tags$eci)
  tags$start_y <- tags$price * (tags$ly / tags$price)^.13

  comparison <- subset(read.csv("outputs/price_summary.csv"), sample == "plotted")
  price_label <- sprintf("Median price ratio in %d pairs   %.2f×", comparison$pairs, comparison$median_ratio)

  p <- ggplot(listings, aes(x = eci, y = price)) +
    geom_segment(data = tags, aes(x = start_x, y = start_y, xend = lx, yend = ly),
                 linewidth = .24, colour = "grey45") +
    geom_point(aes(shape = group, colour = group, alpha = group), size = 1.03, stroke = .30) +
    scale_alpha_manual(values = setNames(c(1, .75), names(groups)), guide = "none") +
    annotate("text", x = 123.2, y = 51, label = price_label, hjust = 0, size = 9.8 / .pt,
             family = paper_font) +
    geom_text(data = tags, aes(x = tx, y = ty, label = Model, hjust = align),
              family = paper_font, size = 9.5 / .pt, colour = "black") +
    scale_shape_manual(values = symbols, breaks = names(groups), labels = groups) +
    scale_colour_manual(values = ink, breaks = names(groups), labels = groups) +
    guides(shape = guide_legend(override.aes = list(size = 1.50, stroke = .42))) +
    scale_x_continuous(limits = c(122, 174.5), breaks = seq(125, 170, 5), expand = c(0, 0)) +
    scale_y_log10(limits = c(.034, 72), breaks = c(.05, .1, .25, .5, 1, 2, 5, 10, 25, 50),
                  labels = c("0.05", "0.10", "0.25", "0.50", "1", "2", "5", "10", "25", "50"),
                  expand = c(0, 0)) +
    labs(x = "Epoch Capabilities Index", y = "US$ per million tokens (log scale)") +
    paper_theme() + theme(plot.margin = margin(4, 7, 3, 6))
  save_figure(p, "price", height = 3.10)
})
