# Use the three input files produced by prepare_existing.R.
local({
  # Figure 1. Compare three running maxima at the same calendar dates.
  paths <- read.csv("outputs/figure1.csv")
  paths$date <- as.Date(paths$date)
  months <- as.Date(c("2023-12-31", "2024-06-30", "2024-12-31", "2025-06-30",
                      "2025-12-31", "2026-06-30", "2026-12-11"))
  snapshots <- subset(paths, date %in% months[c(1, 3, 5)])
  last <- subset(paths, date == max(date))
  ink <- c("China Open" = "black", "US Closed" = "grey25", "US Open" = "grey42")
  patterns <- c("China Open" = "solid", "US Closed" = "62", "US Open" = "14")
  marks <- c("China Open" = 16, "US Closed" = 15, "US Open" = 17)
  names_at_end <- c("China Open" = "China, open", "US Closed" = "US, closed",
                    "US Open" = "US, open")
  # Separate the three endpoint intervals in the right margin to avoid hiding
  # the two nearly coincident estimates. No dates are moved in the time series.
  last$xbar <- last$date + c("China Open" = 46, "US Closed" = 46, "US Open" = 105)[last$g]
  last$ytext <- last$eci + c("China Open" = 2.6, "US Closed" = 0, "US Open" = -2.6)[last$g]
  last$label <- sprintf("%s  %.2f", names_at_end[last$g], last$eci)
  turning <- existing_data$turning
  turning$label_x <- turning$date + c(95, -132, -168)
  turning$label_y <- turning$eci + c(-13.5, 19, 13.1)
  p <- ggplot(paths, aes(x = date, y = eci, group = g, colour = g)) +
    geom_step(aes(linetype = g), direction = "hv", linewidth = .48, lineend = "round") +
    geom_point(data = snapshots, aes(shape = g), size = 2.07, colour = "white") +
    geom_point(data = snapshots, aes(shape = g), size = 1.55) +
    geom_errorbar(data = last, aes(x = xbar, ymin = eci_ci_low, ymax = eci_ci_high),
                  width = 15, linewidth = .3) +
    geom_point(data = last, aes(x = xbar, shape = g), size = 1.36) +
    geom_text(data = last, aes(x = date + 137, y = ytext, label = label),
              family = paper_font, size = 9.5 / .pt, hjust = 0, colour = "black") +
    geom_segment(data = turning,
                 aes(x = label_x, xend = date + c(12, -2, -13),
                     y = label_y + c(5.5, -5.5, -5.5), yend = eci + c(-1, 1.3, 1)),
                 inherit.aes = FALSE, colour = "grey39", linewidth = .24) +
    geom_point(data = tail(turning, 1), shape = 16, size = 1.55) +
    geom_text(data = turning, aes(x = label_x, y = label_y, label = label),
              inherit.aes = FALSE, family = paper_font, lineheight = 1,
              size = 9 / .pt, colour = "black") +
    scale_shape_manual(values = marks) +
    scale_colour_manual(values = ink) +
    scale_linetype_manual(values = patterns) +
    scale_x_date(breaks = months, labels = c("Dec 2023", "Jun 2024", "Dec 2024", "Jun 2025",
                                            "Dec 2025", "Jun 2026", "Dec 2026"),
                 expand = expansion(add = c(18, 0))) +
    scale_y_continuous(limits = c(98, 178), breaks = seq(100, 170, 10),
                       expand = expansion(mult = 0)) +
    coord_cartesian(xlim = range(months), clip = "off") +
    labs(x = NULL, y = "Highest Epoch Capabilities Index score") +
    paper_theme() +
    theme(legend.position = "none", plot.margin = margin(5, 125, 4, 4))
  # The lower plot uses a wider ECI range so it can show all versions.
  dots <- read.csv("outputs/figure1_models.csv")
  rows <- dots[!duplicated(dots$publisher), ]
  q <- ggplot(dots) +
    geom_point(aes(eci, row + offset), shape = 16, size = 1.06) +
    geom_text(data = rows, aes(x = 58, y = row, label = publisher), hjust = 1,
              family = paper_font, size = 9.5 / .pt) +
    geom_text(data = rows, aes(x = 62, y = row, label = paste0("(", n, ")")),
              family = paper_font, size = 9.5 / .pt) +
    annotate("segment", x = 65, xend = 165, y = .46, yend = .46, linewidth = .30) +
    scale_x_continuous(limits = c(37, 166), breaks = seq(70, 160, 10),
                       expand = expansion(mult = 0)) +
    scale_y_continuous(limits = c(.46, 7.64), breaks = NULL, expand = expansion(mult = 0)) +
    labs(x = "Epoch Capabilities Index score", y = NULL) +
    paper_theme() +
    theme(axis.line = element_blank(), axis.ticks.y = element_blank(),
          plot.margin = margin(2, 5, 1, 2))
  save_frontier_pair(p, q, 5.05)

  # Figure 3. Put the two countries on identical scales. Inside each panel,
  # sort publishers separately by business type and public-weight share.
  b <- read.csv("outputs/figure2.csv")
  panel <- function(x) factor(x, levels = c("China", "US"),
                              labels = c("(a) China", "(b) United States"))
  b$region <- panel(b$region)
  means <- existing_data$means
  means$region <- panel(means$region)
  means$group <- ifelse(means$type == "specialist", "Frontier AI labs", "Diversified firms")
  means$y <- ifelse(means$type == "specialist", 19.0, 9.1)
  b$y <- ave(seq_len(nrow(b)), b$region, b$type,
             FUN = function(rows) seq(8, 1, length.out = length(rows))) +
    9.9 * (b$type == "specialist")
  symbol <- c("All public weights" = 21, "Catalog-unrestricted weights" = 16)
  p <- ggplot(b, aes(y = y)) +
    geom_segment(data = means, aes(x = open, xend = open, y = y - .58, yend = y - 8.5),
                 colour = "grey60", linetype = "42", linewidth = .25) +
    geom_segment(aes(yend = y, x = unrestricted, xend = open),
                 colour = "grey42", linewidth = .38) +
    geom_point(aes(x = open, shape = "All public weights"), size = 2.7,
               stroke = .47, fill = "white") +
    geom_point(aes(x = unrestricted, shape = "Catalog-unrestricted weights"), size = 1.44) +
    geom_text(data = means, aes(x = open, label = label, hjust = open),
              family = paper_font, size = 9.3 / .pt) +
    geom_text(data = means, aes(x = -.23, label = group), hjust = 1,
              family = paper_font, size = 9.4 / .pt) +
    geom_text(data = means, aes(x = -.12, label = "n"), hjust = .5,
              family = paper_font, size = 9.4 / .pt) +
    geom_text(aes(x = -.23, label = display), hjust = 1,
              family = paper_font, size = 9.1 / .pt) +
    geom_text(aes(x = -.12, label = count), hjust = .5,
              family = paper_font, size = 9.1 / .pt) +
    annotate("segment", x = 0, xend = 1, y = .45, yend = .45, linewidth = .30) +
    facet_wrap(~ region, ncol = 2) +
    scale_shape_manual(values = symbol, breaks = names(symbol)) +
    guides(shape = guide_legend(override.aes = list(size = c(2.7, 1.44),
                                                    fill = "white", stroke = .47))) +
    scale_x_continuous(breaks = seq(0, 1, .25), labels = seq(0, 100, 25),
                       limits = c(-1.09, 1.055), expand = expansion(mult = 0)) +
    scale_y_continuous(breaks = NULL, limits = c(.45, 19.5), expand = expansion(mult = 0)) +
    labs(x = "Share of each publisher’s classified releases (percent)", y = NULL) +
    paper_theme() +
    theme(axis.line = element_blank(), axis.ticks.y = element_blank(),
          strip.text = element_text(margin = margin(t = 0, b = 6)),
          panel.spacing.x = grid::unit(12, "pt"), plot.margin = margin(3, 4, 2, 1))
  save_figure(p, "rights", 4.08)

  # Figure 5. Zero is the filing city's announcement, not the decision date.
  d <- read.csv("outputs/figure3.csv")
  d$y <- rev(seq_len(nrow(d))) + (4 - match(d$city, unique(d$city))) * 1.20
  d$amount <- sub("^-", "\u2212", sprintf("%+d", d$delta))
  header <- d[!duplicated(d$city), ]
  z <- as.Date(header$milestone)
  header$name <- sprintf("%s, %s %d, %s", header$city, month.name[as.integer(format(z, "%m"))],
                         as.integer(format(z, "%d")), format(z, "%Y"))
  marks <- existing_data$papers
  marks$y <- d$y[match(marks$firm, d$firm)]
  marks$side <- ifelse(marks$event_key == "glm", 1, -1)
  symbols <- c("First cataloged open release" = 16, "Release or public pledge before notice" = 23)
  p <- ggplot(d, aes(y = y)) +
    annotate("rect", xmin = 0, xmax = 167, ymin = .32, ymax = max(d$y) + .45,
             fill = "#F5F5F5", colour = NA) +
    geom_segment(aes(x = 0, xend = delta, yend = y), linewidth = .29, colour = "grey61") +
    annotate("segment", x = 0, xend = 0, y = .32, yend = max(d$y) + .45,
             linewidth = .29, linetype = "42", colour = "grey29") +
    geom_point(aes(x = delta, shape = "First cataloged open release"), size = 1.78) +
    geom_point(data = marks, aes(x = event_delta, shape = "Release or public pledge before notice"),
               size = 2.32, stroke = .48, fill = "white") +
    geom_text(aes(x = delta + 17 * sign(delta), hjust = as.numeric(delta < 0), label = amount),
              family = paper_font, size = 9.4 / .pt) +
    geom_text(data = header, aes(x = -1110, y = y + 1.04, label = name), hjust = 0,
              family = paper_font, size = 10 / .pt) +
    geom_text(aes(x = -1076, label = label), family = paper_font, size = 9.5 / .pt, hjust = 0) +
    annotate("text", x = 0, y = max(d$y) + 1.04, label = "Local notice", family = paper_font,
             size = 9.5 / .pt) +
    geom_label(data = marks, aes(x = event_delta + 19 * side, label = label,
                                 hjust = as.numeric(side < 0)),
               family = paper_font, size = 9 / .pt, label.size = NA,
               label.padding = grid::unit(1, "pt"), label.r = grid::unit(0, "pt")) +
    scale_shape_manual(values = symbols, breaks = names(symbols)) +
    guides(shape = guide_legend(override.aes = list(size = c(1.78, 2.32), fill = "white"))) +
    scale_x_continuous(breaks = seq(-800, 100, 100),
                       labels = function(x) sub("^-", "\u2212", as.character(x)),
                       expand = expansion(mult = 0)) +
    scale_y_continuous(breaks = NULL, expand = expansion(mult = 0)) +
    coord_cartesian(xlim = c(-837, 167), ylim = c(.32, max(d$y) + 1.70), clip = "off") +
    labs(x = "Days from the local reward notice", y = NULL) +
    paper_theme() +
    theme(axis.line.y = element_blank(), plot.margin = margin(2, 6, 2, 99))
  save_figure(p, "sequence", 4.38)
})
