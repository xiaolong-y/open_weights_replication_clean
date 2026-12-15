# Draw the three comparisons prepared by prepare_effects.R. Source the shared
# paper theme once before plotting. All scales and marks remain neutral in print.
local({
  minus <- function(x) sub("^-", "\u2212", as.character(x))
  signed <- function(x) minus(sprintf("%+.1f", x))
  one <- function(x) sprintf("%.1f", x)
  dot_theme <- paper_theme() +
    theme(axis.line.y = element_blank(), axis.ticks.y = element_blank(),
          axis.text.y = element_text(hjust = 1, margin = margin(r = 8)),
          panel.spacing.x = grid::unit(20, "pt"),
          plot.margin = margin(3, 10, 2, 3))
  zero <- geom_vline(xintercept = 0, colour = "grey48", linetype = "32",
                     linewidth = .28)

  # Three panels share the same observations and vertical positions. The
  # common origin labels belong to the left panel. Label the two worldwide
  # shares for 2026 directly. The companion retains every percentage.
  m <- effect_data$markets
  m$y <- c(16.3, 15.3, 14:5, 3.7, 2.7, 1.3)
  m$qty <- ifelse(m$volume < 1, sprintf("%.3f", m$volume), one(m$volume))
  row_axis <- function(show_names) {
    scale_y_continuous(breaks = if (show_names) m$y else NULL,
                       labels = if (show_names) m$label else NULL,
                       limits = c(.57, 17.05), expand = expansion(mult = 0))
  }
  clean <- paper_theme() +
    theme(axis.line.y = element_blank(), axis.ticks.y = element_blank(),
          axis.text.y = element_text(size = 10, margin = margin(r = 8)),
          axis.text.x = element_text(size = 9, margin = margin(t = 3.5)),
          plot.title = element_text(size = 10.7, hjust = .5, face = "plain",
                                    margin = margin(b = 4)),
          plot.margin = margin(0, 0, 0, 0),
          legend.position = "none")
  # Short rules distinguish the two totals and the residual group. Open
  # space separates the ten largest locations from the other named rows.
  rules <- geom_hline(yintercept = c(14.65, 2.0), colour = "grey78", linewidth = .23)
  quantity <- ggplot(m, aes(x = volume, y = y)) +
    rules +
    geom_point(shape = 18, size = 2, colour = "grey30") +
    geom_text(aes(x = volume * 10^ifelse(volume > 5, -.28, .28),
                  label = qty, hjust = as.numeric(volume > 5)),
              family = paper_font, size = 9.35 / .pt) +
    scale_x_log10(limits = c(.01, 1000), breaks = 10^(-1:2),
                  labels = c("0.1", "1", "10", "100"),
                  expand = expansion(mult = 0)) +
    row_axis(TRUE) + labs(x = NULL, y = NULL, title = "(a) Tokens (trillions)") + clean

  shapes <- c("Chinese open-weight models" = 16, "Closed US models" = 22)
  comparison <- function(cn, us, heading, leader) {
    p <- transform(m, cn = cn, us = us, shift = ifelse(abs(cn - us) < 5, .16, 0))
    focus <- subset(p, market == "World26")
    focus$value <- focus[[leader]]
    ggplot(p, aes(y = y)) +
      rules +
      geom_segment(aes(x = cn, xend = us, y = y + shift, yend = y - shift),
                   colour = "grey56", linewidth = .31) +
      geom_point(aes(x = cn, y = y + shift, shape = "Chinese open-weight models"),
                 size = 2.02, stroke = .4) +
      geom_point(aes(x = us, y = y - shift, shape = "Closed US models"),
                 fill = "white", size = 1.86, stroke = .46) +
      geom_text(data = focus, aes(x = value + 5, label = paste0(one(value), "%")),
                family = paper_font, size = 9.35 / .pt, hjust = 0) +
      coord_cartesian(xlim = c(0, 100), clip = "off") +
      scale_shape_manual(values = shapes, breaks = names(shapes)) +
      scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 25),
                         labels = function(v) paste0(v, "%"), expand = expansion(mult = 0)) +
      row_axis(FALSE) + labs(x = NULL, y = NULL, title = heading) + clean
  }
  traffic <- comparison(m$cnTok, m$usTok, "(b) Token share", "cn")
  spending <- comparison(m$cnCost, m$usCost, "(c) Spending share", "us")
  save_market_panels(quantity, traffic, spending, height = 4.10)

  # Figure 4. Match the order of contrasts within each outcome to the legend.
  # Plot the estimated difference between the two gaps on its own row.
  cfs <- effect_data$coefs
  cfs$panel <- factor(cfs$panel, levels = c("A.  At least five releases", "B.  At least two releases"),
                      labels = c("(a) Frequent publishers\n≥5 releases (30 firms)", "(b) Broader sample\n≥2 releases (56 firms)"))
  center <- c(weights = 10, unrestricted = 6, restricted = 2)
  shifts <- c(div_gap = 1, spec_gap = 0, interaction = -1)
  cfs$y <- center[cfs$outcome] + shifts[cfs$contrast]
  interval_plot <- ggplot(cfs, aes(y = y)) +
    facet_grid(cols = vars(panel)) +
    zero +
    geom_segment(aes(x = lower, xend = upper, yend = y),
                 linewidth = .36, colour = "grey25") +
    geom_point(aes(x = b, shape = contrast), size = 2.32, stroke = .48,
               fill = "white", colour = "black") +
    geom_hline(yintercept = c(4, 8), colour = "grey85", linewidth = .24) +
    # Align the exact estimates in a column, clear of the interval endpoints.
    geom_text(aes(x = 127, label = signed(b)), hjust = 1,
              size = 8.8/.pt, family = paper_font) +
    scale_shape_manual(values = c(div_gap = 22, spec_gap = 16, interaction = 18),
                       breaks = names(shifts),
                       labels = c("Diversified firms", "Frontier AI labs", "Difference between gaps")) +
    scale_y_continuous(breaks = unname(center), labels = c("Public weights", "Unrestricted",
                                                          "Restricted"),
                       expand = expansion(add = .55)) +
    scale_x_continuous(breaks = seq(-40, 80, 40), labels = minus,
                       limits = c(-50, 130), expand = expansion(mult = 0)) +
    labs(x = "Adjusted difference (percentage points)", y = NULL) + dot_theme
  save_figure(interval_plot, "decomp", 3.38)

  # Figure A2. Two estimates of change on identical samples within each row.
  # Counts refer to publishers and distinct publisher–date observations.
  z <- effect_data$timing
  z$y <- 5:1
  rule <- c(checked_date = "Checked dates, one year", date = "Original catalog dates",
            high = "Omit disputed locations", half = "180 days on either side",
            lag = "Omit first 90 days after")
  z$name <- rule[z$spec]
  endpoints <- rbind(transform(z, x = raw, adjustment = "raw"),
                     transform(z, x = fe, adjustment = "adjusted"))
  timing_plot <- ggplot(z) +
    zero +
    annotate("text", x = c(-80, -42.3, -31.5), y = 5.88,
             label = c("Sample or rule", "Firms", "Days"), hjust = c(0, .5, .5),
             size = 9.5/.pt, family = paper_font) +
    geom_text(aes(-80, y, label = name), hjust = 0, size = 9.5/.pt, family = paper_font) +
    geom_text(aes(-42.3, y, label = firms), size = 9.5/.pt, family = paper_font) +
    geom_text(aes(-31.5, y, label = days), size = 9.5/.pt, family = paper_font) +
    # Stop the arrow immediately before the adjusted dot. No point is displaced.
    geom_segment(aes(x = raw, xend = fe + 1.42, y = y, yend = y),
                 arrow = grid::arrow(angle = 22, length = grid::unit(4.4, "pt"), type = "closed"),
                 linewidth = .32, colour = "grey42") +
    geom_point(data = endpoints, aes(x, y, fill = adjustment), shape = 21,
               colour = "black", size = 1.98, stroke = .48) +
    scale_fill_manual(values = c(raw = "white", adjusted = "black"),
                      breaks = c("raw", "adjusted"), labels = c("Raw", "Quarter adjusted")) +
    geom_text(aes(raw + 1.9, y, label = signed(raw)), hjust = 0,
              size = 9.3/.pt, family = paper_font) +
    geom_label(aes(fe - 1.8, y, label = signed(fe)), hjust = 1, fill = "white",
               label.size = 0, label.padding = grid::unit(.35, "pt"), label.r = grid::unit(0, "pt"),
               size = 9.3/.pt, family = paper_font) +
    scale_x_continuous(breaks = seq(-20, 60, 10), labels = minus) +
    scale_y_continuous(breaks = NULL) +
    coord_cartesian(xlim = c(-20, 60), ylim = c(.37, 6.18), expand = FALSE, clip = "off") +
    labs(x = "Change in the open-weight share (percentage points)", y = NULL) +
    dot_theme + theme(plot.margin = margin(3, 20, 2, 186))
  save_figure(timing_plot, "timing", 2.56)
})
