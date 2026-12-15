# Check the data positions ggplot2 will draw, after scales and transformations.
# code/verify.py independently reconstructs the statistic inputs in Python.
check_marks <- function(plot, name) {
  d <- ggplot_build(plot)$data
  same <- function(x, y) {
    stopifnot(isTRUE(all.equal(as.numeric(x), as.numeric(y), tolerance = 1e-10)))
  }
  for (layer in d) {
    for (field in intersect(c("x","y","xend","yend","ymin","ymax"), names(layer))) {
      stopifnot(all(is.finite(layer[[field]])))
    }
  }
  switch(name,
    frontier = {
      x <- read.csv("outputs/figure1.csv")
      same(d[[1]]$x, as.Date(x$date))
      same(d[[1]]$y, x$eci)
      last <- subset(x, date == max(date))
      same(d[[4]]$ymin, last$eci_ci_low)
      same(d[[4]]$ymax, last$eci_ci_high)
      same(d[[5]]$y, last$eci)
      same(d[[7]]$xend, as.Date(c("2024-09-19", "2024-12-26", "2026-10-23")) + c(12, -2, -13))
      same(d[[7]]$yend, c(127.30, 131.66, 160.93) + c(-1, 1.3, 1))
      same(d[[8]]$x, as.Date("2026-10-23"))
      same(d[[8]]$y, 160.93)
      stopifnot(all(d[[9]]$label == existing_data$turning$label))
      same(d[[5]]$shape, c("US Open" = 17, "US Closed" = 15, "China Open" = 16)[last$g])
    },
    score_distribution = {
      x <- read.csv("outputs/figure1_models.csv")
      same(d[[1]]$x, x$eci)
      same(d[[1]]$y, x$row + x$offset)
      same(round(d[[1]]$y), x$row)
      same(gsub("[()]", "", d[[3]]$label), as.integer(table(factor(x$publisher, levels = unique(x$publisher)))))
      stopifnot(identical(d[[2]]$label, unique(x$publisher)))
    },
    market_volume = {
      x <- effect_data$markets
      same(d[[2]]$x, log10(x$volume))
      same(d[[3]]$x, d[[2]]$x + ifelse(x$volume > 5, -.28, .28))
      same(d[[3]]$label, ifelse(x$volume < 1, round(x$volume, 3), round(x$volume, 1)))
      same(d[[2]]$y, plot$data$y)
      stopifnot(nrow(x) == 15, identical(plot$data$label, x$label))
    },
    market_tokens = ,
    market_spending = {
      x <- effect_data$markets
      tok <- name == "market_tokens"
      same(d[[2]]$x, if (tok) x$cnTok else x$cnCost)
      same(d[[2]]$xend, if (tok) x$usTok else x$usCost)
      same(d[[3]]$x, d[[2]]$x)
      same(d[[4]]$x, d[[2]]$xend)
      world <- x[x$market == "World26", ]
      headline <- if (tok) world$cnTok else world$usCost
      same(d[[5]]$x, headline + 5)
      stopifnot(d[[5]]$label == sprintf("%.1f%%", headline))
      same(d[[3]]$y, d[[2]]$y)
      same(d[[4]]$y, d[[2]]$yend)
      same((d[[3]]$y + d[[4]]$y) / 2, plot$data$y)
      stopifnot(all(d[[3]]$shape == 16), all(d[[4]]$shape == 22),
                identical(plot$data$label, x$label))
    },

    rights = {
      x <- read.csv("outputs/figure2.csv")
      same(d[[1]]$x, aggregate(open ~ region + type, x, mean)$open)
      same(d[[1]]$xend, d[[1]]$x)
      stopifnot(all(d[[5]]$label == existing_data$means$label),
                all(d[[8]]$label == x$display), nrow(x) == 30)
      same(d[[3]]$x, x$open)
      same(d[[4]]$x, x$unrestricted)
      same(d[[3]]$y, d[[4]]$y)
      same(d[[3]]$y, d[[8]]$y)
      same(d[[3]]$PANEL, ifelse(x$region == "China", 1, 2))
      same(d[[9]]$label, x$count)
    },
    decomp = {
      x <- read.csv("outputs/plot_decomp.csv")
      same(d[[2]]$x, x$lower)
      same(d[[2]]$xend, x$upper)
      same(sort(unique(d[[4]]$yintercept)), c(4, 8))
      same(sub("−", "-", d[[5]]$label), round(x$b, 1))
      same(d[[3]]$x, x$b)
      same(d[[3]]$shape, c(div_gap = 22, spec_gap = 16, interaction = 18)[x$contrast])
      same(d[[3]]$PANEL, ifelse(x$firms == 30, 1, 2))
      stopifnot(all(d[[1]]$xintercept == 0))
    },
    sequence = {
      x <- read.csv("outputs/figure3.csv")
      stopifnot(all(d[[10]]$label == existing_data$papers$label),
                d[[1]]$xmin == 0, d[[1]]$fill == "#F5F5F5")
      same(d[[4]]$x, x$delta)
      same(d[[5]]$x, na.omit(x$event_delta))
      same(d[[5]]$y, d[[4]]$y[!is.na(x$event_delta)])
      stopifnot(all(d[[8]]$label == x$label), d[[3]]$x == 0,
                x$label[x$firm == "Alibaba"] == "Alibaba (Qwen)",
                x$label[x$firm == "01.AI"] == "01.AI (Yi)")
      source <- read.csv("data/releases_enriched.csv", stringsAsFactors = FALSE)
      source$firm[grepl("KE Holdings", source$firm)] <- "Beike"
      for (i in seq_len(nrow(x))) {
        observed <- subset(source, firm == x$firm[i] & open == 1)
        first <- min(observed$checked_date)
        family <- sub("^.*[(](.+)[)]$", "\\1", x$label[i])
        stopifnot(first == x$checked_date[i],
                  any(grepl(family, observed$Model[observed$checked_date == first], fixed = TRUE)))
      }
    },
    timing = {
      x <- effect_data$timing
      same(d[[4]]$label, x$firms)
      same(d[[5]]$label, x$days)
      same(d[[6]]$x, x$raw)
      same(d[[6]]$xend - 1.42, x$fe)
      stopifnot(all(d[[6]]$xend < d[[6]]$x))
      same(d[[7]]$x, c(x$raw, x$fe))
      stopifnot(d[[1]]$xintercept == 0, all(d[[7]]$fill == rep(c("white","black"), each = 5)))
    },
    price = {
      x <- read.csv("outputs/price_listings.csv")
      same(d[[2]]$alpha, ifelse(x$group == "China Open weights", 1, .75))
      stopifnot(grepl("0.33×", d[[3]]$label, fixed = TRUE))
      same(d[[2]]$x, x$eci)
      same(d[[2]]$y, log10(x$price))
      same(d[[2]]$shape, ifelse(x$group == "China Open weights", 16, 1))
    },
    stop("Add a mark check for ", name)
  )
  message("Plot positions agree with source data for ", name)
}
