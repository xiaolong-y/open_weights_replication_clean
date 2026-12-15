# Build the observation-level inputs to Figures 1, 3 and 5.
# The file numbers 1, 2 and 3 predate the insertion of the three new figures.
existing_data <- local({
  # Each series is a record to date, including the initial stock of models.
  f <- read.csv("outputs/frontiers.csv", check.names = FALSE)
  f$date <- as.Date(f$date)
  snapshots <- as.Date(c("2023-12-31", "2024-12-31", "2025-12-31", "2026-12-11"))
  series <- do.call(rbind, lapply(split(f, f$g), function(s) {
    s <- s[order(s$date), ]
    dates <- sort(unique(c(snapshots, s$date[s$date > min(snapshots) & s$date <= max(snapshots)])))
    i <- findInterval(dates, s$date)
    stopifnot(all(i > 0))
    data.frame(date = dates, eci = s$eci[i], g = s$g[i], source_date = s$date[i],
               model = s$Model[i], eci_ci_low = s$eci_ci_low[i], eci_ci_high = s$eci_ci_high[i])
  }))
  series$x <- as.numeric(series$date - snapshots[1])
  stopifnot(sum(series$date %in% snapshots) == 12)
  # Label three Chinese records on the dates used by the capabilities index.
  turning <- subset(series, date == source_date & g == "China Open" &
                      model %in% c("Qwen2.5-72B", "DeepSeek-V3", "Kimi K3.1 Pro"))
  stopifnot(identical(turning$model, c("Qwen2.5-72B", "DeepSeek-V3", "Kimi K3.1 Pro")),
            all(turning$date == as.Date(c("2024-09-19", "2024-12-26", "2026-10-23"))))
  turning$label <- paste0(turning$model, "\n",
                          month.abb[as.integer(format(turning$date, "%m"))],
                          " ", format(turning$date, "%Y"))
  write.csv(series, "outputs/figure1.csv", row.names = FALSE, na = "")

  # Figure 1b. Give every scored open Chinese version one dot. Include
  # DeepSeek's joint models with Peking University in the DeepSeek row.
  scored <- read.csv("outputs/eci_checked.csv", check.names = FALSE)
  cn <- scored[which(scored[["Country (of organization)"]] == "China" &
                      scored[["Accessibility group"]] == "Open weights" &
                      scored$date <= "2026-12-11"), c("Model", "date", "Organization", "eci")]
  publisher <- c(Alibaba = "Alibaba (Qwen)", DeepSeek = "DeepSeek",
                 "DeepSeek,Peking University" = "DeepSeek", Moonshot = "Moonshot (Kimi)",
                 "Z.ai (Zhipu AI)" = "Zhipu (GLM)", Baichuan = "Baichuan",
                 MiniMax = "MiniMax", "01.AI" = "01.AI (Yi)")
  cn$publisher <- unname(publisher[cn$Organization])
  stopifnot(!anyNA(cn), !anyDuplicated(cn$Model), nrow(cn) == 57,
            "Qwen4-35B-A3B" %in% cn$Model, sum(cn$publisher == "DeepSeek") == 16)
  counts <- sort(table(cn$publisher), decreasing = TRUE)
  cn$row <- match(cn$publisher, rev(names(counts)))
  cn$n <- as.integer(counts[cn$publisher])
  cn <- cn[order(-cn$row, cn$eci, cn$Model), ]
  # Keep every x coordinate fixed. Use the nearest free vertical position for
  # marks that would touch. Center each group of neighboring dots on its row.
  cn$offset <- 0
  for (j in split(seq_len(nrow(cn)), cumsum(c(TRUE, diff(cn$row) != 0 |
                                                    diff(cn$eci) >= 1.13)))) {
    lane <- numeric(length(j))
    for (k in seq_along(j)) {
      prev <- seq_len(k - 1L)
      near <- prev[cn$eci[j[k]] - cn$eci[j[prev]] < 1.13]
      lane[k] <- min(setdiff(seq_along(j), lane[near]))
    }
    cn$offset[j] <- .316 * (lane - mean(range(lane)))
  }
  stopifnot(max(abs(cn$offset)) < .4)
  write.csv(cn, "outputs/figure1_models.csv", row.names = FALSE)
  # Figure 3. All frequent publishers. Both symbols divide by all classified
  # releases. Unknown license tags remain separately counted and never enter
  # the numerator of either the restricted or the unrestricted tag count.
  a <- subset(read.csv("data/analysis_keys.csv"), count >= 5)
  a$unknown <- as.integer(is.na(a$unrestricted))
  a$tagged <- as.integer(a$unrestricted %in% 1)
  stopifnot(all(a$open >= a$unknown + a$tagged))
  b <- aggregate(cbind(open, tagged, unknown) ~ region + type + firm + count, a, sum)
  stopifnot(nrow(b) == 30, sum(b$count) == nrow(a),
            setequal(b$firm[b$unknown > 0], c("Alibaba", "Ant", "Nvidia")),
            sum(b$unknown) == 3)
  b$open <- b$open / b$count
  b$unrestricted <- b$tagged / b$count
  b <- b[order(b$region, b$type != "specialist", -b$open, -b$unrestricted, b$firm), ]
  # Families in parentheses are examples. Verify each against the catalog
  # without restricting the publisher's portfolio to that model family.
  family <- c("01.AI" = "Yi", Alibaba = "Qwen", Moonshot = "Kimi",
              Zhipu = "GLM", Baidu = "ERNIE", Tencent = "Hunyuan",
              Xiaomi = "MiMo", ByteDance = "Doubao", Google = "Gemma",
              Meta = "Llama", Microsoft = "Phi", Anthropic = "Claude",
              OpenAI = "GPT", xAI = "Grok")
  models <- merge(a, read.csv("data/frame_20261212.csv")[c("row_id", "Model")], by = "row_id")
  for (publisher in names(family)) {
    stopifnot(any(grepl(family[publisher], models$Model[models$firm == publisher],
                       ignore.case = TRUE, fixed = FALSE)))
  }
  b$display <- ifelse(b$firm %in% names(family),
                      sprintf("%s (%s)", b$firm, family[b$firm]), b$firm)
  b$display[grepl("KE Holdings", b$firm)] <- "Beike"
  # Group means give every publisher the same weight.
  means <- aggregate(open ~ region + type, b, mean)
  means$label <- sprintf("Mean: %.1f%%", 100 * means$open)
  stopifnot(identical(means$label, c("Mean: 72.9%", "Mean: 71.4%",
                                    "Mean: 79.2%", "Mean: 18.8%")))
  write.csv(b, "outputs/figure2.csv", row.names = FALSE)

  # The diamonds are supplementary evidence. They never replace release dates.
  a <- read.csv("outputs/sequence.csv", check.names = FALSE)
  a <- a[order(a$milestone, a$delta), ]
  a$firm[grepl("KE Holdings", a$firm)] <- "Beike"
  stopifnot(all(as.integer(as.Date(a$checked_date) - as.Date(a$milestone)) == a$delta))
  dates <- read.csv("data/early.csv")
  events <- data.frame(
    firm = c("Zhipu", "Moonshot", "Baidu"),
    event_key = c("glm", "moonlight", "yuan"),
    event_date = c("2024-06-05", # GLM-4 release log in README_20240605.md
                   dates$date[dates$model == "Moonlight-16B-A3B"],
                   dates$date[dates$model == "ERNIE 4.5" & dates$scope == "announcement_only"])
  )
  j <- match(a$firm, events$firm)
  a$event_date <- events$event_date[j]
  a$event_key <- events$event_key[j]
  a$event_delta <- as.integer(as.Date(a$event_date) - as.Date(a$milestone))
  stopifnot(sum(!is.na(j)) == 3, all(a$city[!is.na(j)] == "Beijing"))
  # The ERNIE date is the report date. The company had pledged earlier.
  papers <- subset(a, !is.na(event_delta))
  what <- c(glm = "GLM-4-9B", moonlight = "Moonlight", yuan = "ERNIE pledge reported")
  papers$label <- sprintf("%s (%s)", what[papers$event_key],
                          sub("^-", "\u2212", as.character(papers$event_delta)))
  # Parentheses name the family on the first cataloged open date. A parent
  # company still counts once, whether it publishes one family or several.
  family <- c(Alibaba = "Qwen", Ant = "CodeFuse", Tencent = "Hunyuan", Beike = "BELLE",
              Zhipu = "GLM", "01.AI" = "Yi", "China Telecom" = "TeleChat",
              ByteDance = "TokenFlow", Xiaomi = "MiMo", Moonshot = "Kimi", Baidu = "ERNIE")
  a$label <- ifelse(a$firm %in% names(family),
                    paste0(a$firm, " (", family[a$firm], ")"), a$firm)
  write.csv(a, "outputs/figure3.csv", row.names = FALSE, na = "")
  list(turning = turning, means = means, papers = papers)
})
