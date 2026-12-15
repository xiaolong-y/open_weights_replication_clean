# Independent checks of the additional manuscript quantities. Called from
# supplement.R, which defines add() and read(). Inputs remain unchanged.
local({
  r <- read("data/releases_enriched.csv")
  r$delta <- as.integer(as.Date(r$checked_date) - as.Date(r$milestone))
  first <- aggregate(checked_date ~ firm + milestone + documented_by,
                     data = subset(r, open == 1), FUN = min)
  stopifnot(nrow(first) == length(unique(r$firm)))
  add("filingFirst", sum(first$documented_by < first$checked_date &
                         first$checked_date < first$milestone))
  add("filingPre", sum(first$checked_date < first$documented_by))

  # Named releases whose only revenue-triggered duty is to display a brand.
  # A more stringent simultaneous commercial condition takes precedence.
  t <- read("data/terms.csv")
  clauses <- subset(t, grepl("revenue", note, ignore.case = TRUE))
  brands <- c("Kimi K2", "Kimi K2 Thinking", "Kimi K2.5", "Kimi K2.6",
              "Kimi K2.7 Code", "MiniMax-M2")
  brand <- subset(clauses, model %in% brands)
  stopifnot(setequal(brand$model, brands),
            all(brand$terms_screen == "no_approval_seen"),
            setequal(setdiff(clauses$model, brands),
                     c("Kimi K3", "Kimi K3.1 Pro", "GLM-5.3", "MiniMax-M3")))
  dated <- merge(brand, r[c("row_id", "firm", "checked_date")], by = c("row_id", "firm"))
  stopifnot(nrow(dated) == nrow(brand))
  add("licenseRev", nrow(clauses))
  add("brandRev", nrow(brand))
  add("brandOld", sum(substr(dated$checked_date, 1, 4) == "2025"))

  # Remove one disputed tokenizer and refit both models from release records.
  stopifnot(identical(r$Model[r$row_id == 920], "TokenFlow-XL"))
  z <- subset(r, row_id != 920)
  add("noXLearly", length(unique(z$firm[z$open == 1 & z$delta < -90])))
  z <- subset(z, documented_by < milestone & documented_by < checked_date &
                abs(delta) >= 1 & abs(delta) <= 365)
  z$post <- as.integer(z$delta > 0)
  d <- aggregate(open ~ firm + checked_date + post, data = z, FUN = mean)
  both <- intersect(d$firm[d$post == 0], d$firm[d$post == 1])
  d <- subset(d, firm %in% both)
  d$quarter <- interaction(substr(d$checked_date, 1, 4), quarters(as.Date(d$checked_date)))
  d$w <- 1 / ave(d$open, d$firm, d$post, FUN = length)
  raw <- lm(I(100 * open) ~ post + firm, data = d, weights = w)
  adj <- update(raw, . ~ . + quarter)
  stopifnot(!anyNA(coef(raw)), !anyNA(coef(adj)))
  add("noXLraw", coef(raw)["post"], 1)
  add("noXLadj", coef(adj)["post"], 1)

  # All classified releases, even when the open license tag is missing.
  # The last assignment only tests sensitivity to publisher definitions.
  a <- subset(read("data/analysis_keys.csv"), count >= 5)
  a$cn <- as.integer(a$region == "China")
  a$lab <- as.integer(a$type == "specialist")
  a$quarter <- interaction(substr(a$date, 1, 4), quarters(as.Date(a$date)))
  a$w <- 1 / ave(a$open, a$firm, FUN = length)
  a$affected <- a$firm %in% c("DeepSeek", "xAI")
  fit <- function(s) {
    b <- coef(lm(I(100 * open) ~ cn * lab + quarter + multimodal, data = s, weights = w))
    stopifnot(!anyNA(b))
    b
  }
  add("allType", fit(a)["cn:lab"], 1)
  add("omitType", fit(subset(a, !affected))["cn:lab"], 1)
  a$lab[a$affected] <- 0L
  moved <- fit(a)
  add("moveType", moved["cn:lab"], 1)
  add("shiftDiv", moved["cn"], 1)
})
