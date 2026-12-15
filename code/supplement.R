# Additional descriptive checks for the revised paper. Run supplement.py next.
stopifnot(dir.exists("outputs"))
read <- function(file) read.csv(file, stringsAsFactors = FALSE, check.names = FALSE)
results <- data.frame()
add <- function(key, value, digits = 0) {
  stopifnot(length(value) == 1L, is.finite(value), !key %in% results$key)
  results <<- rbind(results, data.frame(key, value = unname(value), digits))
}

# First publication, across the full checked history rather than the one-year panel.
r <- read("data/releases_enriched.csv")
earlier <- subset(r, checked_date < milestone)
known <- unique(earlier$firm)
published <- unique(earlier$firm[earlier$open == 1])
add("priorOpen", length(published))
add("priorClosed", length(setdiff(known, published)))
add("noPrior", length(setdiff(r$firm, known)))
add("everOpen", length(unique(r$firm[r$open == 1])))

# Delete a whole jurisdiction and refit the adjusted model on the remaining firms.
days <- read("outputs/days.csv")
stopifnot(all(abs(aggregate(w ~ firm + post, days, sum)$w - 1) < 1e-12))
for (excluded in sort(unique(days$city))) {
  d <- subset(days, city != excluded)
  m <- lm(I(y * 100) ~ post + factor(firm) + factor(q), data = d, weights = w)
  stopifnot(!anyNA(coef(m)))
  add(paste0("omit", excluded), coef(m)["post"], 1)
}

# Conditioning on prior experience changes the target population. Count prior
# experience before removing rows lacking a catalog use classification.
a <- read("data/analysis_keys.csv")
for (hist in c("prior_rows", "prior_days")) {
  tag <- if (hist == "prior_rows") "priorEntries" else "priorDates"
  d <- a[a[[hist]] >= 4 & !is.na(a$unrestricted), ]
  d$cn <- as.integer(d$region == "China")
  d$spec <- as.integer(d$type == "specialist")
  d$quarter <- interaction(substr(d$date, 1, 4), quarters(as.Date(d$date)), drop = TRUE)
  d$w <- 1 / ave(d$open, d$firm, FUN = length)
  m <- lm(I(100 * (open - unrestricted)) ~ cn * spec + quarter + multimodal,
          weights = w, data = d)
  X <- model.matrix(m)
  N <- nrow(X)
  K <- ncol(X)
  G <- length(unique(d$firm))
  stopifnot(m$rank == K, N == nrow(d))
  B <- solve(crossprod(X, X * d$w))
  scores <- rowsum(X * (d$w * residuals(m)), d$firm)
  V <- B %*% crossprod(scores) %*% B * (G / (G - 1)) * ((N - 1) / (N - K))
  A <- rbind(Gap = colnames(X) %in% c("cn", "cn:spec"),
             Interaction = colnames(X) == "cn:spec") * 1
  stopifnot(all(rowSums(A) == c(2, 1)))
  add(paste0(tag, "N"), N)
  add(paste0(tag, "Firms"), G)
  for (k in rownames(A)) {
    contrast <- A[k, ]
    add(paste0(tag, k), drop(contrast %*% coef(m)), 1)
    add(paste0(tag, k, "SE"), sqrt(drop(contrast %*% V %*% contrast)), 1)
  }
}

# Identical calendar endpoints across the two years, including all other origins.
p <- read("data/panel.csv")
p <- subset(p, as.logical(keep) & as.logical(classified) & status == "Open" &
            substr(date, 6, 10) <= "12-11")
for (yr in 2025:2026) {
  china <- p$region[p$year == yr] %in% "China"
  add(paste0("cn", yr), sum(china))
  add(paste0("rest", yr), sum(!china))
}

# Approved is shorthand for terms requiring separate commercial approval.
# These counts are releases, not firms or decisions granting an application.
s <- subset(a, type == "specialist" & count >= 5)
t <- read("data/terms.csv")
terms <- merge(subset(s, open == 1), t, by = c("row_id", "firm"))
stopifnot(nrow(terms) == sum(s$open), !anyDuplicated(terms$row_id))
for (region_name in c("China", "US")) {
  tag <- if (region_name == "China") "cn" else "us"
  x <- subset(s, region == region_name)
  d <- subset(terms, region == region_name & terms_screen != "unresolved")
  gate <- d$terms_screen != "no_approval_seen"
  add(paste0(tag, "Approved"), sum(gate))
  add(paste0(tag, "Resolved"), nrow(d))
  add(paste0(tag, "ApprovalPct"), mean(gate) * 100, 1)
  add(paste0(tag, "SpecialistOpen"), sum(x$open))
  add(paste0(tag, "SpecialistEntries"), nrow(x))
  add(paste0(tag, "SpecialistPct"), mean(x$open) * 100, 1)
}
add("inheritedNous", sum(terms$firm == "Nous Research" & terms$terms_screen == "upstream_threshold"))

# Within the seven Chinese scale/provider rows, distinguish the four revenue
# clauses from three user- or provider-based clauses. Exclude inherited terms.
gates <- subset(terms, region == "China" & terms_screen == "scale_or_provider")
gates <- gates[grepl("revenue", gates$note, ignore.case = TRUE), ]
gates <- merge(gates, r[c("firm","row_id","checked_date","milestone")],
               by = c("firm","row_id"))
stopifnot(all(gates$checked_date != gates$milestone))
add("revenueEarly", sum(gates$checked_date < gates$milestone))
add("revenueLate", sum(gates$checked_date > gates$milestone))
# Alibaba within-publisher capabilities in the same vintage as Figure 1.
e <- read("outputs/eci_checked.csv")
a <- subset(e, Organization == "Alibaba" & date <= "2026-12-11" & date != "")
a <- a[order(-a$eci), ]
op <- which(a[["Accessibility group"]] == "Open weights")
stopifnot(a$Model[1] == "Qwen4-Max", a$Model[op[1]] == "Qwen 3.8 27B",
          all(a[["Accessibility group"]][1:4] == "Closed weights"))
add("aliHighClosed", a$eci[1], 2)
add("aliHighOpen", a$eci[op[1]], 2)
# Configuration coverage is a linkage check. Never classify missing links as closed.
candidates <- read("data/config_screen.csv")
eligible <- subset(r, open == 1)
stopifnot(!anyDuplicated(candidates$row_id), !anyDuplicated(eligible$row_id))
m <- merge(candidates, eligible[c("row_id", "date")], by = "row_id")
stopifnot(nrow(m) == nrow(candidates))
age <- as.Date(substr(m$created, 1, 10)) - as.Date(m$date)
ok <- subset(m, config_status == 200 & candidate == resolved_id &
                abs(as.numeric(age)) <= 90 & size_ratio >= .8 & size_ratio <= 1.2)
stopifnot(setequal(ok$row_id, eligible$row_id[eligible$config_match == 1]),
          !anyDuplicated(ok$candidate), all(nchar(ok$config_sha256) == 64))
base <- merge(ok, eligible, by = c("row_id","candidate","revision"))
stopifnot(nrow(base) == nrow(ok), all(base$config_url ==
  paste0("https://huggingface.co/", base$candidate, "/blob/", base$revision, "/config.json")))
base$status_code <- base[["Training code accessibility"]]
base$status_code[base$status_code == ""] <- NA_character_
add("archOpen", nrow(eligible))
add("archCandidates", nrow(m))
add("archMatch", nrow(base))
add("archNoCode", sum(base$status_code == "Unreleased", na.rm = TRUE))
add("archOutside", sum(m$config_status == 200) - nrow(base))

# A repository can occur only once. A base may be used by many repositories.
edges <- subset(read("data/foreign_edges.csv"), origin == "China")
links <- merge(edges, base, by.x = "parent", by.y = "candidate")
stopifnot(!anyDuplicated(links$child), all(links$created_at >= links$checked_date),
          all(is.na(links$status_code) | links$status_code == "Unreleased"))
links <- links[order(match(links$child, edges$child)), ]
nc <- subset(links, status_code == "Unreleased")
add("archLinks", nrow(links))
add("archParents", length(unique(links$parent)))
add("archUnknown", sum(is.na(links$status_code)))
add("archNCLinks", nrow(nc))
add("archNCBases", length(unique(nc$parent)))
add("archNCAccounts", length(unique(nc$publisher)))
add("archNCLate", sum(nc$created_at >= nc$first_roster_date))
add("archLate", sum(links$created_at >= links$first_roster_date))
out <- links[c("child","publisher","created_at","first_roster_date","parent",
               "row_id","checked_date","status_code","config_url")]
write.csv(out, "outputs/architecture_reuse.csv", row.names = FALSE, na = "")

source("code/revision_checks.R")
write.csv(results, "outputs/supplement.csv", row.names = FALSE)
