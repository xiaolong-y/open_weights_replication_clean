# Prepare the three descriptive comparisons using the unrounded results
# underlying Tables A3 through A5. Plotting is in graphics_effects.R.
effect_data <- local({
  load_result <- function(file) {
    read.csv(file.path("outputs", paste0(file, ".csv")), stringsAsFactors = FALSE)
  }

  # Top ten requester locations by later volume. Include smaller China-related
  # locations separately. Each requester belongs to exactly one market row.
  u <- read.csv("data/usage.csv.gz")
  z <- subset(u, month %in% 202605:202607)
  rank <- aggregate(total_m ~ requester,z[z$is_geo==1,],sum)
  top <- head(rank$requester[order(-rank$total_m)],10)
  names0 <- c(USA="United States",SGP="Singapore",DEU="Germany",HKG="Hong Kong",
              KOR="South Korea",FRA="France",NLD="Netherlands",GBR="United Kingdom",
              IND="India",JPN="Japan",CHN="Mainland China",MAC="Macao")
  stopifnot(identical(top,names(names0)[1:10]))
  z$area <- ifelse(z$requester %in% names(names0), z$requester, "Rest")
  share <- function(s,id){
    co <- s$origin=="China"&s$weights=="open"
    uc <- s$origin=="US"&s$weights=="closed"
    data.frame(market=id, volume=sum(s$total_m)/1e6, total_cost=sum(s$cost),
      cnTok=100*sum(s$total_m[co])/sum(s$total_m), usTok=100*sum(s$total_m[uc])/sum(s$total_m),
      cnCost=100*sum(s$cost[co])/sum(s$cost), usCost=100*sum(s$cost[uc])/sum(s$cost))
  }
  markets <- rbind(share(subset(u,month %in% 202505:202507),"World25"),share(z,"World26"),
    do.call(rbind,lapply(c(names(names0),"Rest"), function(k) share(z[z$area==k,],k))))
  markets$label <- c("World, 2025","World, 2026",unname(names0),"All others")
  stopifnot(abs(sum(markets$volume[-(1:2)])-markets$volume[2])<1e-8,
            abs(sum(markets$total_cost[-(1:2)])-markets$total_cost[2])<1e-5)
  write.csv(markets,"outputs/figure_markets.csv",row.names=FALSE)


  # Figure 4. The interaction uses its own publisher-clustered CR1 standard
  # error from the fitted model. Intervals are pointwise, with G - 1 df.
  contrasts <- c("div_gap", "spec_gap", "interaction")
  outcomes <- c("weights", "unrestricted", "restricted")
  panels <- c("A.  At least five releases", "B.  At least two releases")
  coefs <- do.call(rbind, lapply(1:2, function(j) {
    z <- load_result(c("matched_5", "matched_2")[j])
    stopifnot(identical(z$outcome, outcomes), all(z$firms == c(30, 56)[j]),
              all(abs(z$interaction - z$spec_gap + z$div_gap) < 1e-8))
    do.call(rbind, lapply(contrasts, function(key) {
      b <- z[[key]]
      se <- z[[paste0(key, "_cr1")]]
      half <- qt(.975, z$firms - 1) * se
      data.frame(panel = panels[j], n = z$n, firms = z$firms, outcome = z$outcome,
                 contrast = key, b = b, se = se, lower = b - half, upper = b + half)
    }))
  }))
  stopifnot(nrow(coefs) == 18, all(coefs$se > 0))
  write.csv(coefs, "outputs/plot_decomp.csv", row.names = FALSE)

  # Figure A2. Keep the five public-weight comparisons. The tag row measures
  # a separate licensing outcome and does not belong in this figure.
  z <- load_result("timing")
  specs <- c("checked_date", "date", "high", "half", "lag")
  z <- z[match(specs, z$spec), ]
  stopifnot(identical(z$spec, specs), all(abs(z$raw - (z$post_pct - z$pre_pct)) < 1e-8))
  list(markets = markets, coefs = coefs, timing = z)
})
