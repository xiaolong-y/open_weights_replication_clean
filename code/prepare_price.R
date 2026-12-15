# Appendix. Price quotes are not realized payments. Rebuild against the same
# ECI vintage as the frontier figure. The two sources identify models by name.
local({
  p <- read.csv("data/price_snapshot.csv", check.names=FALSE, stringsAsFactors=FALSE)
  e <- read.csv("outputs/eci_checked.csv", check.names=FALSE, stringsAsFactors=FALSE)
  p <- subset(p, variant=="standard")
  e$date <- as.Date(e$date)
  e <- subset(e, !is.na(date) & date<=as.Date("2026-12-11"))
  e$group <- paste(e[["Country (of organization)"]],e[["Accessibility group"]])
  cn <- "China Open weights"
  us <- "United States of America Closed weights"
  stopifnot(nrow(e)==269, nrow(p)==354, sum(e$group==cn)==57, sum(e$group==us)==119)
  # Remove duplicate keys on either side *before* applying price or group filters.
  key <- function(x) gsub("[^a-z0-9]","",chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ",
                                                   "abcdefghijklmnopqrstuvwxyz",x))
  e$key <- key(e$Model)
  p$key <- key(sub("^.*/","",p$id))
  uniquely <- function(d) {
    d[nzchar(d$key) & !duplicated(d$key) & !duplicated(d$key,fromLast=TRUE),]
  }
  d <- merge(uniquely(e),uniquely(p),by="key",sort=FALSE)
  d <- subset(d, group %in% c(cn,us) & prompt_per_million>0 & completion_per_million>0)
  # The provider prefix and the access tag corroborate each retained model name.
  prefix <- c(Alibaba="qwen",DeepSeek="deepseek",MiniMax="minimax",Moonshot="moonshotai",
              "Z.ai (Zhipu AI)"="z-ai",Anthropic="anthropic",Google="google",
              "Google DeepMind"="google","Meta AI"="meta",OpenAI="openai",xAI="x-ai")
  stopifnot(nrow(d)==91, !anyDuplicated(d$id), !anyDuplicated(d$Model),
            all((d$group==cn)==as.logical(d$is_open_weight)),
            all(sub("/.*","",d$id)==prefix[d$Organization]))
  d$price <- (4*d$prompt_per_million+d$completion_per_million)/5
  # Export a crosswalk retaining upstream identifiers, score, date and price inputs.
  to_save <- c("Model","id","canonical_slug","key","Organization","group","date",
               "eci","eci_ci_low","eci_ci_high","prompt_per_million","completion_per_million","price")
  write.csv(d[order(d$id,method="radix"),to_save],"outputs/price_listings.csv",row.names=FALSE)
  C <- subset(d,group==cn)
  U <- subset(d,group==us)
  # One nearest eligible US model per Chinese listing, allowing comparator reuse.
  # No prices enter the match. The score and day windows follow research/R/markets.R.
  compare <- function(x,y) {
    do.call(rbind,lapply(seq_len(nrow(x)),function(i){
      gap <- abs(y$eci-x$eci[i])
      days <- abs(as.integer(y$date-x$date[i]))
      eligible <- gap<=2 & days<=180
      if(!any(eligible)) return(NULL)
      j <- order(gap,days,y$id,method="radix")
      j <- j[eligible[j]][1L]
      data.frame(chinese_id=x$id[i],us_id=y$id[j],score_gap=gap[j],day_gap=days[j],
                 cn_price=x$price[i],us_price=y$price[j],ratio=x$price[i]/y$price[j])
    }))
  }
  pairs <- compare(C,U)
  pairs <- pairs[order(pairs$chinese_id, method="radix"),]
  write.csv(pairs,"outputs/price_pairs.csv",row.names=FALSE)
  # Sensitivity restricted to organizations classified as frequent specialists in
  # the main paper. Model names in ECI and the release catalog can differ.
  firm <- function(org) ifelse(org=="Z.ai (Zhipu AI)","Zhipu",org)
  a <- read.csv("data/analysis_keys.csv",stringsAsFactors=FALSE)
  specialists <- unique(a$firm[a$count>=5 & a$type=="specialist"])
  CS <- C[firm(C$Organization) %in% specialists,]
  US <- U[firm(U$Organization) %in% specialists,]
  metrics <- function(name,x,y,xy) data.frame(
    sample=name,cn_n=nrow(x),us_n=nrow(y),
    cn_firms=length(unique(sub("/.*","",x$id))), us_firms=length(unique(sub("/.*","",y$id))),
    cn_median=median(x$price),us_median=median(y$price),
    pairs=nrow(xy),distinct_us=length(unique(xy$us_id)),cn_cheaper=sum(xy$ratio<1),
    median_ratio=median(xy$ratio))
  stats <- rbind(metrics("plotted",C,U,pairs),metrics("frequent specialists",CS,US,compare(CS,US)))
  print(stats, row.names=FALSE)
  write.csv(stats,"outputs/price_summary.csv",row.names=FALSE)
  stopifnot(nrow(C)==30,nrow(U)==61,nrow(pairs)==28,length(unique(pairs$us_id))==17,
            sum(pairs$ratio<1)==24,abs(median(pairs$ratio)-.33)<1e-8,
            abs(median(C$price)-.38788)<1e-8,abs(median(U$price)-3.60)<1e-8)
})
