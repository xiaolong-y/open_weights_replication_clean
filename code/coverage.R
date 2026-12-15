# The earlier market analysis remains a separate comparison excluding four gateways.
# World means all observations, including requests lacking a standard ISO location.
local({
  u <- read("usage.csv.gz")
  h <- read("cn_hosts.csv.gz")
  new("mainJune", sum(u$total_m[u$month==202606 & u$requester=="CHN"])/30000)
  fields <- c("total_m","completion_m","cost")
  coverage <- list()
  for (yr in 2025:2026) {
    add <- function(key,z) new(paste0(key,yr),z)
    window <- 100*yr + 5:7
    d <- u[u$month %in% window,]
    a <- h[h$month %in% window & h$weights=="open",]
    totals <- colSums(d[fields])
    add("worldT",totals[1]/1e6)
    add("worldUSD",totals[3]/1e6)
    add("worldCells",nrow(d))
    for (hostcode in c("US","China")) {
      add(paste0("worldHost",hostcode),100*sum(a$total_m[a$host==hostcode])/sum(a$total_m))
    }
    summarize <- function(x,id,kind) {
      sums <- aggregate(x[fields],x[c("origin","weights")],sum)
      sums$year <- yr
      sums$market <- id
      sums$scope <- kind
      for (k in fields) {
        sums[[paste0(k,"_all")]] <- sum(sums[[k]])
        sums[[paste0(k,"_pct")]] <- if(sum(sums[[k]])>0) 100*sums[[k]]/sum(sums[[k]]) else NA_real_
      }
      sums
    }
    all <- summarize(d,"World","total")
    bymarket <- do.call(rbind,lapply(split(d,d$requester), function(x) summarize(x,x$requester[1],"gateway")))
    original <- summarize(subset(d,is_geo==1 & !requester %in% c("USA","CHN","HKG","MAC")),"Third","comparison")
    for (k in fields) {
      stopifnot(abs(sum(bymarket[[k]])-sum(all[[k]])) < 1e-5)
      for (i in which(all$weights!="unknown"))
        add(paste0("world",all$origin[i],all$weights[i],k),all[[paste0(k,"_pct")]][i])
      add(paste0("worldWithin",k),100*all[[k]][all$origin=="China"&all$weights=="open"]/sum(all[[k]][all$weights=="open"]))
    }
    co <- subset(all, origin=="China" & weights=="open")
    uc <- subset(all, origin=="US" & weights=="closed")
    add("worldPriceRatio", (uc$cost/uc$total_m)/(co$cost/co$total_m))
    names0 <- c(USA="USA",CHN="Main",HKG="HK",MAC="MO")
    for (loc in names(names0)) {
      x <- subset(bymarket, market==loc & origin=="China" & weights=="open")
      prefix <- names0[loc]
      add(paste0(prefix,"traffic"),100*x$total_m_all/totals[1])
      add(paste0(prefix,"volume"),x$total_m_all/1e6)
      add(paste0(prefix,"cototal_m"),x$total_m_pct)
      add(paste0(prefix,"cocost"),x$cost_pct)
    }
    coverage[[as.character(yr)]] <- rbind(all,bymarket,original)
  }
  emit(do.call(rbind,coverage),"market_coverage")
  d <- read.csv("outputs/days.csv")
  fit <- lm(I(100*y)~firm+factor(q)+post, data=d, weights=w)
  d$time <- predict(fit,type="terms")[,"factor(q)"]
  x <- aggregate(time~firm+post,d,mean)
  component <- mean(x$time[x$post==1])-mean(x$time[x$post==0])
  stopifnot(abs(component + coef(fit)["post"] - v["checked_date_raw"])<1e-8)
  new("fittedTime",component)
  new("firmquarters",nrow(unique(d[c("firm","q")])))
  for (status in 0:1) new(paste0("spring",status),sum(d$q=="2025Q2" & d$post==status))
  # Section 3.3 describes a firm portfolio, so use the Figure 3 crosswalk.
  portfolio <- subset(read("analysis_keys.csv"),count>=5 & firm=="Alibaba")
  z <- merge(portfolio["row_id"], read("panel.csv"), by="row_id")
  stopifnot(nrow(z)==nrow(portfolio), !anyDuplicated(z$row_id),
            all(z$keep=="True" & z$classified=="True"))
  new("aliAll",nrow(z))
  new("aliW",sum(z$status=="Open"))
  new("aliQ26",sum(z$status=="Open" & z$year==2026 & grepl("^Qwen",z$Model)))
})
