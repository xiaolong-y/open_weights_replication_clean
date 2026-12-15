# Tests added in the December 13 revision. Loaded after extensions.R.
# Repeated sizes on the same publisher-day count once. Check that origins agree.
z26 <- subset(read("panel.csv"), keep=="True" & year==2026 & classified=="True" & status=="Open")
stopifnot(!anyNA(z26$publisher))
ed <- unique(z26[c("publisher","date","region")])
stopifnot(!anyDuplicated(ed[c("publisher","date")]))
for(ex in c(FALSE,TRUE)){
 g <- if(ex) subset(ed,publisher!="Alibaba") else ed
 tag <- if(ex) "thin" else "batch"
 new(paste0(tag,"N"),nrow(g)); new(paste0(tag,"China"),sum(g$region=="China"))
 new(paste0(tag,"Pct"),100*mean(g$region=="China"))
}
emit(ed,"publisher_days_2026")

# Rank request locations by pooled token use before recomputing all shares.
u26 <- subset(u0, month %/% 100 == 2026)
bygeo <- sort(tapply(u26$total_m,u26$requester,sum),decreasing=TRUE)
drop <- names(bygeo)[1:2]
stopifnot(setequal(drop,c("SGP","DEU")))
new("topMarketShare",100*sum(bygeo[1:2])/sum(bygeo))
remainder <- subset(u26,!requester %in% drop)
z <- aggregate(cbind(total_m,cost)~origin+weights,remainder,sum)
z$tokens_pct <- 100*z$total_m/sum(z$total_m)
z$cost_pct <- 100*z$cost/sum(z$cost)
names0 <- paste(z$origin,z$weights)
stopifnot(names0[order(-z$tokens_pct)[1]]=="China open",
          all(names0[order(-z$cost_pct)[1:2]]==c("US closed","China open")))
for(m in c("tokens_pct","cost_pct")){
  new(paste0("lessCN",m),z[[m]][names0=="China open"])
  new(paste0("lessUS",m),z[[m]][names0=="US closed"])
}
emit(z,"minus_largest_markets")
new("marketN",nrow(read("usage.csv.gz"))); new("hostN",nrow(read("cn_hosts.csv.gz")))
new("licenseN",nrow(read("terms.csv")))
new("dateSwitch",sum((c0$date<c0$milestone)!=(c0$checked_date<c0$milestone)))
new("unresolvedN",sum(terms$terms_screen=="unresolved"))
new("parentN",sum(terms$terms_screen=="upstream_threshold"))
new("nonPublic",sum(read("panel.csv")$keep=="True"&read("panel.csv")$classified=="True"&read("panel.csv")$status=="Closed"))
new("residualN",v["kept"]-v["classified"]-v["excludeunknown"])
for(label in c("China","US")){
 q <- subset(e,g==paste(label,"Open"))
 best <- q[which.max(q$eci),]
 new(paste0("eciLo",label),best$eci_ci_low)
 new(paste0("eciHi",label),best$eci_ci_high)
}
# Allow the two unresolved and all potential downstream conditions to vary.
uncertain <- do.call(rbind,lapply(c("All publishers","Exclude Baichuan"),function(j){
  a <- if(j=="All publishers") byfirm else subset(byfirm,firm!="Baichuan")
  cn <- subset(a,region=="China"); us <- subset(a,region=="US")
  data.frame(scope=j,low=pct(cn$gown)-pct(us$g1),high=pct(cn$g1)-pct(us$gown))
}))
emit(uncertain,"wider_permission_bounds")
new("wideLow",uncertain$low[1]);new("wideHigh",uncertain$high[1])
new("wideOutLow",uncertain$low[2]);new("wideOutHigh",uncertain$high[2])

# Rebuild scope from the full December extract. Use project IDs across vintages.
frame <- read("frame_20261212.csv"); new("frameN",nrow(frame))
tags <- vapply(strsplit(frame$Domain, ",", fixed=TRUE), function(x) any(x %in% c("Language","Multimodal")),logical(1))
window <- frame[tags & !is.na(frame[["Publication date"]]) & frame[["Publication date"]]>="2022-01-01" & frame[["Publication date"]]<="2026-12-11",]
allrows <- read("panel.csv")
omit <- subset(read("adjudications.csv"),action=="Exclude")
stopifnot(setequal(window$row_id,allrows$row_id),setequal(omit$row_id,allrows$row_id[allrows$keep=="False"]))
# Keep the same corporate aliases at all three cutoffs. No type required for one-off firms.
firms1 <- subset(allrows, keep=="True" & classified=="True" & org_category=="Industry" & region %in% c("China","US"))
firms1$firm <- firms1$publisher
firms1$firm[firms1$firm %in% c("Google Brain","Google Research")] <- "Google"
for(nm in c("Alibaba DAMO Academy","IBM Research","Salesforce Research")){
 firms1$firm[firms1$firm==nm] <- sub(" .*","",nm)
}
firms1$open <- as.integer(firms1$status=="Open")
ports <- aggregate(open~region+firm,firms1,FUN=mean)
ports$n <- as.numeric(table(firms1$firm)[ports$firm])
stopifnot(setequal(ports$firm[ports$n>=2],k$firm))
sens <- do.call(rbind,lapply(c(1,2,5),function(m){
 cns <- subset(ports,region=="China" & n>=m);uss <- subset(ports,region=="US" & n>=m)
 r <- data.frame(minimum=m,cn=nrow(cns),us=nrow(uss),cnshare=pct(cns$open),usshare=pct(uss$open),gap=pct(cns$open)-pct(uss$open))
 for(key in names(r)[-1])new(paste0("entry",m,key),r[[key]])
 r
}))
emit(sens,"eligibility")
stopifnot(abs(sens$gap[3]-v["equalgap"])<1e-7)


# Compare the kinds of releases on the exact firm-days in the city analysis.
municipal <- c0
for(field in c("date","checked_date","milestone","documented_by")) municipal[[field]] <- as.Date(municipal[[field]])
municipal$restricted <- municipal$open - municipal$unrestricted
byright <- lapply(c("open","unrestricted","restricted"),function(y)panel(municipal,Y=y))
stopifnot(all(vapply(byright,function(t)identical(t[c("firm","t","post","w","n")],byright[[1]][c("firm","t","post","w","n")]),logical(1))))
stopifnot(max(abs(byright[[1]]$y-byright[[2]]$y-byright[[3]]$y)) < 1e-8)
byright <- do.call(rbind,lapply(byright,timing))
byright$outcome <- c("Open","Unrestricted","Restricted")
emit(byright,"municipal_terms")
for(i in c("raw","fe")){
 stopifnot(abs(byright[1,i]-byright[2,i]-byright[3,i])<1e-8,abs(byright[2,i]-v[paste0("tag_",i)])<1e-8)
 new(paste0("municipalR_",i),byright[3,i])
}

# International reuse is a different outcome from platform traffic.
edges <- read("foreign_edges.csv")
stopifnot(!anyDuplicated(edges$child), all(edges$precedes_parent==0))
for(prefix in c("hub","roster")){
 zlinks <- if(prefix=="hub")edges else subset(edges,created_at>=first_roster_date)
 cnbase <- subset(zlinks,origin=="China")
 measures <- c(N=nrow(zlinks),Publishers=length(unique(zlinks$publisher)),
               Countries=length(unique(zlinks$publisher_country)),China=nrow(cnbase),
               Using=length(unique(cnbase$publisher)),Qwen=sum(cnbase$family=="Qwen"),
               Locations=length(unique(cnbase$publisher_country)))
 for(m in names(measures))new(paste0(prefix,m),measures[m])
}
emit(aggregate(list(children=rep(1L,nrow(edges))),edges[c("family","origin")],sum),"reuse_by_family")
cards <- read("card_checks.csv")
stopifnot(all(cards$child %in% edges$child),
          all(cards$parent==edges$parent[match(cards$child,edges$child)]))
new("seaB",cards$continued_pretraining_tokens_b[cards$child=="aisingapore/Qwen-SEA-LION-v4-32B-IT"])

# Trace the raw before/after estimate to observations. This is ex post accounting.
dw <- panel(municipal)
perfirm <- reshape(aggregate(y~firm+city+post,dw,mean),idvar=c("firm","city"),timevar="post",direction="wide")
perfirm$before <- as.integer(table(subset(dw,post==0)$firm)[perfirm$firm])
perfirm$after <- as.integer(table(subset(dw,post==1)$firm)[perfirm$firm])
perfirm$contribution_pp <- 100*(perfirm$y.1-perfirm$y.0)/nrow(perfirm)
full <- with(perfirm,y.1==1 & y.0==0)
stopifnot(all(perfirm$city[full]=="Beijing"),
          setequal(perfirm$firm[full],c("Zhipu","Baidu","Moonshot")),
          abs(sum(perfirm$contribution_pp)-v["checked_date_raw"])<1e-7)
new("fullN",sum(full));new("fullDates",sum(perfirm$before[full]))
new("fullUnits",sum(perfirm$contribution_pp[full]))
new("fullFrac",100*sum(perfirm$contribution_pp[full])/sum(perfirm$contribution_pp))
new("elseChange",mean(perfirm$contribution_pp[!full])*nrow(perfirm))
emit(perfirm,"timing_contributions")

# A publisher can train models on bases from more than one country.
counts <- table(edges$publisher,edges$origin)
new("repeatChina",sum(counts[,"China"]>0 & rowSums(counts)>1))
new("mixedBases",sum(counts[,"China"]>0 & rowSums(counts)>counts[,"China"]))
rinna <- subset(edges,child %in% c("rinna/nekomata-7b","rinna/llama-3-youko-8b","rinna/qwen2.5-bakeneko-32b"))
stopifnot(identical(rinna$family[order(rinna$created_at)], c("Qwen","Llama","Qwen")))
