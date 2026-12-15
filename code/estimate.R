# Called by reproduce.sh after code/check.py.
options(stringsAsFactors=FALSE, digits=14)
Sys.setenv(TZ="UTC")
read <- function(s) read.csv(paste0("data/",s),check.names=FALSE,na.strings=c("NA",""),fileEncoding="UTF-8")
emit <- function(x,file) write.csv(x,paste0("outputs/",file,".csv"),row.names=FALSE,na="")
ind <- read.csv("outputs/independent.csv")
v <- setNames(ind$value,ind$key)
checks <- character()
new <- function(key,x) {
  stopifnot(length(x)==1, is.finite(x))
  if(key %in% names(v)){
    if(abs(v[key]-x)>1e-7+1e-12*abs(x)) stop(key," differs ",x," vs ",v[key])
    checks <<- c(checks,key)
  }
  v[key] <<- unname(x)
}
qtr <- function(dt) paste0(format(dt,"%Y"),"Q",(as.integer(format(dt,"%m"))-1)%/%3+1)
pct <- function(x) 100*mean(x,na.rm=TRUE)
nf <- function(x) length(unique(x$firm))
p <- read("panel.csv")
p <- subset(p,keep=="True")
a <- subset(p,classified=="True")
o <- subset(a,status=="Open")
new("kept",nrow(p));new("classified",nrow(a));new("world_open",nrow(o))
new("unclassified",nrow(p)-nrow(a));new("cn_all_share",pct(o$region=="China"))
for(g in c("US","China")){
 t <- subset(a,region==g)
 new(paste0(g,"_classified"),nrow(t));new(paste0(g,"_open"),sum(t$status=="Open"))
 new(paste0(g,"_open_pct"),pct(t$status=="Open"))
}
new("rawpooled",v['China_open_pct']-v['US_open_pct'])
for(y in 2022:2026){
 t <- subset(o,year==y);new(paste0("open_",y),nrow(t));new(paste0("cn_open_",y),sum(t$region=="China"))
 new(paste0("cn_pct_",y),pct(t$region=="China"));new(paste0("us_open_",y),sum(t$region=="US"))
}
t <- subset(t,publisher!="Alibaba");new("cn_pct_2026_no_alibaba",pct(t$region=="China"))
new("noaliN",nrow(t));new("noaliCN",sum(t$region=="China"));new("noaliDiff",v["open_2026"]-nrow(t))
new("fresh",nrow(subset(a,org_category=="Industry"&region%in%c("China","US"))))
new("lateunresolved",nrow(subset(p,year==2026 & classified=="False" & status!="Unreleased" & region!="China")))
new("lower2026",100*v["cn_open_2026"]/(v["open_2026"]+v["lateunresolved"]))
source("code/access.R")
e <- checked_eci()
emit(e,"eci_checked")
e$g <- paste(ifelse(e[["Country (of organization)"]]=="United States of America","US",e[["Country (of organization)"]]),sub(" weights","",e[["Accessibility group"]]))
e <- subset(e,date<="2026-12-11")
new("ECIN",nrow(e))
E <- subset(e,g%in%c("China Open","US Open","US Closed"))
front <- do.call(rbind,lapply(split(E,E$g),function(d){
 d <- d[order(d$date,-d$eci),];d <- d[!duplicated(d$date),];d[d$eci>c(-Inf,head(cummax(d$eci),-1)),]
}))
emit(front,"frontiers")
for(y in 2023:2026){
 for(g in c("China Open","US Open","US Closed")){
  m <- max(E$eci[E$g==g & E$date<=paste0(y,"-12-31")]); new(paste0("eci_",switch(g,"China Open"="cn_open","US Open"="us_open","US Closed"="us_closed"),"_",y),m)
 }
 new(paste0("eci_gap_",y),v[paste0("eci_us_closed_",y)]-v[paste0("eci_cn_open_",y)])
}
r <- read("openrouter_IV8.csv");r <- r[order(-r$share_spend),]
stopifnot(r$model[2]=="Kimi K3.1 Pro", r$model[1]=="Claude Opus 5.5")
new("kimishare",100*r$share_spend[2]);new("claudeshare",100*r$share_spend[1]);new("benchmarkN",nrow(r))
new("benchmarkTotal",100*sum(r$share_spend));new('kimivol',100*r$share_tokens[2]);emit(r,"ranked")
u <- read("usage.csv.gz");h <- read("cn_hosts.csv.gz")
cutgeo <- function(z) subset(z,is_geo==1 & !(requester%in%c("CHN","USA","HKG","MAC")) & month%%100%in%5:7)
u <- cutgeo(u);h <- cutgeo(h)
mkt <- c(); totals <- c()
for(y in 2025:2026){
 d <- subset(u,month%/%100==y);hh<-subset(h,month%/%100==y & weights=="open")
 new(paste0('geo',y),length(unique(d$requester)))
 agg <- aggregate(cbind(total_m,completion_m,cost)~origin+weights,d,sum)
 for(k in c("total_m","completion_m","cost")){
  var <- agg[[k]]; tot <- sum(var)
  nm <- paste0(k,"_pct_",y)
  agg[[paste0(k,"_pct")]] <- 100*var/tot
  for(i in seq_len(nrow(agg))){
   new(paste(switch(agg$origin[i],"China"="cn","US"="us","Other"="other"),agg$weights[i],nm,sep="_"),100*var[i]/tot)
  }
  new(paste0("cn_within_open_",nm),100*sum(var[agg$weights=="open"&agg$origin=="China"])/sum(var[agg$weights=="open"]))
  for(g in c("China","US"))new(paste0(ifelse(g=="China","cn","us"),"_host_",nm),100*sum(hh[[k]][hh$host==g])/sum(hh[[k]]))
 }
 new(paste0("trillions",y),sum(agg$total_m)/1e6);new(paste0("millions",y),sum(agg$cost)/1e6)
 agg$perM <- agg$cost/agg$total_m;agg$year <- y
 new(paste0("cnprice",y),agg$perM[agg$weights=="open"&agg$origin=="China"])
 new(paste0("usprice",y),agg$perM[agg$weights=="closed"&agg$origin=="US"])
 mkt <- rbind(mkt,agg)
}
new("noncn",100-v["cn_host_total_m_pct_2026"]);new("priceRatio",v["usprice2026"]/v["cnprice2026"])
new("volchange",v['cn_open_total_m_pct_2026']-v['cn_open_total_m_pct_2025'])
new("costchange",v['cn_open_cost_pct_2026']-v['cn_open_cost_pct_2025'])
emit(mkt,"markets")
# Matched-area accounting, balanced on positive cost and tokens in each month.
z <- aggregate(cbind(total_m,cost,cn=ifelse(origin=="China"&weights=="open",total_m,0))~month+requester,u,sum)
ids <- names(which(table(z$requester[z$cost>0&z$total_m>0])==6))
z <- subset(z,requester%in%ids);z$year <- z$month%/%100
d <- aggregate(cbind(total_m,cn)~year+requester,z,sum);d$s <- d$cn/d$total_m;d$w <- d$total_m/ave(d$total_m,d$year,FUN=sum)
b <- merge(subset(d,year==2025),subset(d,year==2026),by="requester")
new("balanced",nrow(b));new("rise",sum(b$s.y>b$s.x));new("eqgeo",100*mean(b$s.y-b$s.x))
new("within",100*sum((b$s.y-b$s.x)*(b$w.y+b$w.x)/2));new("mix",100*sum((b$w.y-b$w.x)*(b$s.y+b$s.x)/2))
new("matched",100*sum(b$w.y*b$s.y-b$w.x*b$s.x))
stopifnot(abs(v['within']+v['mix']-v['matched'])<1e-8)
emit(b,"geographies")
# Corporate portfolio contrasts. CR1 with publisher clusters, no policy inference.
k <- read("analysis_keys.csv");k$quarter<-qtr(as.Date(k$date));k$CN<-1*(k$region=="China");k$S<-1*(k$type=="specialist")
k$language <- p$Domain[match(k$row_id,p$row_id)]=="Language"
k$daily <- 1/ave(k$open,k$firm,k$date,FUN=length)
x <- subset(k,count>=5)
cells <- aggregate(open~region+type+firm,x,mean);emit(cells,"firms")
fitbiz <- function(d,adj=TRUE,dates=FALSE,equal=TRUE,ycol="open"){
 d <- d[!is.na(d[[ycol]]),];d$Y <- d[[ycol]]*100
 a <- if(dates) d$daily else rep(1,nrow(d))
 d$wt <- if(equal) a/ave(a,d$firm,FUN=sum) else a
 f <- Y~CN*S
 if(adj) f<-if(length(unique(d$multimodal))>1) Y~CN*S+factor(quarter)+multimodal else Y~CN*S+factor(quarter)
 m <- lm(f,data=d,weights=wt);X<-model.matrix(m);G<-nf(d);N<-nrow(d);K<-ncol(X)
 stopifnot(qr(X)$rank==K)
 bread <- solve(crossprod(X,X*d$wt))
 u <- rowsum(X*as.numeric(d$wt*resid(m)),d$firm)
 V <- bread%*%crossprod(u)%*%bread*G/(G-1)*(N-1)/(N-K)
 I <- diag(K);A <- rbind(I[2,],I[2,]+I[K,],I[K,]);stopifnot(colnames(X)[K]=="CN:S")
 est <- A%*%coef(m);se<-sqrt(diag(A%*%V%*%t(A)))
 data.frame(n=N,firms=G,div_gap=est[1],spec_gap=est[2],interaction=est[3],div_gap_cr1=se[1],spec_gap_cr1=se[2],interaction_cr1=se[3])
}
fits <- rbind(primary=fitbiz(x),two=fitbiz(k),raw=fitbiz(x,FALSE),daywt=fitbiz(x,dates=TRUE),release=fitbiz(x,equal=FALSE),language=fitbiz(subset(x,language)),five_days=fitbiz(subset(k,days>=5),dates=TRUE),unrestricted=fitbiz(x,ycol="unrestricted"))
common <- names(which(tapply(paste(x$region,x$type),x$quarter,function(u)length(unique(u)))==4))
new("commonQ",length(common));new("allQ",length(unique(x$quarter)))
fits<-rbind(fits,overlap=fitbiz(subset(x,quarter%in%common)))
emit(data.frame(spec=rownames(fits),fits),"publisher_estimates")
for(i in seq_len(nrow(fits)))for(nm in names(fits))new(paste(rownames(fits)[i],nm,sep="_"),fits[i,nm])
for(n in c(2,5)){
 d<-subset(k,count>=n);g<-aggregate(open~region+type+firm,d,mean)
 for(i in c("China","US"))for(j in c("diversified","specialist")){
  q<-subset(g,region==i&type==j);sub<-paste0("n",n,"_",i,"_",j)
  new(paste0(sub,"_pct"),pct(q$open));new(paste0(sub,"_firms"),nrow(q))
  new(paste0(sub,"_rows"),sum(d$region==i&d$type==j))
 }
 for(nm in names(fits))new(paste0("n",n,"_",ifelse(nm=="n","rows",nm)),fits[if(n==5)1 else 2,nm])
 new(paste0("n",n,"_raw_interaction"),fitbiz(d,FALSE)$interaction)
}
extra <- subset(k,count<5&S==1)
for(i in c("China","US")){
 z <- subset(extra,region==i)
 new(paste0("added",i),nf(z));new(paste0("addedrate",i),pct(tapply(z$open,z$firm,mean)))
}
loo <- do.call(rbind,lapply(unique(x$firm),function(j)data.frame(omit=j,fitbiz(subset(x,firm!=j)))))
emit(loo,"drop_publisher");new("looMin",min(loo$interaction));new("looMax",max(loo$interaction))
new("rawSP",fits["raw","spec_gap"]);new("rawD",fits["raw","div_gap"])
new("smallraw",fitbiz(k,FALSE)$spec_gap)
stopifnot(abs(fits["raw","interaction"]-(v["n5_China_specialist_pct"]-v["n5_US_specialist_pct"]-v["n5_China_diversified_pct"]+v["n5_US_diversified_pct"]))<1e-8)
# Separate observable weight publication, license terms, training code.
c0 <- read("releases_enriched.csv");o <- subset(c0,open==1);s<-subset(o,firm_type=="specialist")
new("cn5_rows",nrow(c0));new("cn5_open",nrow(o));new("cn5_specialist_open",nrow(s));new("cn5_firms",nf(c0))
new("cn5_rate",pct(c0$open));new("t_restricted",sum(o[["Training code accessibility"]]=="Open (restricted use)",na.rm=T))
for(col in c("unrestricted","code","no_approval")){
 g<-if(col=="no_approval")s else o;u<-g[[col]];k0<-paste0("cn5_open_",col)
 new(k0,sum(u,na.rm=T));new(paste0(k0,"_observed"),sum(!is.na(u)));new(paste0(k0,"_pct"),pct(u))
 new(paste0(k0,"_missing"),sum(is.na(u)));new(paste0(k0,"_zero"),sum(u==0,na.rm=T))
 new(paste0(k0,"_upper"),100*(sum(u,na.rm=T)+sum(is.na(u)))/length(u));new(paste0(k0,"_lower"),100*sum(u,na.rm=T)/length(u))
}
for(tag in unique(s$terms_screen))new(tag,sum(s$terms_screen==tag))
new("contradict",sum(s$unrestricted==1&s$no_approval==0,na.rm=T))
new("gatefree",sum(s$unrestricted==0&s$no_approval==1,na.rm=T))
new("gate",sum(s$no_approval==0,na.rm=T));new("maj",sum(c0$city%in%c("Beijing","Hangzhou")))
new("decidable",sum(!is.na(o$code)&!is.na(o$unrestricted)))
new("joint",sum(o$code==1 & o$unrestricted==1,na.rm=T));new("held",sum(o$code==0&o$unrestricted==1,na.rm=T))
emit(as.data.frame(with(s,table(terms_screen,unrestricted,useNA="ifany"))),"licenses")
# Same records for both margins. Differences taken before regression preserve covariance.
for(n in c(2,5)){
 u <- subset(k,count>=n & !is.na(unrestricted))
 stopifnot(all(u$open>=u$unrestricted));u$restricted <- u$open-u$unrestricted
 a1<-rbind(weights=fitbiz(u),unrestricted=fitbiz(u,ycol="unrestricted"),restricted=fitbiz(u,ycol="restricted"))
 stopifnot(max(abs(a1[1,3:5]-a1[2,3:5]-a1[3,3:5]))<1e-7)
 emit(data.frame(outcome=rownames(a1),a1),paste0("matched_",n))
 for(i in 1:3)for(nm in names(a1))new(paste("m",n,rownames(a1)[i],nm,sep="_"),a1[i,nm])
}
# Pooled equal-firm decomposition using mean country group weights
f<-aggregate(open~region+type+firm,x,mean)
s1<-mean(f$type[f$region=="China"]=="specialist");s2<-mean(f$type[f$region=="US"]=="specialist")
new('equalgap',pct(f$open[f$region=='China'])-pct(f$open[f$region=='US']))
new('typespec',(s1+s2)/2*v['rawSP']);new('typediv',(1-(s1+s2)/2)*v['rawD'])
new('typemix',(s1-s2)/2*(v['n5_China_specialist_pct']+v['n5_US_specialist_pct']-v['n5_China_diversified_pct']-v['n5_US_diversified_pct']))
stopifnot(abs(v['typespec']+v['typediv']+v['typemix']-v['equalgap'])<1e-6)
# Calendar comparisons. Clock always refers to posting of a selected announcement.
z <- c0
for(cc in c("date","checked_date","milestone","documented_by"))z[[cc]] <- as.Date(z[[cc]])
new("changed_dates",sum(z$date!=z$checked_date))
prior <- subset(z,open==1&checked_date<milestone)
new("pre_open",nrow(prior));new("pre_open_firms",nf(prior));new("pre_open_firms_prior_location",nf(subset(prior,checked_date>documented_by)))
new("preCities",length(unique(prior$city)))
pub <- aggregate(checked_date~firm+city+milestone+documented_by,subset(z,open==1),min)
pub$delta <- as.numeric(pub$checked_date-pub$milestone)
emit(pub,"sequence")
new('prior90',sum(pub$delta< -90));new('clearpre',nf(subset(prior,confidence=="high")))
new('clearall',nf(subset(z,confidence=="high")))
ann <- read("milestones.csv");ann<-subset(ann,clock=="milestone")
ann$date<-as.Date(ann$date);new("citycount",nrow(ann))
for(g in ann$city){
 d<-subset(z,city==g)
 new(paste0(g,"N"),nrow(d));new(paste0(g,"F"),nf(d));new(paste0(g,"E"),nf(subset(prior,city==g)))
}
panel <- function(d,dt="checked_date",span=365,Y="open",lag=0){
 d$t <- d[[dt]]; d$y <- d[[Y]]
 d$dif <- as.integer(d$t-d$milestone)
 d <- subset(d,t>documented_by&documented_by<milestone&abs(dif)<=span&(dif<0|dif>lag)&!is.na(y))
 d$post <- 1*(d$dif>0)
 d <- d[ave(d$post,d$firm,FUN=function(x)length(unique(x)))==2,]
 d$n<-1
 w <- merge(aggregate(cbind(y,multimodal)~firm+city+t+post,d,mean),aggregate(n~firm+t,d,sum),by=c("firm","t"))
 w$w <- 1/ave(w$post,w$firm,w$post,FUN=length)
 w$q <- qtr(w$t);w
}
timing <- function(w,save=FALSE){
 pre <- with(subset(w,post==0),weighted.mean(y,w))*100
 after <- with(subset(w,post==1),weighted.mean(y,w))*100
 m <- lm(100*y~factor(firm)+factor(q)+post,data=w,weights=w)
 q <- lm(post~factor(firm)+factor(q),data=w,weights=w)
 w$r <- resid(q); ss <- sum(w$w*w$r^2)
 w$loading <- w$w*w$r/ss
 neg<-w$post==1&w$loading< -1e-8
 stopifnot(abs(sum(w$loading*w$y)*100-coef(m)['post'])<1e-6,abs(sum(w$loading*w$post)-1)<1e-8)
 if(save){
  emit(w,"days");emit(aggregate(loading~firm,subset(w,post==1),sum),"loadings")
  for(g in c("Tencent","Zhipu"))new(paste0("checked_date_post_weight_",g),sum(w$loading[w$post==1&w$firm==g]))
 }
 data.frame(firms=nf(w),rows=sum(w$n),days=nrow(w),pre_pct=pre,post_pct=after,raw=after-pre,fe=unname(coef(m)['post']),
   pct_post_variation=100*ss/sum(w$w*(w$post-.5)^2),post_days=sum(w$post),negative_post_days=sum(neg),
   negative_post_weight=sum(w$loading[neg]),mixed_quarters=sum(tapply(w$post,w$q,function(q)length(unique(q))==2)),total_quarters=length(unique(w$q)))
}
w <- panel(z)
tim <- rbind(checked_date=timing(w,TRUE),date=timing(panel(z,"date")),high=timing(panel(subset(z,confidence=="high"))),
 half=timing(panel(z,span=180)),lag=timing(panel(z,lag=90)),tag=timing(panel(z,Y="screen_unrestrict")))
emit(data.frame(spec=rownames(tim),tim),"timing")
for(i in seq_len(nrow(tim)))for(nm in names(tim))new(paste(rownames(tim)[i],nm,sep="_"),tim[i,nm])
ch <- merge(aggregate(y~firm+city,subset(w,post==0),mean),aggregate(y~firm+city,subset(w,post==1),mean),by=c("firm","city"),suffixes=c(".pre",".post"))
ch$change <- 100*(ch$y.post-ch$y.pre);emit(ch,"firm_changes")
new("risers",sum(ch$change>0));new('nochange',sum(ch$change==0));new('decliners',sum(ch$change<0))
lo <- do.call(rbind,lapply(unique(w$firm),function(g)data.frame(omit=g,timing(subset(w,firm!=g)))))
emit(lo,"timing_delete");new("tmin",min(lo$fe));new("tmax",max(lo$fe))
# At each earlier announcement, stop follow-up before the next city announces.
# Use the same number of days before and after. Require releases on both sides.
later <- do.call(rbind,lapply(sort(ann$date)[1:3],function(t0){
 T1 <- min(ann$date[ann$date>t0]);window<-as.numeric(T1-t0)-1
 d<-subset(z,milestone>=t0&documented_by<t0&checked_date>documented_by&abs(as.numeric(checked_date-t0))<=window&checked_date!=t0)
 d$after<-1*(d$checked_date>t0);d$treated<-1*(d$milestone==t0)
 d<-aggregate(open~firm+checked_date+treated+after,d,mean)
 d<-aggregate(open~firm+treated+after,d,mean)
 j<-merge(subset(d,after==0),subset(d,after==1),by=c('firm','treated'));j$change<-100*(j$open.y-j$open.x)
 data.frame(city=ann$city[ann$date==t0],span=window,n0=sum(j$treated==0),n1=sum(j$treated==1),others=paste(j$firm[j$treated==0],collapse="/"),own=paste(j$firm[j$treated==1],collapse="/"),gap=mean(j$change[j$treated==1])-mean(j$change[j$treated==0]))
}))
emit(later,"later_only")
for(i in 1:3)for(col in c("span","n0","n1","gap"))if(is.finite(later[i,col]))new(paste0(later$city[i],col),later[i,col])
# Numerical validation of the commercial and policy accounting identity.
g<-expand.grid(m=c(-1,0,2),Q=c(0,2,4),t=c(-1,0,1),q=c(0,1,3),price=c(0,1),prob=c(0,.5,1))
stopifnot(max(abs(with(g, (m*(Q+q)+price*prob-t*Q) - ((m-t)*Q+m*q+price*prob))))<1e-10)
new("catalogue_rows",nrow(read("panel.csv")));new("discards",v['catalogue_rows']-v['kept'])
u0 <- cutgeo(read("usage.csv.gz"))
source("code/extensions.R")
source("code/appendix.R")
source("code/coverage.R")
stopifnot(setequal(ind$key, checks))
out <- data.frame(key=names(v),value=as.numeric(v),dual=names(v)%in%checks)
emit(out,"claims")
writeLines(c(paste("R/Python agreements (absolute tolerance 1e-7 plus relative tolerance 1e-12):",length(unique(checks))),paste("Unmatched Python keys:", length(setdiff(ind$key,checks)))),"outputs/verification.txt")
cat(readLines("outputs/verification.txt"),sep="\n")
