# Diagnostics added after seeing the matched contrasts. Run from estimate.R.
# Primary interpretation of the W-U regression is classification, not contracts.
# Check whether the interaction survives perturbations and plausible missing labels.
d <- subset(x,!is.na(unrestricted));d$restricted<-d$open-d$unrestricted
om<-do.call(rbind,lapply(unique(d$firm),function(g)data.frame(omit=g,fitbiz(subset(d,firm!=g),ycol="restricted"))))
emit(om,"drop_restricted");new("resmin",min(om$interaction));new("resmax",max(om$interaction))
r <- merge(x,read("panel.csv")[,c("row_id","access")],by="row_id")
stopifnot(all(r$access[r$open==1&!is.na(r$unrestricted)]%in%c("Open weights (restricted use)","Open weights (non-commercial)","Open weights (unrestricted)")))
for(j in c('China','US')){
 a <- subset(r,region==j & type=="specialist")
 new(paste0("restricted",j),sum(a$open-a$unrestricted));new(paste0("open",j),sum(a$open))
 new(paste0("noncom",j),sum(a$access=="Open weights (non-commercial)"))
}
M <- which(is.na(x$unrestricted));new("missU",length(M));new("reducedM",sum(is.na(k$unrestricted)))
res <- do.call(rbind,lapply(0:(2^length(M)-1),function(i){
 u<-x;u$unrestricted[M]<-as.integer(intToBits(i)[seq_along(M)])
 u$restricted<-u$open-u$unrestricted
 data.frame(mask=i,fitbiz(u,ycol="restricted"))
}))
new("resLow",min(res$interaction));new("resHigh",max(res$interaction));emit(res,"missing_bounds")
# Coefficient contraction from changing definition and sample.
new('restrictFrac',100*v['m_5_restricted_spec_gap']/v['m_5_weights_spec_gap'])
new('nonOverlap',100*(v['cn5_open_unrestricted_lower']-v['cn5_open_code_upper'])/100)
new('reviewDen',nrow(s));new('bothknown',sum(!is.na(s$no_approval)&!is.na(s$unrestricted)))
new('bothfree',sum(s$no_approval==1&s$unrestricted==1,na.rm=TRUE))
# Check origin/access shares and weights.
for(y in 2025:2026){
 a <- subset(u0,month%/%100==y);new(paste0("geographies_",y),length(unique(a$requester)))
 for(nm in c("total_m","completion_m","cost")){
  new(paste0(nm,"_",y),sum(a[[nm]]))
  if(y==2025)new(paste0("other_unknown_",nm,"_pct_2025"),100*sum(a[[nm]][a$weights=="unknown"&a$origin=="Other"])/sum(a[[nm]]))
 }
}
# Static institution-specific figures are transcribed separately from computed statistics.
b <- read("shenzhen_awards.csv");new("awardrows",nrow(b));new("awardtotal",sum(b$proposed_cny)/1e6)
new("awardunknown",sum(b$project_llm_weights=="unknown"))
new("rowPercent",100*v['maj']/v['cn5_rows'])
new("geoEqual",100*mean(subset(read.csv("outputs/geographies.csv"),TRUE)$s.x))
new("geoEqualEnd",v["geoEqual"]+v["eqgeo"])
new("relativeUS",v["eci_cn_open_2026"]-v["eci_us_open_2026"])
new("laterGap",v["eci_gap_2026"]-v["eci_gap_2024"])
new("excludeunknown",sum(p$status=="Unreleased"))
new("n5total",length(unique(x$firm)))
# Revision from first round. Test restricted outcome under all scope checks.
new('cnWithin',v["n5_China_specialist_pct"]-v["n5_China_diversified_pct"])
new('usWithin',v["n5_US_specialist_pct"]-v["n5_US_diversified_pct"])
for(n in c(2,5)){
 sub<-subset(k,count>=n&!is.na(unrestricted));sub$restricted<-sub$open-sub$unrestricted
 sub$daily<-1/ave(sub$open,sub$firm,sub$date,FUN=length)
 quarters<-names(which(tapply(paste(sub$region,sub$type),sub$quarter,function(t)length(unique(t)))==4))
 ans<-rbind(day=fitbiz(sub,dates=TRUE,ycol="restricted"),language=fitbiz(subset(sub,language),ycol="restricted"),overlap=fitbiz(subset(sub,quarter%in%quarters),ycol="restricted"),release=fitbiz(sub,equal=FALSE,ycol="restricted"))
 emit(data.frame(case=rownames(ans),ans),paste0("restricted_checks_",n))
 for(i in 1:4)new(paste0("rob",n,rownames(ans)[i]),ans[i,'interaction'])
}
# Bound separate permission conditions per specialist portfolio, including closed zeros.
spec<-subset(x,S==1)
terms <- read("terms.csv")
spec$flag<-terms$terms_screen[match(spec$row_id,terms$row_id)]
stopifnot(sum(spec$open)==nrow(terms),all(is.na(spec$flag)==(spec$open==0)))
spec$g0<-1*(spec$open==1&!spec$flag%in%c('unresolved','no_approval_seen'))
spec$g1<-spec$g0+1*(spec$flag%in%'unresolved')
spec$gown<-spec$g0-1*(spec$flag%in%'upstream_threshold')
spec$r<-spec$open-spec$unrestricted
byfirm<-aggregate(cbind(g0,g1,gown,r,open)~region+firm,spec,mean);emit(byfirm,"approval_firms")
for(group in c("China","US")){
 sub<-subset(spec,region==group);a<-subset(byfirm,region==group)
 new(paste0('gates',group),sum(sub$g0));new(paste0('unres',group),sum(sub$g1-sub$g0))
 new(paste0('up',group),sum(sub$g0-sub$gown));new(paste0("own",group),sum(sub$gown))
 new(paste0("lo",group),pct(a$g0));new(paste0("hi",group),pct(a$g1));new(paste0("only",group),pct(a$gown))
 new(paste0("shareR",group),pct(a$r))
}
new("minGate",v["loChina"]-v["hiUS"]);new("maxGate",v["hiChina"]-v["loUS"])
new("rawR",v["shareRChina"]-v["shareRUS"])
new("cnclosed",v['cn5_rows']-v['cn5_open'])
# Four exact imputations for the two unresolved specialist licenses.
indNA<-which(spec$g0!=spec$g1);stopifnot(length(indNA)==2)
ans <- do.call(rbind,lapply(0:3,function(mask){
 d<-spec;d$gate<-d$g0;d$gate[indNA]<-as.integer(intToBits(mask)[1:2]);d$wt<-1/d$count
 fit <- lm(I(100*gate)~CN+multimodal+factor(quarter),data=d,weights=wt)
 data.frame(mask=mask,cn=unname(coef(fit)['CN']))
}))
emit(ans,"gate_adjusted");new("minGadj",min(ans$cn));new("maxGadj",max(ans$cn))
# A general approval condition at one firm may drive the mean.
check<-do.call(rbind,lapply(unique(spec$firm),function(g){
 d<-subset(byfirm,firm!=g);c1<-subset(d,region=="China");c2<-subset(d,region=="US")
 data.frame(omit=g,low=pct(c1$g0)-pct(c2$g1),high=pct(c1$g1)-pct(c2$g0))}))
emit(check,"approval_delete")
new("noBmin",check$low[check$omit=="Baichuan"])
new("noBmax",check$high[check$omit=="Baichuan"])
new("usBelow",-v["usWithin"])
new("cnSupplied",nrow(subset(s,terms_screen!="upstream_threshold"&terms_screen!="unresolved"&terms_screen!="no_approval_seen")))
new("n5Specialists",nf(spec))
# Verification of the license ranking identity, including equality of the awards.
vtest<-expand.grid(Cu=c(-2,1),Cr=c(-1,2),lu=c(-1,1),lr=c(0,2),Bu=c(-1,0,2),Br=c(-1,0,2),Bh=c(-2,2))
stopifnot(all(with(vtest, (Cu+lu+Bu-Bh>=Cr+lr+Br-Bh)==(Bu-Br>=(Cr+lr)-(Cu+lu)))))
stopifnot(all(with(subset(vtest,Bu==Br),(Cu+lu+Bu>=Cr+lr+Br)==(Cu+lu>=Cr+lr))))
# Round two. Check for earlier public examples independently of catalogue dates.
early <- read("early.csv"); early<-subset(early,model_evidence=="True")
early$date<-as.Date(early$date)
early <- merge(early,pub,by='firm')
early<-subset(early,date<milestone & date>=as.Date('2022-01-01'))
stopifnot(all(pub$firm[pub$delta<0]%in%early$firm))
new('corroborated',length(intersect(prior$firm,early$firm)))
new('broaderEarly',nf(early))
emit(early,"earlier_evidence")
reg <- read.csv('outputs/geographies.csv');changes<-100*(reg$s.y-reg$s.x)
new('med',median(changes));new('qone',quantile(changes,.25));new('qthree',quantile(changes,.75))
new("restricted_approval",sum(s$unrestricted==0&s$no_approval==0,na.rm=TRUE))
new("USzero",sum(byfirm$region=="US"&byfirm$open==0))
