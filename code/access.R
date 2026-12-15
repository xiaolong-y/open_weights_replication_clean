# Match only an unknown ECI access tag to a checked public release by exact
# model name, calendar date and country. Never transfer a license tag.
checked_eci <- function() {
  x <- read.csv("data/eci_20261212.csv",check.names=FALSE,stringsAsFactors=FALSE)
  p <- read.csv("data/panel.csv",check.names=FALSE,stringsAsFactors=FALSE)
  p <- subset(p, keep=="True" & classified=="True" & status=="Open" & region %in% c("US","China"))
  key <- function(name,dt,reg) paste(name,dt,reg,sep="@")
  reg <- x[["Country (of organization)"]]
  reg[which(reg=="United States of America")] <- "US"
  hit <- x[["Accessibility group"]]=="Other" &
    key(x$Model,x$date,reg) %in% key(p$Model,p$date,p$region)
  stopifnot(sum(hit)==2, setequal(x$Model[hit],c("INTELLECT-1","Qwen4-35B-A3B")))
  x[["Accessibility group"]][hit] <- "Open weights"
  x
}
