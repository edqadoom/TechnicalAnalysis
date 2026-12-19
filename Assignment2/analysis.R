packages <- c("quantmod","TTR","zoo")
missing_pkgs <- setdiff(packages, rownames(installed.packages()))
if(length(missing_pkgs)) install.packages(missing_pkgs, repos="https://cloud.r-project.org")
load_stock_data <- function(file="portfolio.txt") {
 ids <- unique(toupper(trimws(readLines(file))))
 ids <- ids[nzchar(ids)]
 setNames(lapply(ids,function(s) {
 x <- quantmod::getSymbols(s,src="csv",dir="data",col.names="Adjusted",auto.assign=FALSE)
 d <- data.frame(Date=zoo::index(x),Adjusted=as.numeric(quantmod::Ad(x)))
 stopifnot(nrow(d)==12,all(is.finite(d$Adjusted)))
 d
 }),ids)
}
calculate_statistics <- function(d) {
 x <- d$Adjusted
 counts <- table(sprintf("%.2f",x))
 modes <- if(max(counts)==1) "None" else paste(names(counts)[counts==max(counts)],collapse=", ")
 d$SMA3 <- as.numeric(TTR::SMA(x,n=3))
 list(series=d,summary=data.frame(Mean=mean(x),Mode=modes,Median=median(x),SD=sd(x),DecSMA=tail(d$SMA3,1),ChangePct=100*(x[12]/x[1]-1)))
}
