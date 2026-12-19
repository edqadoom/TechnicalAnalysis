source("analysis.R")
stocks <- load_stock_data()
results <- lapply(stocks,calculate_statistics)
display_stock <- function(s) {
 d <- results[[s]]$series
 print(d,row.names=FALSE)
 write.csv(d,paste0(s,"_monthly.csv"),row.names=FALSE)
 png(paste0(s,".png"),width=1500,height=550,res=160)
 plot(d$Date,d$Adjusted,type="o",xlab="Date",ylab="USD",main=s)
 lines(d$Date,d$SMA3,lty=2,col="blue")
 abline(h=mean(d$Adjusted),lty=3)
 dev.off()
}
invisible(lapply(names(results),display_stock))
summary_table <- do.call(rbind,lapply(results,"[[","summary"))
write.csv(summary_table,"statistics.csv")
print(summary_table)
