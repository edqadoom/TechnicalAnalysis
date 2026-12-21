source("load.R")
analyze <- function(d, field, frame, start, end) {
  stopifnot(frame %in% c("daily","monthly"),field %in% names(d))
  d$Date <- as.Date(d$Date)
  d <- d[order(d$Date),]
  stopifnot(!anyNA(d$Date), !anyDuplicated(d$Date))
  x <- d[[field]]
  m <- macd(x,3,5,2)
  st <- stoch_rsi(x,3,2,2)
  pad <- function(v) c(rep(NA_real_,length(x)-length(v)),v)
  d$Frame <- frame
  d$Price <- x
  d$SMA3 <- pad(sma(x,3))
  d$EMA3 <- ema(x,3)
  d$MACD <- m$macd_line
  d$Signal <- m$signal_line
  d$Histogram <- m$histogram
  d$RSI3 <- rsi(x,3)
  d$K <- pad(st$k_line)
  d$D <- pad(st$d_line)
  up <- crossover(d$MACD,d$Signal)=="Up"
  down <- crossunder(d$MACD,d$Signal)=="True"
  d$Rule <- "HOLD"
  d$Rule[which(up & x>d$SMA3)] <- "BUY"
  d$Rule[which(down & x<d$SMA3)] <- "SELL"
  # Preserve history for the first displayed date.
  d[d$Date>=as.Date(start) & d$Date<=as.Date(end),]
}
symbols <- c("AAPL","MSFT","IBM")
stocks <- list()
for (s in symbols) {
  z <- read.csv(paste0("data/",s,".csv"))
  names(z)[2] <- "Adjusted"
  stocks[[s]] <- analyze(z,"Adjusted","monthly","2021-01-01","2021-12-31")
}
summary_rows <- lapply(stocks,function(z) {
  x <- z$Price
  i <- length(x)
  fit <- linreg(x,i,0)
  data.frame(Last=x[i],SMA=z$SMA3[i],SD=stdev(x),Slope=fit$slope,
             RSI=z$RSI3[i],MACD=z$MACD[i],Rule=z$Rule[i])
})
portfolio <- do.call(rbind,summary_rows)
print(portfolio)
print(rownames(portfolio)[portfolio$Last>portfolio$SMA & portfolio$MACD>0])
a <- read.csv("data/daily.csv")
stopifnot(all(a$Low<=pmin(a$Open,a$Close)),all(a$High>=pmax(a$Open,a$Close)),
          all(a$Volume>=0))
daily <- analyze(a,"Close","daily","2015-03-01","2015-03-30")
print(daily[daily$Rule!="HOLD",c("Date","Close","SMA3","Histogram","Rule")])
dir.create("results",showWarnings=FALSE)
write.csv(portfolio,"results/portfolio.csv")
for (s in symbols) write.csv(stocks[[s]],paste0("results/",s,".csv"),row.names=FALSE)
write.csv(daily,"results/daily.csv",row.names=FALSE)
