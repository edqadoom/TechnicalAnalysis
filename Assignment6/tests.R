source("app.R")
dates <- as.Date(c("2016-07-01","2016-12-31"))
x <- prices("AAPL",dates,"Local AAPL")
stopifnot(!anyDuplicated(x$Date),all(x$High>=x$Close))
toy <- data.frame(Fast=c(1,2,3,1),Slow=2,RSI=c(50,50,80,45))
stopifnot(identical(signals(toy,"SMA",FALSE,70)$Signal,c("Hold","Hold","Buy","Sell")),
          identical(signals(toy,"SMA",TRUE,70)$Signal,c("Hold","Hold","Hold","Sell")))
for (frame in c("Daily","Weekly","Monthly")) {
  z <- bars(x,frame)
  stopifnot(z$Open[1]==x$Open[1],tail(z$Close,1)==tail(x$Close,1),max(z$High)==max(x$High))
  for (rule in c("SMA","MACD")) {
    d <- signals(indicators(z,3,6),rule,FALSE,70)
    stopifnot(all(d$Signal %in% c("Buy","Sell","Hold")))
  }
}
testServer(server,{
 session$setInputs(dates=dates,feed="Local AAPL",frame="Daily",fast=20,slow=50,
   rule="SMA",confirm=FALSE,limit=70,kind="Candlestick",layers=c("SMA","MACD","RSI","Signals"))
 print(output$summary)
 print(subset(series(),Signal!="Hold",select=c(Date,Close,Signal)))
 stopifnot(nrow(series())==127,nzchar(output$plot$src))
 session$setInputs(kind="Line",frame="Weekly",layers="SMA")
 stopifnot(nzchar(output$plot$src))
 session$setInputs(kind="Area",frame="Monthly",fast=3,slow=6,layers=character(0))
 stopifnot(nrow(series())==6,nzchar(output$plot$src))
})
cat("Checks passed\n")
