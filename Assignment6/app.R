# 1. Setup and collection ---------------------------------------------------
packages <- c("shiny","ggplot2","quantmod","gridExtra")
missing_pkgs <- setdiff(packages, rownames(installed.packages()))
if (length(missing_pkgs)) install.packages(missing_pkgs, repos="https://cloud.r-project.org")
library(shiny)
library(ggplot2)
library(quantmod)
library(gridExtra)

# Use unadjusted OHLC consistently within each source. Never splice feeds.
prices <- function(symbol, dates, feed) {
  if (feed == "Yahoo Finance") {
    # Yahoo's upper bound is exclusive. Retain earlier bars for initialization.
    z <- getSymbols(symbol, src="yahoo", from=dates[1]-3650,
                    to=dates[2]+1, auto.assign=FALSE)
    d <- data.frame(Date=as.Date(index(z)), Open=as.numeric(Op(z)),
                    High=as.numeric(Hi(z)), Low=as.numeric(Lo(z)), Close=as.numeric(Cl(z)))
  } else {
    url <- "https://raw.githubusercontent.com/plotly/datasets/master/finance-charts-apple.csv"
    path <- "apple.csv"
    if (feed=="Plotly AAPL") {
      path <- tempfile(fileext=".csv")
      on.exit(unlink(path))
      method <- if (nzchar(Sys.which("curl"))) "curl" else "auto"
      download.file(url,path,method=method,quiet=TRUE,mode="wb")
    }
    d <- read.csv(path)[,1:5]
    names(d) <- c("Date","Open","High","Low","Close")
    d$Date <- as.Date(d$Date)
  }
  keep <- complete.cases(d) & d$Date<=dates[2] & !duplicated(d$Date) &
    d$Low>0 & d$High>=pmax(d$Open,d$Close) & d$Low<=pmin(d$Open,d$Close) &
    is.finite(d$High)
  d <- d[which(keep),]
  d[order(d$Date),]
}

# 2. Collapse trading sessions to bars ending on the last available session.
bars <- function(d, frame) {
  if (frame=="Daily" || !nrow(d)) return(d)
  group <- format(d$Date, if (frame=="Weekly") "%G-%V" else "%Y-%m")
  do.call(rbind,lapply(split(d,group),function(x)
    data.frame(Date=tail(x$Date,1),Open=x$Open[1],High=max(x$High),
               Low=min(x$Low),Close=tail(x$Close,1))))
}

# 3. Indicators. Use the Assignment 5 first-price EMA convention.
ema <- function(x,n) {
  out <- x
  for (i in seq_along(x)[-1]) out[i] <- out[i-1]+2/(n+1)*(x[i]-out[i-1])
  out
}
indicators <- function(d,fast,slow) {
  x <- d$Close
  d$Fast <- as.numeric(SMA(x,fast))
  d$Slow <- as.numeric(SMA(x,slow))
  d$MACD <- ema(x,12)-ema(x,26)
  d$Trigger <- ema(d$MACD,9)
  d$RSI <- as.numeric(RSI(x,14))
  # When both smoothed gains and losses are zero, momentum is neutral.
  d$RSI[is.nan(d$RSI)] <- 50
  d
}

# 4. An event requires a sign change. Repeated bars on the same side hold.
signals <- function(d,rule,confirm,limit) {
  gap <- if (rule=="SMA") d$Fast-d$Slow else d$MACD-d$Trigger
  prev <- c(NA,head(gap,-1))
  buy <- prev<=0 & gap>0
  sell <- prev>=0 & gap<0
  if (rule=="MACD") {
    buy <- buy & d$Close>d$Fast
    sell <- sell & d$Close<d$Fast
  }
  if (confirm) {
    buy <- buy & d$RSI<limit
    sell <- sell & d$RSI>100-limit
  }
  d$Signal <- "Hold"
  d$Signal[which(buy)] <- "Buy"
  d$Signal[which(sell)] <- "Sell"
  d
}

# 5. Shared date scale keeps price, RSI and MACD aligned in separate units.
chart <- function(d,kind,layers,fast,slow) {
  span <- range(d$Date)
  base <- ggplot(d,aes(Date)) + scale_x_date(expand=expansion(mult=.055)) +
    theme_minimal(base_size=12) + theme(panel.grid.minor=element_blank(),
      axis.title.x=element_blank(),legend.position="top",legend.title=element_blank(),
      panel.grid.major=element_line(colour="#E2EAF0"))
  p <- base + labs(y="Price (USD)") + scale_y_continuous(expand=expansion(mult=.14))
  if (kind=="Candlestick") {
    w <- .65*median(as.numeric(diff(d$Date)))
    p <- p + geom_segment(aes(xend=Date,y=Low,yend=High),colour="#40566C") +
      geom_rect(aes(xmin=Date-w/2,xmax=Date+w/2,ymin=pmin(Open,Close),
        ymax=pmax(Open,Close),fill=Close>=Open)) +
      scale_fill_manual(values=c("FALSE"="#C74C48","TRUE"="#008578"),guide="none")
  } else {
    if (kind=="Area") p <- p + geom_ribbon(aes(ymin=min(Low),ymax=Close),fill="#D4EFEB")
    p <- p + geom_line(aes(y=Close),colour="#173955",linewidth=.8)
  }
  if ("SMA" %in% layers) p <- p +
    geom_line(aes(y=Fast,colour="Fast"),na.rm=TRUE,linewidth=.8) +
    geom_line(aes(y=Slow,colour="Slow"),na.rm=TRUE,linewidth=.8) +
    scale_colour_manual(values=c(Fast="#2964C7",Slow="#BB6900"),
                        labels=c(paste("SMA",fast),paste("SMA",slow)))
  if ("Signals" %in% layers) {
    # Hold is implicit on unmarked bars and explicit in the downloadable ledger.
    tag <- function(s,y,v,col) geom_label(data=d[d$Signal==s,],
      aes(y={{y}},label=Signal),vjust=v,fill=col,colour="white",size=3)
    p <- p + tag("Buy",Low,1.2,"#006B59") + tag("Sell",High,-.2,"#AE363F")
    if (tail(d$Signal,1)=="Hold") p <- p + geom_label(data=tail(d,1),
      aes(y=High,label=Signal),vjust=-.25,hjust=.85,size=3,colour="#344E66")
  }
  panels <- list(p)
  if ("RSI" %in% layers) panels <- c(panels,list(base + ylim(0,100) +
    geom_hline(yintercept=c(30,70),linetype=2,colour="#AD6B17") +
    geom_line(aes(y=RSI),colour="#6C4DA4",na.rm=TRUE) + labs(y="RSI (14)")))
  if ("MACD" %in% layers) panels <- c(panels,list(base +
    geom_segment(aes(xend=Date,y=0,yend=MACD-Trigger),colour="#88B8BD") +
    geom_line(aes(y=MACD),colour="#245BC2") +
    geom_line(aes(y=Trigger),colour="#B65A00") + labs(y="MACD")))
  grobs <- lapply(panels,ggplotGrob)
  widths <- do.call(grid::unit.pmax,lapply(grobs,function(g) g$widths))
  grid.arrange(grobs=lapply(grobs,function(g){g$widths <- widths;g}),
               ncol=1,heights=c(3,rep(1.3,length(grobs)-1)))
}

# 6. Interactive controls and reactive outputs --------------------------------
ui <- fluidPage(
  tags$style(HTML("body{color:#15334a;background:#f5f8fa;padding:16px}
    .well{background:white;border:1px solid #d9e4eb} h2,h4{font-weight:700}
    #summary{color:#006958;font-size:18px;font-weight:600;margin:10px 0}
    .btn{color:white;background:#116e68}")),
  h2("Portfolio monitor"),
  sidebarLayout(sidebarPanel(width=3,
    selectInput("feed","Data source",c("Local AAPL","Yahoo Finance","Plotly AAPL")),
    conditionalPanel("input.feed == 'Yahoo Finance'",
                     selectInput("symbol","Ticker",c("AAPL","MSFT","IBM"))),
    dateRangeInput("dates","Trading dates",start="2016-07-01",end="2016-12-31"),
    selectInput("frame","Bar interval",c("Daily","Weekly","Monthly")),
    radioButtons("kind","Chart",c("Candlestick","Line","Area"),inline=TRUE),
    checkboxGroupInput("layers","Display",c("SMA","RSI","MACD","Signals"),
                       selected=c("SMA","RSI","MACD","Signals"),inline=TRUE),
    selectInput("rule","Trading rule",c("SMA crossover"="SMA","MACD + price filter"="MACD")),
    fluidRow(column(6,numericInput("fast","Fast SMA",20,2,199)),
             column(6,numericInput("slow","Slow SMA",50,3,200))),
    checkboxInput("confirm","Filter with RSI",FALSE),
    conditionalPanel("input.confirm",sliderInput("limit","Buy below / sell above complement",
                                                51,90,70)),
    downloadButton("csv","Export bars and signals")),
    mainPanel(width=9,textOutput("summary"),plotOutput("plot",height="625px"),
      p("Green candles close at or above the open. Red candles close below it. Unmarked bars mean Hold when signals are visible."),
      p("RSI guides mark 30 and 70. MACD (12, 26) is blue, its 9-bar signal is orange and vertical strokes show the difference."),
      h4("Recent bars"),tableOutput("recent"))))

server <- function(input,output,session) {
  ticker <- reactive(if (input$feed=="Yahoo Finance") input$symbol else "AAPL")
  raw <- reactive({
    req(input$dates,input$feed,ticker())
    validate(need(input$dates[1]<=input$dates[2],"Choose a valid range."))
    tryCatch(prices(ticker(),input$dates,input$feed),error=function(e)
      validate(need(FALSE,"Download failed. Retry or use Local AAPL with 2016 dates.")))
  })
  series <- reactive({
    req(input$fast,input$slow,input$frame,input$rule)
    a <- input$fast; b <- input$slow
    validate(need(a>=2 && b<=200 && a<b && a==floor(a) && b==floor(b),
                  "Use whole periods with 2 <= fast < slow <= 200."))
    d <- bars(raw(),input$frame)
    validate(need(nrow(d)>=16,"Need 16 historical bars. For local monthly data, use 2016 with periods 3 and 6."))
    validate(need(nrow(d)>b,"Shorten the slow SMA or extend history. For local monthly bars try 3 and 6."))
    d <- signals(indicators(d,a,b),input$rule,input$confirm,input$limit)
    d <- d[d$Date>=input$dates[1],]
    validate(need(nrow(d)>=2,"Select at least two bars. Apple archive covers Feb 2015 to Feb 2017."))
    d
  })
  output$summary <- renderText({
    d <- series()
    sprintf("%s  |  %s  |  %s  |  $%.2f  |  %s  |  %d buys / %d sells",
      ticker(),input$frame,tail(d$Date,1),tail(d$Close,1),tail(d$Signal,1),
      sum(d$Signal=="Buy"),sum(d$Signal=="Sell"))
  })
  output$plot <- renderPlot({
    chart(series(),input$kind,input$layers,input$fast,input$slow)
    invisible(NULL)
  },res=96)
  output$recent <- renderTable({
    d <- tail(series(),5)
    d$Date <- as.character(d$Date)
    d[,c("Date","Close","Fast","Slow","RSI","MACD","Trigger","Signal")]
  },digits=2)
  output$csv <- downloadHandler(function() paste0(ticker(),"-",input$frame,".csv"),
    function(file) write.csv(series(),file,row.names=FALSE))
}
shinyApp(ui,server)
