https://cran.r-project.org/web/packages/tseries/
https://cran.r-project.org/web/packages/tseries/refman/tseries.html#plotOHLC

library(tseries)

con <- url("https://finance.yahoo.com")
if(!inherits(try(open(con), silent = TRUE), "try-error")) {
  close(con)
nDays <- 50
  instrument <- "RYKKY"
  start <- strftime(as.POSIXlt(Sys.time() - nDays * 24 * 3600),
                    format="%Y-%m-%d") 
  end <- strftime(as.POSIXlt(Sys.time()), format = "%Y-%m-%d") 
  x <- get.hist.quote(instrument = instrument, start = start, end = end,
                      retclass = "ts")

  plotOHLC(x, ylab = "price", main = instrument)
}

muji<- x
str(muji)
head(muji)
muji<- data.frame(muji)
attach(muji)
x_close<- Close
x_close<- na.omit(x_close)
plot(x_close, type="l")