GetAverageSwaps <- function(datestart, dateend, secname, timestart, timeend) {
  tabswaps <- na.omit(LoadBp(secname, datestart, dateend,
                    candle.type = "Data", start.time = timestart, end.time = timeend,
                    storage.path = "\\\\192.168.1.204\\share\\People\\Алексей"))
  tabswapsgr <- tabswaps[, mean(Close), by = list(Date)]
  tabswapsgr2 <- tabswaps[, mean(Ask-Bid), by = list(Date)]
  tabswapsgr <- data.table(tabswapsgr$Date, tabswapsgr$V1,
                           tabswapsgr2$V1)
  names(tabswapsgr) <- c("Date", "Val", "Spread")
  tabswapsgr[, NumOfSwaps := round(Val/median(Val))]
tabswapsgr
}
IncreaseStavkaBySwaps <- function(tab, tabswaps) {
  tab <- as.data.table(as.data.frame(tab))
  tabswaps <- as.data.table(as.data.frame(tabswaps))
  dates <- unique(tab$Date)
  extradates <- dates[!(dates %in% tabswaps$Date)]
  print(extradates)
  if (length(extradates)>0) {
    tabswaps <- rbind(tabswaps,
                      data.table(Date = extradates,
                                 Val = rep(0, length(extradates)),
                                 Spread = rep(0, length(extradates)),
                                 NumOfSwaps = rep(0, length(extradates))
                                )
                      )
  }
  setkey(tabswaps, "Date")
  tabswaps[, Val := cumsum(Val)]
  setkey(tab, "Date")
  gtab <- tab[tabswaps]
  setkey(gtab, "Time")
  gtab[, newstavkabid := stavkabid + Val]
  gtab[, newstavkaask := stavkaask + Val]
  gtab[, newstavka := stavka + Val]
gtab
}
GetMeanTab <- function(tab) {
  tab[, mean(newstavka), by = list(Date)]
}
AddEmaModel <- function(tab, num) {
  tab[, newmodel := EMA(tab[, newstavka], num)]
}
MainData <- function(datestart, dateend, secname1, secname2, secname3, num1 = 0.001, num2 = 1, num, nextdate = NA) {
  tab <- FillStavkaTab(datestart, dateend, spotsec = secname1, futsec = secname2, candletype = "Data", num1 = num1, num2 = num2)
  if (secname3 %in% c("USD000TODTOM@CETS", "EUR000TODTOM@CETS")) {
  print("1111")
    tabswaps <- GetAverageSwaps(datestart, dateend, secname3,  "10:10:00", "10:15:00")
  } else {
    tabswaps <- GetAverageSwaps(datestart, dateend, secname3,  "10:10:00", "10:15:00")
    tabdol <- tab[, head(dol.close, 1), by = list(Date)]
	dates <- unique(tab$Date)
	datesnext <- c(dates[2:length(dates)], nextdate)
	newdiffs <- as.numeric(datesnext) - as.numeric(dates)
	tabswaps$Val <- 0.9*tabswaps$Val*tabdol$V1*newdiffs/(100*365)
	tabswaps$NumOfSwaps <- newdiffs
	tabswaps$Spread <- 0
  }
  print(tabswaps)
  gtab <- na.omit(IncreaseStavkaBySwaps(tab, tabswaps))
  if (num > 0) {
    gtab <- na.omit(AddEmaModel(gtab, num = num))
  } else {
    gtab[, newmodel := newstavka]
  }
gtab
}