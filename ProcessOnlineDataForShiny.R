library(data.table)
library(fasttime)
library(openxlsx)
library(zoo)
library(TTR)
library(RODBC)
library(lubridate)

source("C:\\Helios2\\DollarModelOnSwaps.R", encoding = "utf-8")
source("C:\\Helios2\\MatchingAlgorithms.R")
source("C:\\Helios2\\PlotTrades.R")
source("C:\\Helios2\\AdaptiveModels.R")

Sys.setlocale(,"ru_RU")

SetGlobalOptions <- function() {
  options(stringsAsFactors = FALSE)
  options(digits.secs = 3)
  Sys.setenv(tz = "GMT")
}
SetGlobalOptions()

listofassets <- list("NA" = 1, "USD000UTSTOM@CETS" = 2, "SIM6@FORTS" = 3, "SIU6@FORTS" = 4, "SIZ6@FORTS" = 4.1, "SIH7@FORTS" = 4.2, "SIM7@FORTS" = 4.3,
                               "EUR_RUB__TOM@CETS" = 5, "EUM6@FORTS" = 6, "EUU6@FORTS" = 7, "EUZ6@FORTS" = 7.1, "EUH7@FORTS" = 7.2,
                               "SBER@TQBR" = 8, "SRM6@FORTS" = 9, "SRU6@FORTS" = 10, "SRZ6@FORTS" = 10.1,  "SRH7@FORTS" = 10.2,
                               "GAZP@TQBR" = 11, "GZM6@FORTS" = 12, "GZU6@FORTS" = 13,
                               "LKOH@TQBR" = 14, "LKM6@FORTS" = 15, "LKU6@FORTS" = 16,
                               "VTBR@TQBR" = 17, "VBM6@FORTS" = 18, "VBU6@FORTS" = 19,
                               "MXM6@FORTS" = 20, "MXU6@FORTS" = 21, "MXZ6@FORTS" = 21.5,
                               "MMM6@FORTS" = 22, "MMU6@FORTS" = 23, "MMZ6@FORTS" = 23.5,
                               "RIM6@FORTS" = 24, "RIU6@FORTS" = 25,
                               "USD000TODTOM@CETS" = 26, "EUR000TODTOM@CETS" = 27, "SBER@EQRP" = 28)

origin <- as.Date("1970-01-01")
MainGetNextBasis <- function(datestart0, dateend, critdate, nextdate, n, filepath1, filepath2, filepath3, secname1, secname2, secname3, num1, num2, mformula) {
  secname1 <- names(listofassets[listofassets == secname1])
  secname2 <- names(listofassets[listofassets == secname2])
print(secname1)
print(secname2)
  datestart <- as.Date(datestart0 - round(2*(n/748)))
  tab <- ResearchData(datestart, dateend-1, critdate, dateend, n, mformula, filepath1, filepath2, filepath3, secname1, secname2, secname3, num1, num2, nohack = TRUE)
  if (mformula>0) {
    tab <- tab[Date >= as.Date(datestart), ]
    dateendeff <- tab$Date[nrow(tab)]
    lastdiff0 <- tab$diffs[nrow(tab)]
    lastdiff <- lastdiff0 - as.numeric(nextdate - dateendeff)
    print(tail(tab))
    newval <- -round(tab$avstavka1exp[nrow(tab)]*1000*lastdiff/2.5)
	gorval <- GorsandPriceShift(tab, datestart0, dateend, nextdate, critdate)
  } else {
    tab <- tab[Date >= as.Date(datestart), ]
    dateendeff <- tab$Date[nrow(tab)]
    regtab <- FillAdaptiveRegression(tab, 7, 0.5)
    val <- FillRegModelInTabCurDate(regtab, nextdate, critdate)
	print(val)
	print(nextdate)
	print(dateend)
	dateendeff <- tab$Date[nrow(tab)]
  }
  PlotNextBasis(val, dateendeff, nextdate, critdate, dateend, NA)
}
GorsandPriceShift <- function(tab, datestart, dateend, datenext, critdate) {
  tab <- tab[Date >= datestart, ]
  dates <- unique(tab$Date)
  firstval <- tab[Date == dates[1], mean(stavka)]
  meanval <- tab[Date == dates[length(dates)], mean(stavka)]
  contangofactor <- 0.9
  val <- 50000*(firstval - meanval + contangofactor*
      meanval*(as.numeric(datenext) - as.numeric(dateend))/(as.numeric(critdate) - as.numeric(dateend)))  
round(val)	  
}
PlotNextBasis <- function(basisval, dateendeff, nextdate, critdate, dateend, gorval) {
  plot(c(0, 1), c(0, 1), ann = FALSE, bty = 'n', type = "n", xaxt = "n", yaxt = "n")
  text(x = 0.1, y = 0.75, "Брались данные по", cex = 1.3, adj = c(0, 0))
  text(x = 0.7, y = 0.75, dateendeff, cex = 1.3, adj = c(0, 0))
  text(x = 0.1, y = 0.7, "Следующий день после экспирации", cex = 1.3, adj = c(0, 0))
  text(x = 0.7, y = 0.7, critdate, cex = 1.3, adj = c(0, 0))
  text(x = 0.1, y = 0.65, "Следующий торговый день", cex = 1.3, adj = c(0, 0))
  text(x = 0.7, y = 0.65, nextdate, cex = 1.3, adj = c(0, 0))
  text(x = 0.1, y = 0.6, "Базис на", cex = 1.3, adj = c(0, 0), col = "red")
  text(x = 0.7, y = 0.6, dateend, cex = 1.3, adj = c(0, 0), col = "red")
  text(x = 0.1, y = 0.55, "равен", cex = 1.3, adj = c(0, 0), col = "red")
  text(x = 0.7, y = 0.55, basisval, cex = 1.3, adj = c(0, 0), col = "red")
  text(x = 0.1, y = 0.5, "Ориентировочный своп равен", cex = 1.3, adj = c(0, 0), col = "red")
  text(x = 0.7, y = 0.5, round((as.numeric(nextdate - dateend))*(abs(2.5*basisval)/(1000*as.numeric(critdate - nextdate))), 4), cex = 1.3, adj = c(0, 0), col = "red")
  text(x = 0.1, y = 0.45, "Price Shift Горсанда равен", cex = 1.3, adj = c(0, 0), col = "green")
  text(x = 0.7, y = 0.45, gorval, cex = 1.3, adj = c(0, 0), col = "green")
}
MainGetTab <- function(datestart, dateend, critdate, nextdate, n, mformula, filepath1, filepath2, filepath3, secname1, secname2, secname3, spread, num1, num2) {
  secname1 <- names(listofassets[listofassets == secname1])
  secname2 <- names(listofassets[listofassets == secname2])
  secname3 <- names(listofassets[listofassets == secname3])

print(secname1)
print(secname2)
print(secname3)

  mformula <- as.numeric(mformula) 

  datestart0 <-  datestart
  datestart <- as.Date(datestart - round(2*(n/748)))

  tab <- ResearchData(datestart, dateend, critdate, nextdate, n, mformula, filepath1, filepath2, filepath3, secname1, secname2, secname3, num1, num2, nohack = TRUE)

  tab <- tab[Date >= as.Date(datestart0), ]

  if ((mformula == 2) | (mformula == 3)) {
    tab <- ConsiderSpread(tab, spread, mformula-1)
  } else if (mformula == 1) {
    tab[, spreadplusunreal := stavkaexp + spread/2]
    tab[, spreadminusunreal := stavkaexp - spread/2]
  }

  if (mformula == 1) {
    rtab <- (GetTabInfo(tab, "stavka", "stavkaexp"))
  } else if (mformula == 2) {
    rtab <- (GetTabInfo(tab, "avstavka1", "avstavka1exp"))
    for (i in 1:ncol(rtab)) {
      rtab[, i] <- as.character(rtab[, i]) 
    }
   } else if (mformula == 3) {
    rtab <- (GetTabInfo(tab, "avstavka2", "avstavka2exp"))
    for (i in 1:ncol(rtab)) {
      rtab[, i] <- as.character(rtab[, i]) 
    }
   }
rtab
}
GetTabInfo <- function(tab, col1, col2) {
  tab <- as.data.frame(tab)
  dates <- unique(tab$Date)
  
  getFirst <- function(x) {x[1]}
  getLast <- function(x) {x[length(x)]}

  blackfirst <- aggregate(tab[, col1], by = list(tab$Date), FUN = getFirst)
  blacklast <- aggregate(tab[, col1], list(tab$Date), getLast)
  redfirst <- aggregate(tab[, col2], list(tab$Date), getFirst)
  redlast <- aggregate(tab[, col2], list(tab$Date), getLast)
  blueupfirst <- aggregate(tab$spreadplusunreal, list(tab$Date), getFirst)
  blueuplast <- aggregate(tab$spreadplusunreal, list(tab$Date), getLast)
  bluedownfirst <- aggregate(tab$spreadminusunreal, list(tab$Date), getFirst)
  bluedownlast <- aggregate(tab$spreadminusunreal, list(tab$Date), getLast)

data.frame(Date = as.character(as.Date(dates)),
           black.first = blackfirst[, 2],
           black.last = blacklast[, 2],
           red.first = redfirst[, 2],
           red.last = redlast[, 2],
           blue.up.first = blueupfirst[, 2],
           blue.up.last = blueuplast[, 2],
           blue.down.first = bluedownfirst[, 2],
           blue.down.last = bluedownlast[, 2])
}
MainWithDeals <- function(datestart, dateend, critdate, nextdate, n, mformula, filepath1, filepath2, filepath3, secname1, secname2, secname3, spread, num1, num2, portfolio1, portfolio2) {
  secname1 <- names(listofassets[listofassets == secname1])
  secname2 <- names(listofassets[listofassets == secname2])
  secname3 <- names(listofassets[listofassets == secname3])

print(secname1)
print(secname2)
print(secname3)

  mformula <- as.numeric(mformula) 
  mod <- 1000
  weights <- NA
  eps <- NA
  if ((secname1 == "SBER@TQBR") | (secname1 == "GAZP@TQBR") | (secname1 == "LKOH@TQBR") | (secname1 == "VTBR@TQBR")) {
    weights <- c(1, 10)
    eps <- 50 
  }
  if (secname1 == "LKOH@TQBR") {
    mod <- 10
  } else if (secname1 == "VTBR@TQBR") {
    mod <- 100000
  } else if (secname1 == "SBER@TQBR" | secname1 == "GAZP@TQBR"){
    mod <- 100
  }
  if (mformula ==  4) {
    datestart0 <-  datestart
    datestart <- as.Date(datestart - round(2*(n/748)))
    tab <- MainData(datestart, dateend, secname1, secname2, secname3, num1 = num1, num2 = num2, num = n, nextdate = nextdate)
	tab <- tab[Date >= datestart0, ]
    dealshist <- GetDealsFromBaseHistory(portfolio1, portfolio2, datestart, dateend)
    if (nrow(dealshist > 0)) {
      dat <- ProcessDealsFromBaseHistory(dealshist, secname1, secname2, weights, eps)
    }
    tabdeals <- dat$deals
    taborders <- dat$orders
    setkey(tabdeals, "Time")
    setkey(taborders, "Time")
    tabdeals$id <- 1:nrow(tabdeals)
    taborders$id <- 1:nrow(taborders)
    dat <- list(deals = tabdeals, orders = taborders)
    hres <- PrepareDealsFromBase(dat, mod, eps)
    print(tail(hres)) 
  } else {
    if (mformula > 1) {
     # plot(c(0, 1), c(0, 1), ann = FALSE, bty = 'n', type = "n", xaxt = "n", yaxt = "n")
     # text(x = 0.5, y = 0.5, "Для этой модели сделки не отображаются!", cex = 1.6, col = "black")
      tab <- ResearchData(datestart, dateend, critdate, nextdate, n, 3, filepath1, filepath2, filepath, secname1, secname2, secname3, num1, num2)
      dealsnew <- GetDealsFromBase(portfolio1, portfolio2, datestart, dateend)
      dealshist <- GetDealsFromBaseHistory(portfolio1, portfolio2, datestart, dateend)
      if (nrow(dealsnew) > 0) {
        datnew <- ProcessDealsFromBase(dealsnew, secname1, secname2, weights, eps)
      }
      if (nrow(dealshist > 0)) {
        dathist <- ProcessDealsFromBaseHistory(dealshist, secname1, secname2, weights, eps)
      }
      if (nrow(dealsnew) == 0 & nrow(dealshist) == 0) {
        stop("Нет сделок за этот период")
      } else  if (nrow(dealsnew) == 0){
        dat <- dathist
      } else if (nrow(dealshist) == 0) {
        dat <- datnew
      } else {
        tabdeals <- rbind(datnew$deals, dathist$deals)
        taborders <- rbind(datnew$orders, dathist$orders)
        setkey(tabdeals, "Time")
        setkey(taborders, "Time")
        tabdeals$id <- 1:nrow(tabdeals)
        taborders$id <- 1:nrow(taborders)
        dat <- list(deals = tabdeals, orders = taborders)
      }	
      hres <- PrepareDealsFromBase(dat, mod, eps)
      print(names(hres))
      hres[, stavkadeals := 100*365*(si.Price - mod*usd.Price)/(mod*usd.Price)]
	  hres$stavka <- NULL
	  tab[, stavka := 100*365*(si.close - mod*dol.close)/(mod*dol.close*newdiffs)]
	  print(head(hres))
      DoublePlotWithDealsThirdModel(tab, hres)      
    } else {
      tab <- ResearchData(datestart, dateend, critdate, nextdate, n, mformula, filepath1, filepath2, filepath, secname1, secname2, secname3, num1, num2)
      tab[, spreadplusunreal := stavkaexp + spread/2]
      tab[, spreadminusunreal := stavkaexp - spread/2]
      dealsnew <- GetDealsFromBase(portfolio1, portfolio2, datestart, dateend)
      dealshist <- GetDealsFromBaseHistory(portfolio1, portfolio2, datestart, dateend)
      if (nrow(dealsnew) > 0) {
        datnew <- ProcessDealsFromBase(dealsnew, secname1, secname2, weights, eps)
      }
      if (nrow(dealshist > 0)) {
        dathist <- ProcessDealsFromBaseHistory(dealshist, secname1, secname2, weights, eps)
      }
      if (nrow(dealsnew) == 0 & nrow(dealshist) == 0) {
        stop("No deals")
      } else  if (nrow(dealsnew) == 0){
        dat <- dathist
      } else if (nrow(dealshist) == 0) {
        dat <- datnew
      } else {
        tabdeals <- rbind(datnew$deals, dathist$deals)
        taborders <- rbind(datnew$orders, dathist$orders)
        setkey(tabdeals, "Time")
        setkey(taborders, "Time")
        tabdeals$id <- 1:nrow(tabdeals)
        taborders$id <- 1:nrow(taborders)
        dat <- list(deals = tabdeals, orders = taborders)
      }
      hres <- PrepareDealsFromBase(dat, mod, eps)
      print(tail(hres)) 
      DoublePlotWithDeals(tab, hres)      
    }
  }
}
Main <- function(datestart, dateend, critdate, nextdate, n, mformula, filepath1, filepath2, filepath3, secname1, secname2, secname3, spread, num1, num2) {
  secname1 <- names(listofassets[listofassets == secname1])
  secname2 <- names(listofassets[listofassets == secname2])
  secname3 <- names(listofassets[listofassets == secname3])

print(secname1)
print(secname2)
print(secname3)

  mformula <- as.numeric(mformula) 

  datestart0 <-  datestart
  datestart <- as.Date(datestart - round(2*(n/748)))

  if (mformula < 3) {
    tab <- ResearchData(datestart, dateend, critdate, nextdate, n, mformula, filepath1, filepath2, filepath, secname1, secname2, secname3, num1, num2)
    if (secname3 %in% c("USD000TODTOM@CETS", "EUR000TODTOM@CETS")) {
      tabswap <- GetAllSwaps(datestart0, dateend, filepath3, secname3)
    }
 
    tab <- tab[Date >= as.Date(datestart0), ]

    if ((mformula == 2) | (mformula == 3)) {
      tab <- ConsiderSpread(tab, spread, mformula-1)
    } else if (mformula == 1) {
      tab[, spreadplusunreal := stavkaexp + spread/2]
      tab[, spreadminusunreal := stavkaexp - spread/2]
    }
    if (secname3 %in% c("USD000TODTOM@CETS", "EUR000TODTOM@CETS")) {
      names(tabswap) <- paste("swap", names(tabswap), sep = ".")
      tabswap <- as.data.table(tabswap)
      setkey(tabswap, "swap.Time")
      setkey(tab, "Time")
      tab <- tab[tabswap, nomatch = 0]
      tab$swap.close <- tab$swap.close/(abs(tab$newdiffs - tab$diffs))
      if (mformula == 3) {
        tab$swap.close <- tab$swap.close*100*365/tab$dol.close
      } else if (mformula == 1) {
        tab$swap.close <- tab$swap.close*tab$newdiffs
      }
    }
    if (mformula == 2) {
      DoublePlotWithSpread(tab, "avstavka1", "avstavka1exp", mformula, TRUE)
    } else if (mformula == 3) {
      DoublePlotWithSpread(tab, "avstavka2", "avstavka2exp", mformula, TRUE)
    } else if (mformula == 1) {
      DoublePlotWithSpread(tab, "stavka", "stavkaexp", mformula, TRUE)
    }
  } else {
    tab <- MainData(datestart, dateend, secname1, secname2, secname3, num1 = num1, num2 = num2, num = n, nextdate = nextdate)
	tab <- tab[Date >= datestart0, ]
	tab[, id := 1:nrow(tab)]
	datetab <- as.data.frame(tab[, head(id, 1), by = list(Date)])
	limvec <- c(min(tab$newmodel, tab$newstavka), max(tab$newmodel, tab$newstavka))
	
#	 plot(1:1000, 1:1000, xaxt = "n")
	plot(1:nrow(tab), tab$newstavka, main = paste("Stavka from ", min(tab$Date), " till", max(tab$Date)), ylim = limvec, xaxt = "n")
#    vec <- tab$newstavka
#    names(vec) <- c()
#	print(head(vec))
#	vec <- 10*(1:nrow(tab))/nrow(tab)
#	plot(1:nrow(tab), vec, xaxt = "n")
#	labels <- rep("hrusha", 10)	
	 axis(side = 1, labels = FALSE)
 #   text(seq(100, 10000, 1000), par("usr")[1], srt = 45, adj = 1, labels = labels[1:10], xpd = TRUE)
#return(1)
    lines(tab$newmodel, col = "red")
	axis(side = 1, labels = FALSE)
	labels <- character(nrow(datetab))
	xticks <- numeric(nrow(datetab))
    for (j in 1:nrow(datetab)) {
	  labels[j] <- as.character(datetab[j, 1])
	  xticks[j] <- datetab[j, 2]
	  if (as.POSIXlt(datetab[j, 1])$wday == 1) {
        abline(v = datetab[j, 2], col = "yellow")
#	    print(as.POSIXlt(datetab[j, 1])$wday)
		mtext(labels[j], 1, line = 0, at = xticks[j])
      } else {
        abline(v = datetab[j, 2], col = "blue")
	  }
	  #if (j %% 5 == 0) {
  	  #  mtext(labels[j], 1, line = 0, at = xticks[j])
	  #}
    }
#	print(xticks)
#	print(labels)
#	text(xticks, par("usr")[1] - 0.25, srt = 45, adj = 1, labels = labels, xpd = TRUE)
 #   text(seq(100, 1000, 100), par("usr")[1], srt = 45, adj = 1, labels = labels[1:10], xpd = TRUE)
#	mtext(1, text = "Hrusha", line = 500)
  }
 }
CalculateDeviations <- function(tab, modelnum) {
  if (modelnum == 1) {
    col1 <- "stavka"
    col2 <- "stavkaexp"
  } else if (modelnum == 2) {
    col1 <- "stavka"
    col2 <- "avstavka1expreal"
  } else if (modelnum == 3) {
    col1 <- "stavka"
    col2 <- "avstavka2expreal"
  }

  deviations <- (tab[, col1, with = FALSE][[1]] - tab[, col2, with = FALSE][[1]])
  devplus <- max(deviations)
  devminus <- -min(deviations)
c(round(devminus*1000/2.5), round(devplus*1000/2.5))
}
GetAllSwaps <- function(datestart, dateend, filepath, secname) {
  tabswap <- GetCleanData("spot", secname, datestart = datestart, dateend = dateend,
                          storage.path = "\\\\192.168.1.204\\share\\People\\Алексей", candletype = "Data", timelen = 1)
  if ((filepath != "NA") & (dateend == Sys.Date())) {
    tab1 <- ProcessOneSecurity(filepath, substr(secname, 1, 1))
    tab1 <- data.frame(Time = tab1$Time, bid = tab1$Bid, ask = tab1$Ask, date = as.Date(tab1$Time), close = (tab1$Bid + tab1$Ask)/2)
    tab <- rbind(tab1, tabswap)
  } else {
    tab <- tabswap
  } 
tab 
}
GetDealsFromBase <- function(portfolio1, portfolio2, datestart, dateend) {
  ch <- odbcConnect("mydata", "reader", "123")
  #constr <-  paste("select [Date], [Time], [SecurityCode], Price, Volume, Side from dbo.DBQuikTrades114 (nolock) where Portfolio =", portfolio1,
  #                 "or Portfolio =", portfolio2, "order by [Time]")
#  constr <- gsub("@d1", datestart, constr)
#  constr <- gsub("@d2", dateend, constr)
#  constr <- gsub("@p1", portfolio1,  constr)
#  constr <- gsub("@p2", portfolio2,  constr)
#print(constr)
#  tab0 <- sqlQuery(ch, constr)
  
  constr <- "select [Date], [Time], [SecurityCode], Price, Volume, Side, Commission from dbo.DBQuikTrades114 (nolock) where (Portfolio = '@p1'  or Portfolio = '@p2') 
            and (convert(Date, [Date], 103) >= '@d1') and  (convert(Date, [Date], 103) <= '@d2')"
    constr <- gsub("@d1", datestart, constr)
    constr <- gsub("@d2", dateend, constr)
    constr <- gsub("@p1", portfolio1,  constr)
    constr <- gsub("@p2", portfolio2,  constr)
    tab <- sqlQuery(ch, constr)  
  odbcClose(ch)
tab
}
GetDealsFromBaseHistory <- function(portfolio1, portfolio2, datestart, dateend) {
  ch <- odbcConnect("mydata", "reader", "123")
  constr <- "select [Date], [Security], Price, Volume, Side, Commission from dbo.DBTrades (nolock) where (Portfolio = '@p1'  or Portfolio = '@p2') 
                       and ([Date] >= '@d1') and  ([Date] <= '@d2 23:59:59')"

  constr <- gsub("@d1", datestart, constr)
    constr <- gsub("@d2", dateend, constr)
    constr <- gsub("@p1", portfolio1,  constr)
    constr <- gsub("@p2", portfolio2,  constr)
    tab <- sqlQuery(ch, constr)  

  odbcClose(ch)
tab
}
ProcessDealsFromBaseHistory <- function(tab, sec1, sec2, weights = NA, eps = NA) {
  if (is.na(weights)) {
    weights <- c(1, 1)
  }

  tabmod <- data.frame(Time = as.POSIXct(tab$Date), 
                    Security = tab$Security, Price = tab$Price, Volume = tab$Volume, 
                    Side = tab$Side, Commission = tab$Commission)

  if (nrow(tabmod) == 0) {
    return(tabmod)
  }
  tabmod$Security <- toupper(tabmod$Security)
  tabmod <- as.data.table(tabmod)
  tabmod$Direction <- tabmod$Side
  tabmod[, ":="(Volume = Volume*ifelse(Side == "Buy", 1, -1), Date = as.Date(Time))]
  tabmod$Security <- toupper(tabmod$Security)
  tabmod[Security == sec1, Volume := Volume*weights[1]]
  tabmod[Security == sec2, Volume := Volume*weights[2]]
  tab1 <- tabmod[Security == sec1, ]
  tab2 <- tabmod[Security == sec2, ]
  tab1[, Volume := Volume*weights[1]]
  tab2[, Volume := Volume*weights[2]]
  setkey(tab1, "Time")
  setkey(tab2, "Time")
  tab1[, id := 1:nrow(tab1)]
  tab2[, id := 1:nrow(tab2)]
  if (is.na(eps)) {
    return(list(deals = tab1, orders = tab2))
  } else {
    ###for stocks we need to reverse the data
    return(list(deals = tab2, orders = tab1))
  }

}
ProcessDealsFromBase <- function(tab, sec1, sec2, weights = NA, eps = NA) {
  if (is.na(weights)) {
    weights <- c(1, 1)
  }

  tabmod <- data.frame(Time = as.POSIXct(strptime(paste(tab$Date, tab$Time), "%d.%m.%Y %H:%M:%S")), 
                    Security = tab$SecurityCode, Price = tab$Price, Volume = tab$Volume, 
                    Side = ifelse(tab$Side == "Купля", "Buy", "Sell"), Commission = tab$Commission)
  if (nrow(tabmod) == 0) {
    return(tabmod)
  }
  tabmod$Security <- toupper(tabmod$Security)
  tabmod <- as.data.table(tabmod)
  tabmod$Direction <- tabmod$Side
  tabmod[, ":="(Volume = Volume*ifelse(Side == "Buy", 1, -1), Date = as.Date(Time))]
  sec1short <- strsplit(sec1, '@')[[1]][1]
  sec2short <- strsplit(sec2, '@')[[1]][1]
  tabmod$Security <- toupper(tabmod$Security)
  tabmod[Security == sec1short, Security := sec1] 
  tabmod[Security == sec2short, Security := sec2]
  tabmod[Security == sec1, Volume := Volume*weights[1]]
  tabmod[Security == sec2, Volume := Volume*weights[2]]
  tab1 <- tabmod[Security == sec1, ]
  tab2 <- tabmod[Security == sec2, ]
  tab1[, Volume := Volume*weights[1]]
  tab2[, Volume := Volume*weights[2]]
  setkey(tab1, "Time")
  setkey(tab2, "Time")
  tab1[, id := 1:nrow(tab1)]
  tab2[, id := 1:nrow(tab2)]
  if (is.na(eps)) {
    return(list(deals = tab1, orders = tab2))
  } else {
    ###for stocks we need to reverse the data
    return(list(deals = tab2, orders = tab1))
  }
}
PrepareDealsFromBaseThirdModel <- function(dat, mod) {
  deals1 <- dat$deals
  deals2 <- dat$orders
  deals1 <- EnlargeTab(deals1)
  deals2 <- EnlargeTab(deals2)
  print(head(deals1))
  print(head(deals2))
  
}
PrepareDealsFromBase <- function(dat, mod = 1000, eps = NA) {
#  mod <- num2/num1
#  if (mod != 1000) {
#    weights <- c(100, 10)
#  }
  if (is.na(eps)) {
    deals <- HedgeComparison2(dat)
  } else {
 # print(str(dat))
 #   weights <- c(100, 10)
 #   dat <- list(deals = dat$orders, orders = dat$deals)
    deals <- HedgeComparison2(dat, eps = eps)
  }
  mtab <- GetHedgeDiff(dat, deals)
  print(paste0("mval is ", 100*mtab$val, "%"))
  mtab <- mtab$tab
  if (is.na(eps)) {
    res <- data.frame(Date = mtab$Date, Time = mtab$Time, spotprice = mtab$Price, futprice = mtab$price,
            Side = mtab$Side, Volume = mtab$Volume, diff = mtab$price - mod*mtab$Price)
  } else {
    res <- data.frame(Date = mtab$date, Time = mtab$time, spotprice = mtab$price, futprice = mtab$Price,
            Side = mtab$side, Volume = mtab$volume, diff = mtab$Price - mod*mtab$price)
  }

  res$pos <- cumsum(-res$Volume)
data.table(usd.Time = mtab$Time, usd.Security = mtab$Security, usd.Volume = mtab$Volume,
           usd.Price = res$spotprice, usd.Direction = mtab$Side, usd.Date = mtab$Date,
           usd.hedgeid = mtab$hedgeid, usd.hedgeidmin = mtab$hedgeidmin,
           si.Time = mtab$time, si.Security = mtab$security, si.Volume = mtab$volume,
           si.Price = res$futprice, si.Direction = mtab$side, si.Date = mtab$date,
           si.id = mtab$id, diff = res$diff, stavka = res$futprice/mod - res$spotprice,
           deltatime = as.numeric(mtab$time) - as.numeric(mtab$Time))
}
HackModeFun <- function(secname1, secname2) {
  if (secname1 %in% c("USD000UTSTOM@CETS", "EUR_RUB__TOM@CETS") &
      secname2 %in% c("SIM6@FORTS", "SIU6@FORTS", "SIZ6@FORTS", "SIH7@FORTS", "SIM7@FORTS")) {
    return(TRUE)
  } else {
    return(FALSE)
  }
}
ResearchData <- function(datestart, dateend, critdate, nextdate, n, mformula, filepath1, filepath2, filepath, secname1, secname2, secname3, num1, num2, nohack = FALSE) {
  if ((filepath1 != "NA") & (dateend == Sys.Date())) {
    tab1 <- ProcessOneSecurity(filepath1, substr(secname1, 1, 1))
    tab2 <- ProcessOneSecurity(filepath2, substr(secname2, 1, 1))
    tabnew <- JoinTabsForTwoSecurities(tab1, tab2, num1, num2)
  }
  
  tabold <- FillStavkaTab(datestart, dateend, spotsec = secname1, futsec = secname2, candletype = "Data", num1 = num1, num2 = num2)
  if ((filepath1 != "NA") & (dateend == Sys.Date())) {
    tab <- rbind(tabold, tabnew)
  } else {
    tab <- tabold
  }
  setkey(tab, "Time")
  tab <- PrepareModel(tab, critdate, nextdate)
  tab[Date == as.Date("2016-09-02"), newdiffs := newdiffs - 1]
  tab[Date == as.Date("2016-10-07"), newdiffs := newdiffs - 1]
  tab[Date == as.Date("2016-11-03"), newdiffs := newdiffs - 1]
  tab[Date == as.Date("2016-11-10"), newdiffs := newdiffs - 1]
  tab[Date == as.Date("2016-11-23"), newdiffs := newdiffs - 1]
  tab[Date == as.Date("2016-12-23"), newdiffs := newdiffs - 1]
  tab[Date == as.Date("2016-12-30"), newdiffs := 66]
  tab[Date == as.Date("2017-01-03"), newdiffs := 66]
  tab[Date == as.Date("2017-01-04"), newdiffs := 66]
  tab[Date == as.Date("2017-01-05"), newdiffs := 66]
  tab[Date == as.Date("2017-01-06"), newdiffs := 66]
  tab[Date == as.Date("2017-01-16"), newdiffs := newdiffs - 1]
  tab[Date == as.Date("2017-02-20"), newdiffs := newdiffs - 1]
  tab[Date == as.Date("2017-02-24"), newdiffs := newdiffs - 3]
    
  tab <- FillAvStavkas(tab) 
  if (mformula == 2) {
    tab <- FillMean(tab, "avstavka1", num = n, mode = "exponential")
    tab <- MakeReal(tab, "avstavka1exp")
  } else if (mformula == 3){
    tab <- FillMean(tab, "avstavka2", num = n, mode = "exponential")
    tab <- MakeReal(tab, "avstavka2exp", withdollar = TRUE)
  } else if (mformula == 1) {
    if (nohack) {
      return(FillMean(tab, "stavka", num = n, mode = "exponential"))
    } 
    if (!HackModeFun(secname1, secname2)) {
      tab <- FillMean(tab, "stavka", num = n, mode = "exponential")
    } else {
      tab <- FillMean(tab, "avstavka1", num = n, mode = "exponential")
      tab <- MakeReal(tab, "avstavka1exp")
      tab[, stavkaexp := avstavka1expreal]  
    }
  } else if (mformula == -1) {  
    return(tab)
  }
tab
}
ConsiderSpread <- function(tab, spread = 0.0025*19, modelnum = 1) {
  tab <- as.data.table(as.data.frame(tab))
  if (modelnum == 1) {
    tab[, spreadplus := avstavka1expreal + spread/2]
    tab[, spreadminus := avstavka1expreal - spread/2]
    withdollar <- FALSE
  }
  else {
    tab[, spreadplus := avstavka2expreal + spread/2]
    tab[, spreadminus := avstavka2expreal - spread/2]
    withdollar <- TRUE
  }
  tab <- MakeUnReal(tab, "spreadplus", withdollar)
  tab <- MakeUnReal(tab, "spreadminus", withdollar)
  if (withdollar) {
    multip <- 100*365
    tab[, spreadplusunreal := multip*spreadplusunreal]
    tab[, spreadminusunreal := multip*spreadminusunreal]
    tab[, avstavka2 := multip*avstavka2]
    tab[, avstavka2exp := multip*avstavka2exp]
  }
tab
}
MakeUnReal <- function(tab, colname, withdollar = FALSE) {
  tab <- as.data.table(as.data.frame(tab))
  if (!withdollar) {
    tab[, paste0(colname, "unreal") := tab[, colname, with = FALSE]/tab$newdiffs, with = FALSE]
  } else {
    tab[, paste0(colname, "unreal") := tab[, colname, with = FALSE]/(tab$newdiffs*tab$dol.close), with = FALSE]
  }
tab
}
DoublePlotWithDealsThirdModel <- function(tab, dealss) {
  tab <- as.data.table(as.data.frame(tab))
  tab$lintrend <- NULL
  tab <- na.omit(tab)
  tab[, id := 1:nrow(tab)]
#  print("ready to plot")
  print(head(tab))
  tab[, Time := as.POSIXct(round(Time, units = "mins"))]
  dealss$Time <- as.POSIXct(round(as.POSIXct(dealss$usd.Time), units = "mins"))
  print(head(dealss))
  setkey(tab, "Time")
  setkey(dealss, "Time")
  greattab <- dealss[tab, nomatch = 0]
 print("before")
 print(head(greattab))
 print(tail(greattab))

 # greattab <- MakeReal(greattab, "i.stavka", withdollar = TRUE)
 greattab[, stavkadeals := stavkadeals/(newdiffs)]
#print("after") 
# print(head(greattab))
# print(tail(greattab))

print(summary(tab))
print(summary(greattab)) 
  limvec <- c(min(tab$stavka, greattab$stavkadeals), max(tab$stavka, greattab$stavkadeals))
 # print(limvec)
  plot(1:nrow(tab), tab$stavka, ylim = limvec)
  for (k in 1:nrow(greattab)) {
    if (greattab$si.Direction[k] == "Buy") {
        points(greattab$id[k], greattab$stavkadeals[k], col = "green", bg = "green", pch = 24, cex = 1)
      } else {
        points(greattab$id[k], greattab$stavkadeals[k], col = "red", bg = "red", pch = 25, cex = 1)
      }
  }
 datetab <- aggregate(tab$id, list(tab$Date), function(x) {x[1]})
  for (k in 1:nrow(datetab)) {
      abline(v = datetab[k, 2], col = "green")
      if (as.POSIXlt(datetab[k, 1])$wday == 1) {
        abline(v = datetab[k, 2], col = "purple")
      }
  }
}
DoublePlotWithDeals <- function(tab, dealss) {
  tab <- as.data.table(as.data.frame(tab))
  tab$lintrend <- NULL
  tab <- na.omit(tab)
  tab[, id := 1:nrow(tab)]
  limvec <- c(min(tab$stavka, dealss$stavka), max(tab$stavka, dealss$stavka))
  dealss$Time <- as.POSIXct(round(dealss$usd.Time, units = "mins"))
  setkey(tab, "Time")
  setkey(dealss, "Time")
  greattab <- dealss[tab, nomatch = 0]

  plot(1:nrow(tab), tab$stavka, ylim = limvec)
  for (k in 1:nrow(greattab)) {
    if (greattab$si.Direction[k] == "Buy") {
        points(greattab$id[k], greattab$i.stavka[k], col = "green", bg = "green", pch = 24, cex = 1)
      } else {
        points(greattab$id[k], greattab$i.stavka[k], col = "red", bg = "red", pch = 25, cex = 1)
      }
  }
 datetab <- aggregate(tab$id, list(tab$Date), function(x) {x[1]})
  for (k in 1:nrow(datetab)) {
      abline(v = datetab[k, 2], col = "green")
      if (as.POSIXlt(datetab[k, 1])$wday == 1) {
        abline(v = datetab[k, 2], col = "purple")
      }
  }
}
DoublePlotWithDealsComparison <- function(tab, deals1, deals2) {
  tab <- as.data.table(as.data.frame(tab))
  deals1 <- as.data.table(as.data.frame(deals1))
  deals2 <- as.data.table(as.data.frame(deals2))
  tab$lintrend <- NULL
  tab <- na.omit(tab)
  tab[, id := 1:nrow(tab)]
  limvec <- c(min(tab$stavka, deals1$stavka, deals2$stavka), max(tab$stavka, deals1$stavka, deals2$stavka))
  deals1$Time <- as.POSIXct(round(as.POSIXct(deals1$Time), units = "mins"))
  deals2$Time <- as.POSIXct(round(as.POSIXct(deals2$Time), units = "mins"))
  setkey(tab, "Time")
  setkey(deals1, "Time")
  setkey(deals2, "Time")
  greattab1 <- deals1[tab, nomatch = 0]
  greattab2 <- deals2[tab, nomatch = 0]

  plot(1:nrow(tab), tab$stavka, ylim = limvec, type = "l")
  for (k in 1:nrow(greattab1)) {
    if (greattab1$si.Direction[k] == "Buy") {
        points(greattab1$id[k], greattab1$i.stavka[k], col = "green", pch = 24, cex = 1)
      } else {
        points(greattab1$id[k], greattab1$i.stavka[k], col = "green", pch = 25, cex = 1)
      }
  }
  for (k in 1:nrow(greattab2)) {
    if (greattab2$si.Direction[k] == "Buy") {
        points(greattab2$id[k], greattab2$i.stavka[k], col = "red", pch = 24, cex = 1)
      } else {
        points(greattab2$id[k], greattab2$i.stavka[k], col = "red", pch = 25, cex = 1)
      }
  }

 datetab <- aggregate(tab$id, list(tab$Date), function(x) {x[1]})
  for (k in 1:nrow(datetab)) {
      abline(v = datetab[k, 2], col = "green")
      if (as.POSIXlt(datetab[k, 1])$wday == 1) {
        abline(v = datetab[k, 2], col = "purple")
      }
  }

}
DoublePlotWithSpread <- function(tab, col1, col2, modelnum, withspread = FALSE) {
  deviations <- CalculateDeviations(tab, modelnum)
  devstr <- paste("Макс. отклонение вверх в ш.ц. = ", deviations[1], 
                  ",     макс. отклонение вниз в ш.ц. = ", deviations[2])  

  tab <- as.data.table(as.data.frame(tab))
  tab$lintrend <- NULL
  tab <- na.omit(tab)
  lasttime <- tab$Time[nrow(tab)]
  tab[, id := 1:nrow(tab)]
  if (withspread) {
    limvec <- c(min(tab$spreadminusunreal, tab[, col1, with = FALSE][[1]]), max(tab$spreadplusunreal, tab[, col1, with = FALSE][[1]]))
  } else {
    limvec <- c(min(tab[, col1, with = FALSE][[1]]), max(tab[, col1, with = FALSE][[1]]))
  }
  plot(1:nrow(tab), tab[, col1, with = FALSE][[1]], ylim = limvec, type = "l", main = paste("Данные по", lasttime),
       xlab = devstr)
  points(1:nrow(tab), tab[, col2, with = FALSE][[1]], col = "red")

  if (withspread) {
    points(1:nrow(tab), tab$spreadplusunreal, col = "blue")
    points(1:nrow(tab), tab$spreadminusunreal, col = "blue")
  }

  datetab <- aggregate(tab$id, list(tab$Date), function(x) {x[1]})
  for (k in 1:nrow(datetab)) {
      abline(v = datetab[k, 2], col = "green")
      if (as.POSIXlt(datetab[k, 1])$wday == 1) {
        abline(v = datetab[k, 2], col = "purple")
      }
  }
  if ("swap.close" %in% names(tab)) {
    points(1:nrow(tab), tab$swap.close, col = "brown") 
  }
}
ProcessOneSecurity <- function(storage.path, security, critvolume = 50) {
  tab <- GetPureDataFromExcel(storage.path)
  tab <- ProcessPureDataFromQuik(tab, security)
  FromTradesToMinutes(tab, critvolume = critvolume)
}
JoinTabsForTwoSecurities <- function(tab1, tab2, num1, num2) {
  tab <- data.table(Time = tab1$Time, dol.bid = tab1$Bid, dol.ask = tab1$Ask, dol.date = as.Date(tab1$Time), dol.close = (tab1$Bid + tab1$Ask)/2,
                    si.bid = tab2$Bid, si.ask = tab2$Ask, si.date = as.Date(tab2$Time), si.close = (tab2$Bid + tab2$Ask)/2)
  tab[, stavkabid := si.bid*num1 - dol.bid*num2]
  tab[, stavkaask := si.ask*num1 - dol.ask*num2]
  tab[, stavka := (stavkabid + stavkaask)/2]
  tab[, Date := as.Date(Time)]
na.omit(tab)
}
GetPureDataFromExcel <- function(storage.path) {
  #conn <- odbcConnectExcel(storage.path)
  #sheetnames <- sqlTables(conn)$TABLE_NAME
  #print(sheetnames)
  #tab <- sqlFetch(conn, sheetnames[1])
  #	odbcClose(conn)
  tab <- read.xlsx(storage.path, "fromquik")
tab
}
ProcessPureDataFromQuik <- function(tab, security) {
  tab <- tab[, c(3:6, 8)]
  names(tab) <- c("Time", "Security", "Price", "Volume", "Direction")
  tab$Time <- as.POSIXct(paste(Sys.Date(), tab$Time))
  minind <- which.min(tab$Time)
  tab <- tab[minind:nrow(tab), ]
  tab <- as.data.table(tab)
  tab <- tab[grepl(security, Security), ]
  dirvec <- (tab$Direction == "Купля")
#####  tab <- tab[Time <= Sys.time(), ]
 tab[, Direction := ifelse(Direction == "Купля", "Buy", "Sell")]
}
FromTradesToMinutes <- function(tab, timetable = data.frame(
	                              start = c("10:15:00", "14:10:00", "19:05:00"),
	                              end = c("13:50:00", "18:40:00", "23:40:00")),
			        critvolume = 50) {
  tab <- as.data.table(as.data.frame(tab))
  setkey(tab, "Time")
  
#  for (i in 1:length(start)) {
#    astart <- as.POSIXct(paste(Sys.Date(), timetable$start[i]))
#    aend <- as.POSIXct(paste(Sys.Date(), timetable$end[i]))
#    if (i == 1) {
#      restab <- tab[Time >= astart & Time <= aend, ]
#    } else {
#      restab <- rbind(restab, tab[Time >= astart & Time <= aend, ])
#    }
#  }
  tab[, timemin := as.POSIXct(round(Time, units = "mins"))]
  setkey(tab, "timemin")
	timetable$start <- as.POSIXct(paste(Sys.Date(), timetable$start))
	timetable$end <- as.POSIXct(paste(Sys.Date(), timetable$end))
	mytimes <- as.POSIXct(numeric(), origin=origin)
	for (j in 1:nrow(timetable)) {
    mystart <- timetable$start[j]
    myend <- timetable$end[j]
    mytimes <- c(mytimes, seq(as.POSIXct(mystart, origin = origin), as.POSIXct(myend, origin = origin), 60))
	}
  mytimes <- data.table(time = as.POSIXct(mytimes, origin = origin))
  setkey(mytimes, "time")
  bigtab <- mytimes[tab]
  setkey(bigtab, "Time")
  buys <- as.vector(sapply(mytimes$time, FUN = "GetPricesByTimeMoment", direction = "Buy", tab = bigtab, critvolume = critvolume))
  sells <- as.vector(sapply(mytimes$time, FUN = "GetPricesByTimeMoment", direction = "Sell", tab = bigtab, critvolume = critvolume))
data.table(Time = mytimes$time, Bid = sells, Ask = buys)
}
GetPricesByTimeMoment <- function(timemoment, direction, tab, critvolume) {
  tabred <- tab[time == timemoment & Direction == direction, ]
  if (nrow(tabred) == 0) {
    return(NA)
  } else {
  	tabred$cumvol <- cumsum(tabred$Volume)
  	if (tabred$cumvol[nrow(tabred)] < critvolume) {
  		ind <- nrow(tabred)
  	} else {
    	ind <- which.max(tabred$cumvol >= critvolume)
  	}
  	tabred <- tabred[1:ind, ]
  	tabred$Volume[nrow(tabred)] <- tabred$Volume[nrow(tabred)] + (critvolume - tabred$cumvol[nrow(tabred)])
    if (tabred$Volume[nrow(tabred)] <= 0) {print(tabred); stop("Nonpositive volume!")}
  	return(tabred[, sum(Volume*Price)/sum(Volume)])
  }
}

#############From Research.R
FillLinearTrend <- function(tab, critdate, alpha1, alpha2) {
  tab[, daysdiff := as.numeric(critdate) - as.numeric(si.date)]
  tab[, lintrend := alpha1*daysdiff + alpha2]
}
DefineDatesStruct <- function(tab, datecrit, datenext) {
  dates <- unique(tab$Date)
  diffs <- as.numeric(datecrit) - as.numeric(dates)
  datestruct <- data.table(dates = dates, diffs = diffs)
  datestruct$newdiffs <- c(datestruct$diffs[2:nrow(datestruct)],
                           as.numeric(datecrit) - as.numeric(datenext))
setkey(na.omit(datestruct), "dates")
}
FillModelInfo <- function(tab, datestruct) {
  tabnew <- tab
  setkey(tabnew, "Date")
tabnew[datestruct]
}
PrepareModel <- function(tab, critdate, nextdate) {
  tab[, Date := si.date]
  tab <- FillLinearTrend(tab, critdate, NA, NA)
  datestruct <- DefineDatesStruct(tab, critdate, nextdate)
  tab <- FillModelInfo(tab, datestruct)
}
FillAvStavkas <- function(traintab) {
  traintab[, avstavka1 := stavka/newdiffs]
  traintab[, avstavka2 := stavka/(newdiffs*dol.close)]
}
FillMean <- function(tab, colname, num, mode = "simple") {
  tab <- as.data.table(as.data.frame(tab))
  if (mode == "simple") {
    tab[, paste0(colname, "simpl") := SMA(tab[, colname, with = FALSE], num), with = FALSE]
  } else if (mode == "exponential") {
    tab[, paste0(colname, "exp") := EMA(tab[, colname, with = FALSE], num), with = FALSE]
  }
tab
}
MakeReal <- function(tab, colname, withdollar = FALSE) {
  tab <- as.data.table(as.data.frame(tab))
  if (!withdollar) {
    tab[, paste0(colname, "real") := tab[, colname, with = FALSE]*tab$newdiffs, with = FALSE]
  } else {
    tab[, paste0(colname, "real") := tab[, colname, with = FALSE]*tab$newdiffs*tab$dol.close, with = FALSE]
  }
tab
}

#############From Old Library Files
FillStavkaTab <- function(datestart, dateend, spotsec = "USD000UTSTOM@CETS", futsec = "SIH6@FORTS",
                          candletype = "1sVol50", mod = 1000, expinfo = NA, type = "spot", num1, num2) {
  if ((candletype == "1mVol50") | (candletype == "Data")) {
    timelen <- 1
  } else {
    timelen <- 60
  }
  tabspot <- GetCleanData("spot", spotsec, datestart = datestart, dateend = dateend,
                          storage.path = "\\\\192.168.1.204\\share\\People\\Алексей", candletype = candletype, timelen = timelen)
  if (type == "fut") {
    tabfut <- GetCleanData("fut", "SI", datestart = datestart, dateend = dateend,
                         storage.path = "\\\\192.168.1.204\\share\\People\\Алексей", candletype = candletype, timelen = timelen, expinfo = expinfo)
  } else if (type == "spot") {
    tabfut <- GetCleanData("spot", futsec, datestart = datestart, dateend = dateend,
                           storage.path = "\\\\192.168.1.204\\share\\People\\Алексей", candletype = candletype, timelen = timelen, expinfo = expinfo)
  }
  tab <- InnerMergeDf(list(dol = tabspot, si = tabfut), "Time")
  tab <- as.data.table(as.data.frame(tab))
  tab[, stavkabid := (si.bid*num1 - dol.bid*num2)]
  tab[, stavkaask := (si.ask*num1 - dol.ask*num2)]
  tab[, stavka := (stavkabid +stavkaask)/2]
  tab[, Date := dol.date]
}

LoadBpFile <- function(file, only.main.session=F, start.time=NULL, end.time=NULL) {
  #df <- read.csv2(file, as.is = TRUE, na.strings="-1")
  df <- fread(file, na.strings = "-1", drop = 4, dec = ',')
  df[, Time := fastPOSIXct(Time, tz = "GMT")]
  date0 <- as.Date(df$Time[1])
  df[, Date := rep(date0, nrow(df))]
  if(only.main.session)
  {
    # only main session = T => use 10:00-18:45
    dates <- df$Date
    df <- df[dates + hm("10:00") <= df$Time &
               df$Time < dates + hm("18:45"),  ]
  }
  else if(!is.null(start.time)){
    # only main session = F and start.time != NULL => use [start.time - end.time]
    dates <- df$Date
    df <- as.data.frame(df)
    df <- df[dates + hms(start.time) <= df$Time &
               df$Time <= dates + hms(end.time),  ]
    df <- as.data.table(df)
  }
  df[, Bid := as.numeric(sub(',', '.', Bid))]
  df[, Ask := as.numeric(sub(',', '.', Ask))]
  df[, Close := (Bid + Ask)/2]
df
}

# take some bid-ask data from storage [one day], use hh:mm for specific time period
LoadBpDay <- function(instrument, date, candle.type="1m", only.main.session=F, start.time=NULL, end.time=NULL, storage.path=file.path("//192.168.1.12","historical_data", "PLAZA","bp")) {
  dir <- file.path(storage.path, candle.type, instrument)
  file <- list.files(dir, pattern=as.character(date, "%Y_%m_%d"))
  if(length(file)==0)print(paste0(instrument,"!: ",as.character(date, "%Y_%m_%d")," not found"))
  if (length(file) > 0) {
    ticks <- LoadBpFile(file.path(dir, file), only.main.session, start.time, end.time)
  } else {
    ticks <- CreateBp()
  }
  ticks
}

# download bid-ask data from local storage [start.date,end.date]
LoadBp <- function(instrument, start.date, end.date, candle.type="1m", only.main.session=F, start.time=NULL, end.time=NULL, storage.path=file.path("//192.168.1.12","historical_data", "PLAZA","bp")) {
	SetGlobalOptions()
  start.date <- as.Date(start.date, origin=origin)
  end.date <- as.Date(end.date, origin=origin)
  as.data.table(
    do.call(
      rbind, lapply(as.Date(start.date:end.date, origin=origin), function(date) {
        LoadBpDay(instrument, date, candle.type, only.main.session, start.time, end.time, storage.path)
      })
    )
  )
}
CreateBp <- function() {
  data.frame(
    Time=as.POSIXct(numeric(), origin=origin),
    Bid=numeric(),
    Ask=numeric(),
    Date=as.Date(numeric(), origin=origin),
    Close = numeric(),
    stringsAsFactors = FALSE
  )
}
GetCleanData <- function(type, instr, expinfo = NA, datestart = NA, dateend = NA, storage.path, candletype, timelen) {
  if (type == "spot") {
    tab <- as.data.frame(na.omit(LoadBp(instr, datestart, dateend, storage.path = storage.path, candle.type = candletype)))
  } else if (type == "fut") {
  	if (is.na(expinfo)) {
  	  stop("expinfo is not provided!")
  	}
  	expinfo$fullname <- paste0(instr, expinfo$shortname, "@FORTS")
  	tab <- as.data.frame(na.omit(LoadBpVarInstrs(storage = storage.path, candletype = candletype, expinfo = expinfo)))
  }
    #we check whether we need to get data from Finam (from 2017-03-20 to 2017-03-28)
	finamdate1 <- as.Date("2017-03-20")
	finamdate2 <- as.Date("2017-03-28")
	tab <- as.data.table(tab)
	if ((datestart <= finamdate2) & (dateend >= finamdate1)) {
	  print(names(tab))
	  print("old data")
	  print(unique(tab$Date))
	  tab <- tab[(Date < finamdate1) | (Date > finamdate2), ]
	  print("parsed old data")
	  print(unique(tab$Date))
	  print("downloading finam data")
	  if (substr(instr, 1, 2) == "SI") {
	    tabfinam <- fread("\\\\192.168.1.204\\share\\People\\Алексей\\FinamData\\SPFB.Si-6.17_170320_170328.txt", sep = ';')
	  } else if (substr(instr, 1, 3) == "USD") {
	    tabfinam <- fread("\\\\192.168.1.204\\share\\People\\Алексей\\FinamData\\USD000UTSTOM_170320_170328.txt", sep = ';')
	  } else {
	    stop("Data from Finam is not downloaded! Please download Finam data!")
	  }
	  names(tabfinam) <- c("DATE", "TIME", "OPEN", "LOW", "HIGH", "CLOSE", "VOL")
	  tabfinam[, Time := fastPOSIXct(strptime(paste(DATE, TIME), format = "%Y%m%d %H:%M:%S"))]
	  tabfinam[, Date := as.Date(Time)]
	  tabfinam <- data.table(Time = tabfinam$Time, Bid = tabfinam$CLOSE, Ask = tabfinam$CLOSE, Date = as.Date(tabfinam$Time), Close = tabfinam$CLOSE)
	  tab <- rbind(tab, tabfinam)
	  setkey(tab, "Time")
	}
	tab <- as.data.frame(tab)
	names(tab) <- tolower(names(tab))
	names(tab)[1] <- "Time"
	mask <- MaskByTime(tab, c("10:15:00", "14:15:00", "19:05:00"), c("13:45:00", "18:35:00", "23:40:00"), tz = "GMT")
	tab <- tab[mask>0, ]
	print("mask chosen")
	ind1 <- Purify2(tab, 15*timelen, strname = "")
	if (length(ind1) > 0) {tab <- tab[-ind1, ]}
tab
}
# return merdged df
InnerMergeDf <- function(list.df, key){
	# key is the name of the key-value
	# return merdge df
  df.start <- as.data.table(list.df[[1]])
  if (is.null(df.start[, key])) {
    stop("data.frame N1 does not have the key column!")
  }
  setkey(df.start, "Time")
  if (length(list.df) > 1) {
    for (i in 2:length(list.df)) {
      print(i)
      df.next <- as.data.table(list.df[[i]])
      setkey(df.next, "Time")
      if (is.null(df.start[, key])) {
        stop(paste0("data.frame ", i, " does not have time column!"))
      }
#      ind.start <- df.start[, key] %in% df.next[, key]
#      ind.next <- df.next[, key] %in% df.start[, key]
#      df.start <- cbind(df.start[ind.start, ], df.next[ind.next, ])
       df.start <- df.start[df.next, nomatch = 0]
    }
  }
  i <- 1
  j <- 2
  while (j<=ncol(df.start)) {
    print(c(i, j))
    df.next <- list.df[[i]]
    modnames <- names(df.next)
    modnames <- modnames[modnames != key]
    for (aname in modnames) {
      names(df.start)[j] <- paste0(names(list.df[i]), ".", aname)
      j <- j + 1
    }
#    for (k in 1:ncol(df.next)) {
#      print(k)
#      names(df.start)[j] <- paste0(names(list.df[i]), ".", names(df.next)[k])
#      j <- j + 1
#    }
    i <- i + 1
  }

  df.start
}
MaskByTime <- function(df, start, end, close.every.day=T, days=NULL, tz="UTC") {
  # return mask-vector consists of {0,1,2} where
  # 0 - sleep, 1 - work, 2 - close position on this candle, bitch!
	if (length(start) != length(end)) {
		stop("Error in mask.by.time: length of start and end are not equal!")
	}
	if (is.null(df$Date)) {
		df$Date <- as.Date(df$Time, origin=origin)
	}
	if (is.null(days)) {
	  days <- unique(df$Date)
	}

  mask <- rep(0, nrow(df))
  for (i in 1:length(start)) {
  	start.val <- start[i]
  	end.val <- end[i]
  	if (is.na(tz)) {
    mask[(df$Time >= as.POSIXct(paste(df$Date, start.val))) &
    					 	(df$Time <= as.POSIXct(paste(df$Date, end.val))) &
    					 	(df$Date %in% days)] <- 1
  	} else {
  	  mask[(df$Time >= as.POSIXct(paste(df$Date, start.val), origin=origin, tz=tz)) &
  	               (df$Time <= as.POSIXct(paste(df$Date, end.val), origin=origin, tz=tz)) &
  	               (df$Date %in% days)] <- 1
  	}
  }

	if (close.every.day) {
			l <- lapply(split(mask, df$Date) ,function(x){
							ind <- max(which(x == 1))
							if(max(x)!=0)
								x[ind] <- 2
							x
						})
			mask <- unsplit(l,df$Date)
	}
  mask
}
Purify2 <- function(tab, len, strname) {
  strname1 <- paste0(strname, "bid")
  strname2 <- paste0(strname, "ask")
  print(strname1)
  print(strname2)
  mymax1 <- rollmaxr(tab[, strname1], len, FALSE)
  mymin1 <- -rollmaxr(-tab[, strname1], len, FALSE)
  mymax2 <- rollmaxr(tab[, strname2], len, FALSE)
  mymin2 <- -rollmaxr(-tab[, strname2], len, FALSE)
  signals <- (mymax1 == mymin1) & (mymax2 == mymin2)
  signals[1:len] <- FALSE
which(signals)
}
KillQuantiles <- function(tab, alpha, strname, len) {
  vec <- rollapplyr(tab[, strname], len, mean, partial = TRUE)
  diff <- tab[, strname] - vec
  quant1 <- as.numeric(quantile(diff, alpha))
  quant2 <- as.numeric(quantile(diff, 1-alpha))
tab[(diff >= quant1) & (diff <= quant2), ]
}
