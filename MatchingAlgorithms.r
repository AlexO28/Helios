GetBrandNewDeals <- function(portfolio1, portfolio2, datestart, dateend, sec1, sec2, commentpattern1, commentpattern2, timestart, timeend) {
  deals <- GetDealsForMain(portfolio1, portfolio2, datestart, dateend, sec1, sec2, filtered = FALSE,
                           commentpattern1 = commentpattern1, commentpattern2 = commentpattern2, timestart = timestart, timeend = timeend)
  tabdol <- deals$deals
  tabfut <- deals$orders
    
  tabdoltom <- tabdol[grepl("USD000UTSTOM", Security), ]  
  tabdoltod <- tabdol[grepl("USD000000TOD", Security), ]  
  
  
list(tom=tabdoltom, 
     tod=tabdoltod, fut=tabfut)
}
GetTabsForNinthPair <- function(datestart, dateend, port1 = NA, port2 = NA) {
 # if (adate <= as.Date("2016-10-17")) {
 #   dat <- GetBrandNewDeals("MB0177810926", "R0L0LL9", adate, adate, "USD000UTSTOM@CETS", "SIZ6@FORTS", "", "", "00:00:00", "23:59:59")
 # } else {
 #   dat <- GetBrandNewDeals("M20569200011", "R0L0LL9", adate, adate, "USD000UTSTOM@CETS", "SIZ6@FORTS", "", "", "00:00:00", "23:59:59") 
 # }
  dat <- GetBrandNewDeals(port1, port2, datestart, dateend, "USD000UTSTOM@CETS", "SIZ6@FORTS", "", "", "00:00:00", "23:59:59")
  print("received data")
  tabtod <- dat$tod
  tabtom <- dat$tom
  tabfut <- dat$fut
  gtabtod <- EnlargeTab(tabtod)
  gtabtom <- EnlargeTab(tabtom)
  gtabfut <- EnlargeTab(tabfut)
  
  gtabtod$Date <- as.Date(gtabtod$Time)
  gtabtom$Date <- as.Date(gtabtom$Time)
  gtabfut$Date <- as.Date(gtabfut$Time)
  
  dates <- unique(c(gtabtod$Date, gtabtom$Date))
  dates <- dates[order(dates)]
  swaps <- CreateMatchPattern()
  deals <- CreateMatchPattern()
  print(dates)
  fullrel <- 0
  for (adate in dates) {
  print(as.Date(adate))
    if (nrow(gtabtod)>0) {
      hdat <- MatchTabs(gtabtod, gtabtom)
      gtabdol <- hdat$secondnotmatched
	  curswaps <- hdat$matched
    } else {
	  gtabdol <- gtabtom
	  curswaps <- CreateMatchPattern()
	}
	if (nrow(gtabdol)>0) {
      hdat <- MatchTabs(gtabdol, gtabfut)
	  curdeals <- hdat$matched
	  currel <- nrow(hdat$firstnotmatched) + nrow(hdat$secondnotmatched)
	} else {
	  curdeals <- CreateMatchPattern()
	} 
	
	print(head(curdeals))
	print(head(curswaps))
	
	deals <- rbind(deals, curdeals)
	swaps <- rbind(swaps, curswaps)
	fullrel <- fullrel + currel
  }
list(swaps = swaps, deals = deals, rel = fullrel/nrow(deals))
#list(swaps = hdat$matched, deals = hdat2$matched, rel = nrow(hdat2$firstnotmatched) + nrow(hdat2$secondnotmatched))
}
CreateMatchPattern <- function() {
  data.table(Time = as.POSIXct(numeric(), origin = origin),
             Direction = character(),
			 Price = numeric(),
			 Security = character(),
			 Commission = numeric(),
			 Date = as.Date(numeric(), origin = origin),
			 matchedid = numeric(),
			 id = numeric(),
			 TimeNum = numeric(),
			 i.Time = as.POSIXct(numeric(), origin = origin),
			 i.Direction = character(),
			 i.Price = numeric(),
			 i.Security = character(),
			 i.Commission = numeric(),
			 i.Date = as.Date(numeric(), origin = origin),
			 i.id = numeric(),
			 i.TimeNum = numeric())
}
DiminishDeals <- function(tab) {
  tab[, list(Time = head(Time, 1), Direction = head(Direction, 1), Price = mean(Price), Security = head(Security, 1),
             Volume = length(Time), TimeNum = head(TimeNum, 1), 
			 Price2 = mean(i.Price)), by = list(TimeNum)]
}
EnlargeTab <- function(tab) {
  tab <- as.data.table(as.data.frame(tab))
  len <- tab[, sum(abs(Volume))]
  largetab <- data.frame(Time = as.POSIXct(rep(NA, len)),
                         Direction = rep("NA", len),
						 Price = as.numeric(rep(NA, len)),
						 Security = rep("NA", len),
						 Commission = as.numeric(rep(NA, len)))
  id <- 1
  for (j in 1:nrow(tab)) {
    curlen <- abs(tab$Volume[j])
	largetab$Time[id:(id+curlen-1)] <- tab$Time[j]
	largetab$Direction[id:(id+curlen-1)] <- tab$Direction[j]
	largetab$Price[id:(id+curlen-1)] <- tab$Price[j]
	largetab$Security[id:(id+curlen-1)] <- tab$Security[j]
	largetab$Commission[id:(id+curlen-1)] <- tab$Commission[j]
	id <- id + curlen
  }
 largetab
}
MatchTabs <- function(tab1, tab2, timeshift = 0.3) {
  tab1 <- as.data.table(as.data.frame(tab1))
  tab2 <- as.data.table(as.data.frame(tab2))
  tab1[, id := 1:nrow(tab1)]
  tab2[, matchedid := NA]
  tab1[, matchedid := NA]
  tab2[, id := 1:nrow(tab2)]
  tab1[, TimeNum := as.numeric(Time)]
  tab2[, TimeNum := as.numeric(Time)]
  for (j in 1:nrow(tab1)) {
#  j <- 2025
#  if (j==2025) {
#  print(tab1$TimeNum[j] - timeshift)
#  print(tab2$TimeNum[625])
#  print(tab2$TimeNum[625] >= tab1$TimeNum[j] - timeshift)
#  print(tab1[2025, ])
#  print(tab2[625, ])
#  }
 #   inds0 <- which((tab2$TimeNum >= tab1$TimeNum[j] - timeshift))
    inds <- which((tab2$TimeNum >= tab1$TimeNum[j] - timeshift) & (is.na(tab2$matchedid)) & (tab2$Direction != tab1$Direction[j]))
#	if (j == 2025) {
#	print(head(inds0))
#	print(head(inds))
#	}
	if (length(inds)>0) {
	  inds <- inds[1]
	  tab1$matchedid[j] <- inds
	  tab2$matchedid[inds] <- j
	}
 #  if (j >= 2025) {
 #      	print(tab1[2025, ])
 #       print(tab2[625, ])	
 #   stop()
 #   } else {
#print(j)
#	}
  }
  firstnotmatched <- tab1[is.na(matchedid), ]
  secondnotmatched <- tab2[is.na(matchedid), ]
  firstmatched <- tab1[!is.na(matchedid), ]
  secondmatched <- tab2[!is.na(matchedid), ]
  setkey(firstmatched, "id")
  setkey(secondmatched, "matchedid")
list(firstnotmatched = firstnotmatched,
     secondnotmatched = secondnotmatched,
	 matched = firstmatched[secondmatched, nomatch = 0],
	 firstmatched = firstmatched,
	 secondmatched = secondmatched)
}
#taken from ProcessOnlineDataForShiny.R
GetDealsForMain <- function(portfolio1, portfolio2, datestart, dateend, secname1, secname2, weights = NA, eps = NA, filtered = TRUE,
                            commentpattern1 = "", commentpattern2 = "", timestart = "00:00:00", timeend = "23:59:59") {
  dealshist <- GetDealsFromBaseHistorySaule(portfolio1, portfolio2, datestart, dateend)
  print("finished")
  dathist <- ProcessDealsFromBaseHistorySaule(dealshist, secname1, secname2, weights, eps, filtered = filtered, 
                                           commentpattern1 = commentpattern1, commentpattern2 = commentpattern2)
  dealshist <- dathist$deals
  ordershist <- dathist$orders
  if (nrow(dealshist) == 0) {
    stop("Нет сделок за этот период")
  } else {
    tabdeals <- dathist$deals
    taborders <- dathist$orders     
    setkey(tabdeals, "Time")
    setkey(taborders, "Time")
    tabdeals$id <- 1:nrow(tabdeals)
    taborders$id <- 1:nrow(taborders)
    dat <- list(deals = tabdeals, orders = taborders)
  }									   
dat
}
GetDealsFromBaseHistorySaule <- function(portfolio1, portfolio2, datestart, dateend) {
  ch <- odbcConnect("mydata", "reader", "123")
  constr <- "select [Date], [Security], Price, Volume, Side, Commission, Comment from dbo.DBTrades (nolock) where (Portfolio = '@p1'  or Portfolio = '@p2') 
                       and ([Date] >= '@d1') and  ([Date] <= '@d2 23:59:59')"

  constr <- gsub("@d1", datestart, constr)
    constr <- gsub("@d2", dateend, constr)
    constr <- gsub("@p1", portfolio1,  constr)
    constr <- gsub("@p2", portfolio2,  constr)
    print(constr)
    tab <- sqlQuery(ch, constr)  	
  odbcClose(ch)
  if (portfolio1 == "MB0177810692" & portfolio2 == "R0L0LL5" & datestart <= as.Date("2016-09-21") & dateend >= as.Date("2016-09-21")) {
    htab <- fread("C:\\Saule\\LostTrades.csv")
	print(lapply(htab, class))
	print(lapply(tab, class))
	print(htab)
	htab$Date <- as.POSIXct(htab$Date)
    return(rbind(tab, htab))
  } else {
    return(tab)  
  }
}
ProcessDealsFromBaseHistorySaule <- function(tab, sec1, sec2, weights = NA, eps = NA, filtered = TRUE,
                                        commentpattern1 = "", commentpattern2 = "") {
  print("process history")
  if (is.na(weights)) {
    weights <- c(1, 1)
  }
  print(head(tab))
  tabmod <- data.frame(Time = as.POSIXct(tab$Date), 
                    Security = tab$Security, Price = tab$Price, Volume = tab$Volume, 
                    Side = tab$Side, Commission = tab$Commission, Comment = tab$Comment)
  if (nrow(tabmod) == 0) {
    return(tabmod)
  }
  tabmod$Security <- toupper(tabmod$Security)

print(unique(tabmod$Security))
print(summary(tabmod))

  tabmod <- as.data.table(tabmod)
  tabmod$Direction <- tabmod$Side
  tabmod[, ":="(Volume = Volume*ifelse(Side == "Buy", 1, -1), Date = as.Date(Time))]
  
  print(tabmod[Security == "SIZ6@FORTS", sum(Volume)])
  print(tabmod[Security %in% c("USD000UTSTOM@CETS", "USD000000TOD@CETS"), sum(Volume)])  
  
  tabmod$Security <- toupper(tabmod$Security)
  if (filtered) {
    if (sec1 == "USD000UTSTOM@CETS") {
      tabmod[Security == "USD000000TOD@CETS", Security := sec1]
	  tabmod <- tabmod[Security != "USD000TODTOM@CETS", ]
    } else if (sec1 == "EUR_RUB__TOM@CETS") {
      tabmod[Security == "EUR_RUB__TOD@CETS", Security := sec1]
	  tabmod <- tabmod[Security != "EUR000TODTOM@CETS"]
    }
  }
  tabmod[Security == sec1, Volume := Volume*weights[1]]
  if (filtered) {
    if (sec2 == "SI@FORTS" | sec2 == "EU@FORTS") {
      tabmod[grepl(substr(sec2, 1, 2), Security) & grepl("@FORTS", Security), Security := sec2]
    } else {
      tabmod[grepl(substr(sec2, 1, 4), Security), Security := sec2]
    }
  }
  tabmod[Security == sec2, Volume := Volume*weights[2]]
  
  if (filtered == FALSE) {
    if (sec1 == "USD000UTSTOM@CETS") {
      tab1 <- tabmod[Security %in% c("USD000UTSTOM@CETS", "USD000000TOD@CETS", "USD000TODTOM@CETS"), ]
    } else if (sec1 == "EUR_RUB__TOM@CETS") {
      tab1 <- tabmod[Security %in% c("EUR_RUB__TOM@CETS", "EUR_RUB__TOD@CETS", "EUR000TODTOM@CETS")]
    }
	
    if (sec2 == "SI@FORTS" | sec2 == "EU@FORTS") {
      tab2 <- tabmod[grepl(substr(sec2, 1, 2), Security) & grepl("@FORTS", Security), ]
    } else {
      tab2 <- tabmod[grepl(substr(sec2, 1, 4), Security), ]
    }    
  } else {
      tab1zero <- tabmod[grepl(substr(sec1, 1, 5), Security), ]
      tab1swaps <- tab1zero[grepl("EQRP", Security) & Price >= 5 & Price <= 20,]
      tab1 <- tab1zero[!(grepl("EQRP", Security) & Price >= 5 & Price <= 20), ]
      tab1[, Security := sec1]
      tab2 <- tabmod[grepl(substr(sec2, 1, 2), Security), ]
      tab2[, Security := sec2]
  }

  tab1[, Volume := Volume*weights[1]]
  tab2[, Volume := Volume*weights[2]]
    
  tab1$Date <- as.Date(tab1$Time)
  tab2$Date <- as.Date(tab2$Time)

  if (commentpattern1 != "") {    
    tab1 <- tab1[grepl(commentpattern1, Comment), ]
  }
  if (commentpattern2 != "") {
    tab2 <- tab2[commentpattern2 == substr(Comment, 6, 6), ]
  }
  setkey(tab1, "Time")
  setkey(tab2, "Time")
  tab1[, id := 1:nrow(tab1)]
  tab2[, id := 1:nrow(tab2)]
  if (sec1 %in% c("USD000UTSTOM@CETS", "EUR_RUB__TOM@CETS")) {    
    return(list(deals = tab1, orders = tab2))
  } else {
    return(list(deals = tab1, orders = tab2, swaps = tab1swaps))
  }
}