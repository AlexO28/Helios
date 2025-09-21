PlotAllTrades <- function(tab, hdat) {
  tab <- as.data.table(as.data.frame(tab))
  tabswaps <- DiminishDeals(hdat$swaps)
  deals <- DiminishDeals(hdat$deals)
  tab[, Val := c(Val[1], diff(Val))]
  valtab <- tab[, head(Val, 1), by = list(Date)]
  tabswaps[, Date := as.Date(Time)]
  swaptab <- tabswaps[, sum(Volume*(-Price+Price2))/sum(Volume), by = list(Date)]
  setkey(valtab, "Date")
  setkey(swaptab, "Date")
  bigtab <- swaptab[valtab, ]
  names(bigtab) <- c("Date", "SwapFromDeals", "Swap")
  bigtab[, cumSwap := cumsum(Swap)]
  bigtab[!is.na(SwapFromDeals), Swap := SwapFromDeals]
  setkey(tab, "Date")
  setkey(bigtab, "Date")
  tab <- bigtab[tab]
  tab[, newstavka := stavka + cumSwap]
  deals[, Date := as.Date(Time)]
  setkey(deals, "Date")
  deals <- bigtab[deals, ]
  deals[, dealPrice := Price2/1000 - Price + cumSwap]
  hdeals <- merge(tab, deals, by = "Date", all.y = TRUE, all.x = FALSE, allow.cartesian = TRUE) 
  setkey(tab, "Time")
  setkey(deals, "Time")  
  tab[, id := 1:nrow(tab)]
  datetab <- as.data.frame(tab[, head(id, 1), by = list(Date)])
  #limvec <- c(min(tab$newstavka, deals$dealPrice), max(tab$newstavka, deals$dealPrice))
  limvec <- c(min(tab$newstavka), max(tab$newstavka))
  dimprev <- nrow(deals)
  deals <- deals[dealPrice >= limvec[1] & dealPrice <= limvec[2], ]
  dimcur <- nrow(deals)
    
  fullrel <- 100*(1-(hdat$rel + 1 - dimcur/dimprev))
  print(fullrel)
  
  deals <- tab[deals, roll = TRUE]
  plot(1:nrow(tab), tab$newstavka, main = paste0("Stavka from ", min(tab$Date), " till ", max(tab$Date), " ", round(fullrel, 2), "% of deals are shown"), ylim = limvec, xaxt = "n")
  axis(side = 1, labels = FALSE)
  labels <- character(nrow(datetab))
  xticks <- numeric(nrow(datetab))
  for (k in 1:nrow(deals)) {
    acol <- ifelse(deals$Direction[k] == "Sell", "green", "red")
	pchcode <- ifelse(deals$Direction[k] == "Sell", 24, 25)
#	print(c(deals$id[k], deals$dealPrice[k]))
	points(deals$id[k], deals$dealPrice[k], col = acol, pch = pchcode, bg = acol, cex = 1)
#	abline(v = deals$id[k], col = acol)
  }
  for (j in 1:nrow(datetab)) {
	labels[j] <- as.character(datetab[j, 1])
    xticks[j] <- datetab[j, 2]
	if (as.POSIXlt(datetab[j, 1])$wday == 1) {
      abline(v = datetab[j, 2], col = "yellow")
	  mtext(labels[j], 1, line = 0, at = xticks[j])
    } else {
      abline(v = datetab[j, 2], col = "blue")
	}
  }
}
