FillAdaptiveRegression <- function(tab, minlen, epsthreshold) {
  dates <- unique(tab$Date)
  if (minlen >= length(dates)) {
    stop("Not enough days for adaptation. Must return a standard linear regression.")
  }
  cumdates <- 1:minlen
  curind <- minlen + 1
#  tab[, id := 1:nrow(tab)]
  restab <- data.frame(Date = as.Date(numeric()), eps = numeric(), changeflag = logical(),
                       intercept = numeric(), slope = numeric())
  while (curind <= length(dates)) {
    #tabprev <- tab[Date %in% as.Date(dates[c(cumdates, curind)]), ]
    tabprev <- tab[Date %in% as.Date(dates[cumdates]), ]
    reg0 <- coef(lm(tabprev[, stavka] ~ tabprev[, newdiffs]))
    r0 <- CalculateRSqrd(tabprev, reg0)
    while (is.na(r0)) {
      cumdates <- c(cumdates[1]-1, cumdates)
      tabprev <- tab[Date %in% as.Date(dates[cumdates]), ]
      reg0 <- coef(lm(tabprev[, stavka] ~ tabprev[, newdiffs]))
      r0 <- CalculateRSqrd(tabprev, reg0)
    }
    cumdatesalt <- c(cumdates[(length(cumdates)-minlen+2):length(cumdates)], curind)
    tabcur <- tab[Date %in% as.Date(dates[cumdatesalt]), ]
    r1 <- CalculateRSqrd(tabcur, reg0)
    print(as.Date(dates[curind]))
    print(c(r0, r1))
    print(cumdates)
    print(cumdatesalt)
    eps <- r1/r0
    if (eps<epsthreshold) {
      cumdates <- cumdatesalt
      changeflag <- TRUE
    } else {
      cumdates <- c(cumdates, curind)
      changeflag <- FALSE
    }
    restab <- rbind(restab, data.frame(Date = as.Date(dates[curind]),
                                       eps = eps,
                                       changeflag = changeflag,
                                       intercept = reg0[1],
                                       slope = reg0[2]))
    curind <- curind + 1
  }
#  val <- as.numeric(reg0[1] + reg0[2]*tabprev$newdiffs[nrow(tabprev)])
#  print(round(val*1000))
  tabprev <- tab[Date %in% as.Date(dates[cumdates]), ]
  reg0 <- coef(lm(tabprev[, stavka] ~ tabprev[, newdiffs]))
#  val <- as.numeric(reg0[1] + reg0[2]*tabprev$newdiffs[nrow(tabprev)])
#  print(round(val*1000))
  restab <- rbind(restab, data.frame(Date = Sys.Date(),
                                     eps = NA,
                                     changeflag = NA,
                                     intercept = reg0[1],
                                     slope = reg0[2]))
restab
}
FillRegModelInTab <- function(tab, regtab) {
  #mystr <- tab[1, ]
  #mystr$Date <- Sys.Date()
  tab <- as.data.table(as.data.frame(tab))
  regtab <- as.data.table(as.data.frame(regtab))
  dates <- unique(regtab$Date)
  tab <- tab[Date %in% dates, ]
  for (adate in dates) {
    regkefs <- regtab[Date == adate, list(intercept, slope)]
    tab[Date == adate, model := regkefs$intercept[1] + regkefs$slope[1]*newdiffs]
    print(tab[Date==adate, model][1])
  }
tab
}
FillRegModelInTabCurDate <- function(regtab, nextdate, critdate) {
  regs <- regtab[nrow(regtab),]
  mynewdiffs <- as.numeric(critdate) - as.numeric(nextdate)
  print(mynewdiffs*regs$slope[1] + regs$intercept[1])
round(1000*(mynewdiffs*regs$slope[1] + regs$intercept[1]))
}
CalculateRSqrd <- function(tab, kefs) {
  tab[, model := kefs[1] + kefs[2]*newdiffs]
  tab[, 1-sum((model-stavka)^2)/sum((stavka - mean(stavka))^2)]
}
