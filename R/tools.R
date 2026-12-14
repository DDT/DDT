require(changepoint)
require(portfolio)

#Normalize a vector to have unit length 1
normalize.vector = function(x) {
    x / norm(as.matrix(x), 'F')
}

#Get log returns of a time series
getLogReturns = function(x) {
    x = as.matrix(x)
    n = nrow(x)
    log(x[2:n, , drop=FALSE] / x[1:(n-1), , drop=FALSE])
}

#Use package changepoint to get change points of a multivariate time series
getcpt = function(mts) {
    mts = as.matrix(mts)
    cpt = apply(mts, 2, function(j) {
        idx = seq_along(j)
        price.smooth.ts = smooth.spline(idx, j)
        price.ts.spline = splinefun(idx, j)
        price.cpt = cpt.mean(price.smooth.ts$y, method="PELT", class=FALSE)
        price.cpt.x = price.cpt
        price.cpt.y = price.ts.spline(price.cpt) 
        return (list(spline.smooth = price.smooth.ts, spline.fun = price.ts.spline,
                cpt.x = price.cpt.x, cpt.y = price.cpt.y))
    })
    return (cpt)
}

plot.mts = function(x, cpt, ylab = "Value", filename, plot.all.cpt = FALSE) {
    x = as.matrix(x)
    if(!missing(filename)) {
        png(paste0(filename, "%03d.png"), width=11, height=8.5, units="in", res = 96)
        on.exit(dev.off())
    }
    p = ncol(x)
    for (page in 1:ceiling(p/4)) {
        par(mfrow=c(2,2))
        startIndex = (page-1) * 4 + 1
        endIndex = min(page*4, p)
        for (j in startIndex:endIndex) {
            price.ts = x[,j]
            plot(price.ts, type='l', col='blue', xlab="Time", ylab=ylab,
                main=colnames(x)[j])
            if(!missing(cpt)) {
                lines(cpt[[j]]$spline.smooth, col='red')
                points(cpt[[j]]$cpt.x, cpt[[j]]$cpt.y, col='green', cex=5, lwd=2)
                if(plot.all.cpt) {
                    for (jj in 1:ncol(x)) {
                        if(jj != j) {
                            cpt.x = cpt[[jj]]$cpt.x
                            points(cpt.x, cpt[[j]]$spline.fun(cpt.x), col='purple',
                                   cex=5, lwd=2)
                        }
                    }
                }
                legend("topright", c(paste(ylab, "ts"), "smoothed ts", "change point"),
                       lty=c(1,1,1), lwd=c(2.5,2.5,2.5), 
                       col=c("blue","red", "green"))
            }
        }
    }
}

sliding.sd = function(x, window.size = 15) {
    n = length(x)
    if (n < window.size) stop("window.size cannot be larger than length of x")
    window.sd = rep(NA, n - window.size + 1)
    for (i in 1:(n - window.size + 1)) {
        startIndex = i
        endIndex = i + window.size - 1
        window.sd[i] = sd(x[startIndex:endIndex], na.rm = TRUE)
    }
    return (window.sd)
}

ccf.matrix = function(mts) {
   mts = as.matrix(mts)
   numSeries = ncol(mts)
   x = matrix(0, numSeries, numSeries)
   diag(x) = 1
   if(numSeries < 2) return (x)
   for (i in 1:(numSeries-1)) {
       for (j in (i+1):numSeries) {
           mts.ccf = ccf(mts[,i], mts[,j], plot=FALSE, na.action=na.pass)$acf[,1,]
           x[j,i] = x[i,j] = mts.ccf[which.max(abs(mts.ccf))]
       }
   }
   return (x)
}

ddt.getAllData = function(symbols) {
    lapply(symbols, function(symbol) {
        url = paste('http://datadriventrading.com/mysql_api.php?symbol=', symbol, '&mode=Get+All+Data&sqlquery=&output=CSV', sep='')
        x = read.csv(url)
        x = x[order(x$unixTS),]
        return (x)
    })
}

ddt.getTodaysData = function(symbols) {
    lapply(symbols, function(symbol) {
        url = paste('http://datadriventrading.com/mysql_api.php?symbol=', symbol, '&mode=Get+Todays+Data&sqlquery=&output=CSV', sep='')
        x = read.csv(url)
        return (x)
    })
}
