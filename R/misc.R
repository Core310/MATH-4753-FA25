#' MyNCurve
#'
#' @param mu mean
#' @param sigma sd
#' @param a input value
#'
#' @returns A graph and list
#' @export
#'
#' @examples myncurve(mu = 10, sigma = 5, a = 6)
myncurve = function(mu, sigma, a) {
  curve(dnorm(x, mean =mu, sd = sigma), xlim = c(mu-3*sigma, mu + 3*sigma))

  xa = seq(mu-3*sigma, a, length = 1000)
  ya = dnorm(xa, mu, sigma)

  polygon(c(mu-3*sigma, xa, a), c(0, ya, 0), col = "red")

  aprob <- round(pnorm(a, mean = mu, sd = sigma), 4)

  list(mu = mu, sigma = sigma, aprob = aprob)
}

#' mysample
#'
#' @param n number of trials
#' @param iter number of iterations
#' @param time time to flip between iters
#'
#' @returns a random sample of 1:10 barplot with iter iterations
#' @export
#'
#' @examples mysample(n=1000, iter=30)
mysample=function(n, iter=10,time=0.5){
  for( i in 1:iter){
    #make a sample
    s=sample(1:10,n,replace=TRUE)
    # turn the sample into a factor
    sf=factor(s,levels=1:10)
    #make a barplot
    barplot(table(sf)/n,beside=TRUE,col=rainbow(10),
            main=paste("Example sample()", " iteration ", i, " n= ", n,sep="") ,
            ylim=c(0,0.2)
    )

    #release the table
    Sys.sleep(time)
  }
}

#' A scatter plot with marginal histograms
#'
#' @param x a quantitative vector
#' @param y a quantitative vector
#' @param xlab x label
#' @param ylab y label
#'
#' @importFrom graphics barplot hist layout mtext par
#'
#' @returns A scatter plot of x vs y
#' @export
#'
#' @examples
#' scatterhist(x = 1:10, y = 11:20)
scatterhist = function(x, y, xlab="", ylab=""){
  zones=matrix(c(2,0,1,3), ncol=2, byrow=TRUE)
  layout(zones, widths=c(4/5,1/5), heights=c(1/5,4/5))
  xhist = hist(x, plot=FALSE)
  yhist = hist(y, plot=FALSE)
  top = max(c(xhist$counts, yhist$counts))
  par(mar=c(3,3,1,1))
  plot(x,y)
  par(mar=c(0,3,1,1))
  barplot(xhist$counts, axes=FALSE, ylim=c(0, top), space=0)
  par(mar=c(3,0,1,1))
  barplot(yhist$counts, axes=FALSE, xlim=c(0, top), space=0, horiz=TRUE)
  par(oma=c(3,3,0,0))
  mtext(xlab, side=1, line=1, outer=TRUE, adj=0,
        at=.8 * (mean(x) - min(x))/(max(x)-min(x)))
  mtext(ylab, side=2, line=1, outer=TRUE, adj=0,
        at=(.8 * (mean(y) - min(y))/(max(y) - min(y))))
}


#' ShinyMLE
#'
#'
#' @returns shiny app
#' @export
#'
#' @examples \dontrun{shinymle()}
#'
shinymle <- function() {
  shiny::runApp(system.file("SHINY", package = "MATH4753F25cambrenwill"), launch.browser = TRUE)
}
