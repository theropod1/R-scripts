##function ebar()
#' Plot error bars (or confidence polygons) for a series of values
#'
#' @param x Either a numeric vector of x values at which to plot error bars, or a data.frame containing any or all of the following collumns.
#' @param upper Upper end of error bars to plot.
#' @param lower Lower end of error bars to plot.
#' @param y Y values of the points for which to plot error bars
#' @param plusminus Error margin based on which to construct error bars around y values.
#' @param vertical Logical indicating whether to plot vertical error bars (if FALSE, the x values are interpreted as y values and the y values/upper/lower values as x values)
#' @param angle Angle for arror heads at ends of error bars
#' @param code Arrow code for plotting error bars (defaults to 3, i.e. head at both ends of error bar)
#' @param polygon Logical indicating whether to plot error as bars (if FALSE, default) or as polygon (if TRUE). Note that when plotting a polygon, the values are automatically reordered along the x values.
#' @param alpha Opacity to use (for polygon only), defaults to 0.5
#' @param col (fill) color to use for error bars (or polygon)
#' @param border Border color to use (for polygon only)
#' @param na.rm logical indicating whether to remove missing values in x, lower and upper before plotting
#' @param ... Other named parameters to be passed on to arrows() or polygon()
#' @details ebar is made to flexibly accept either a mean value and error margins (e.g. standard errors or deviations) to be added and subtracted from the mean, or a lower and upper absolute value, depending on the settings.
#' @return Adds error bars of specified length or with specified lower and upper ends to the current plot.
#' @importFrom graphics arrows
#' @importFrom paleoDiv add.alpha
#' @export ebar
#' @examples
#' plot(c(1,2,3,4,5,6)~c(2,3,4,5,6,7))
#' ebar(c(2,3,4,5,6,7), y=c(1,2,3,4,5,6), plusminus=0.3)


ebar<-function(x, upper=NULL, lower=NULL, y=NULL, plusminus=NULL, vertical=TRUE,angle=90,code=3, alpha=0.5, col="black", border=NA, polygon=FALSE,na.rm=FALSE,...){
#prep points
if(is.data.frame(x)){#pull all values from first argument if possible

if(is.null(lower)){

if("lwr" %in% colnames(x)){
x$lwr->lower
}
if("lower" %in% colnames(x)){
x$lower->lower
}
}

if(is.null(upper)){
if("upr" %in% colnames(x)){
x$upr->upper
}
if("upper" %in% colnames(x)){
x$upper->upper
}

}

if("y" %in% colnames(x) & is.null(y)) x$y->y
else y<-x[,2]
if("x" %in% colnames(x)) x$x->x
else x<-x[,1]

}

#prep error bar end points
if(!is.null(plusminus) & !is.null(y)){
lower<-y-plusminus
upper<-y+plusminus
}

if(polygon==TRUE){#order along x for polygon plotting
lower<-lower[order(x)]
upper<-upper[order(x)]
x<-x[order(x)]
}

data.frame(x=x,lower=lower, upper=upper)->df #make data.frame
if(na.rm==TRUE) df[complete.cases(df),]->df

if(vertical==TRUE){
if(polygon==FALSE){
arrows(x0=df$x, x1=df$x, y0=df$lower, y1=df$upper, angle=angle,code=code,col=col,...)
}else{
polygon(x=c(df$x,rev(df$x)), y=c(df$lower,rev(df$upper)), col=add.alpha(col, alpha), border=border,...)
}

}else{#horiz
if(polygon==FALSE){
arrows(y0=df$x, y1=df$x, x0=df$lower, x1=df$upper, angle=angle, code=code, col=col,...)
}else{

polygon(y=c(df$x,rev(df$x)), x=c(df$lower,rev(df$upper)), col=add.alpha(col, alpha), border=border,...)
}

}
}
