#set default graphics parameters
resetPar <- function() {
  dev.new()
  op <- par(no.readonly = TRUE)
  dev.off()
  op
}
#Plotting feature to provide space for legend
#par(xpd=T, mar=par()$mar+c(0,0,0,5)) 
#Plotting feature to do 3 side-by-side plots
#par(mfcol=c(1,3))

#PRETTY PLOT BY HALF-LIFE
hfplot<-function(dat,condA,condB){
  par(resetPar())
  par(xpd=T, mar=par()$mar+c(0,0,0,5))
  # get the range for the x and y axis 
  xrange <- range(dat$time) 
  yrange <- range(dat[,condA]) 
  vals<-levels(as.factor(dat$half))
  ntrees<-nlevels(as.factor(dat$half))
  # set up the plot 
  colors <- rainbow(ntrees) 
  linetype <- c(1:ntrees) 
  condY<-ifelse(condA=="maxs",c("Max Dose"),
                ifelse(condA=="mins",c("Min Dose"),c("Probability")))
  plot(xrange, yrange, type="n", xlab="Time (half-lives)",ylab=condY) 
  # add lines 
  for (i in 1:ntrees) { 
    halflife=vals[i]
    tree <- dat[dat$half==halflife,] 
    tree<-tree[with(tree, order(tree$grpx, tree$time,tree$id)),]
    lines(tree$time, tree[,condA], type="l", lwd=1.5, lty=linetype[i], col=colors[i]) 
  } 
  # add a title and subtitle 
  title(condB)
  # add a legend 
  legend(locator(1), inset=c(-0.1,0),vals, cex=0.8, col=colors, lty=linetype, title="Half life")
}

#PRETTY PLOT BY EXPOSURE
explot<-function(dat,condA,condB){
  par(resetPar())
  par(xpd=T, mar=par()$mar+c(0,0,0,5))
  # get the range for the x and y axis 
  xrange <- range(dat$time) 
  yrange <- range(dat[,condA]) 
  vals<-levels(as.factor(dat$exposure))
  ntrees<-nlevels(as.factor(dat$exposure))
  # set up the plot 
  colors <- rainbow(ntrees) 
  linetype <- c(1:ntrees) 
  plotchar <- seq(18,18+ntrees,1)
  condY<-ifelse(condA=="maxs",c("Max Dose"),c("Probability"))
  plot(xrange, yrange, type="n", xlab="Time (half-lives)",ylab=condY) 
  # add lines 
  for (i in 1:ntrees) { 
    dosing=vals[i]
    tree <- dat[dat$exposure==dosing,] 
    tree<-tree[with(tree, order(tree$time,tree$id)),]
    lines(tree$time, tree[,condA], type="l", lwd=1.5, lty=linetype[i], col=colors[i]) 
  } 
  # add a title and subtitle 
  title(condB)
  # add a legend 
  legend(locator(1), inset=c(-0.1,0),vals, cex=0.8, col=colors,lty=linetype, title="Group")
}

#implement specifications in the data prior to using this function
trickp<-function(dat,ind,dep,bycond=NULL,xtite=NULL,ytite=NULL,gtite=NULL) {
  par(resetPar()) #reset graphics parameter to original
  if(is.null(xtite)) xtite<-ind
  if(is.null(ytite)) ytite<-dep
  if(is.null(gtite)) gtite<-bycond
  # get the range for the x and y axis 
  xrange <- range(dat[,ind]) 
  yrange <- range(dat[,dep]) 
  if(!is.null(bycond)) par(xpd=T, mar=par()$mar+c(0,0,0,5),
                           # oma = c(1, 1, 0, 0), # two rows of text at the outer left and bottom margin
                           mgp = c(2, 1, 0),    # axis label at 2 rows distance, tick labels at 1 row
                           cex.lab=0.9, cex.axis=1, cex.main=1.1
  )
  plot(xrange,yrange,type="n",xlab=xtite,ylab=ytite) 
  tites<-paste(ytite,"by")
  tites<-paste(tites,xtite)
  if(!is.null(bycond)) {
    vals<-levels(as.factor(dat[,bycond]))
    ntrees<-nlevels(as.factor(dat[,bycond]))
    # set up the plot 
    colors <- rainbow(ntrees) 
    linetype <- c(1:ntrees) 
    # add lines 
    for (i in 1:ntrees) { 
      bc=vals[i]
      if(is.numeric(dat[,bycond])) {
        tree <- dat[round(dat[,bycond],2)==bc,]
      } else {
        tree <- dat[as.factor(dat[,bycond])==bc,] 
      }
      tree<-tree[with(tree, order(tree[,ind])),]
      lines(tree[,ind], tree[,dep], type="l", lwd=1,lty=linetype[i], col=colors[i]) 
    } 
    # add a legend 
    legend(locator(1), inset=c(-0.1,0),vals, cex=0.8, col=colors,lty=linetype, title=gtite)
    # add a title and subtitle 
    tites<-paste(tites,"across")
    tites<-paste(tites,gtite)
  } else {
    plot(x=dat[,ind], y=dat[,dep], xlab=xtite,ylab=ytite)
  }
  title(tites)
}

#three simple side-by-side plots of minimum, average, and maximum doses by simulated half-life
threep<-function(dat){
  par(resetPar())
  par(mfcol=c(1,3))
  plot(mins~half,data=dat)
  plot(mids~half,data=dat)
  plot(maxs~half,data=dat)
}
