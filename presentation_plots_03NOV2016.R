source("C:/Users/Hanna/Dropbox/BU Grad/THESIS/Inner_22OCT2016.R")
source("C:/Users/Hanna/Dropbox/BU Grad/THESIS/plot_scripts.R")

## PLOT on Slide 8
half.vals<-c(10,100,500,1000)
scens<-lapply(1:length(half.vals), function(t) ScenSpec(half=half.vals[t],Cp.vec=c(20),ts.vec=c(0),tf.vec=c(800),studyt=1200))
scens=do.call(rbind,scens)


plot(scens[[1]]$currC~scens[[1]]$time,col="darkorchid4",type="l",lwd=2,ylim=c(0,20),xlab="Time (in days)",main="Effective Exposure Concentration over Time",ylab="Effective Exposure Concentration")
lines(scens[[2]]$currC~scens[[2]]$time,col="red",lwd=2)
lines(scens[[3]]$currC~scens[[3]]$time,col="darkgreen",lwd=2,lty=4)
lines(scens[[4]]$currC~scens[[4]]$time,col="blue",lwd=2,lty=2)
legend(locator(1), inset=c(-0.01,0), bty="n",seg.len=2,
       legend=c("10","100","500","1000"), 
       col=c("darkorchid4","red","darkgreen","blue"),
       lty=c(1,1,4,2),lwd=c(2,2,2,2),
       title="Half-life (days)")


scen.multi<-ScenSpec(Cp.vec=c(20,10,20),ts.vec=c(0,300,900),tf.vec=c(300,900,1200)); scen.multi$risk<-scen.multi$currC/scen.multi$st.dose
scen1<-ScenSpec(Cp.vec=c(20),ts.vec=c(0),tf.vec=c(300),studyt=1200);scen1$risk<-scen1$currC/scen1$st.dose
scen2<-ScenSpec(Cp.vec=c(10),ts.vec=c(300),tf.vec=c(900),studyt=1200);scen2$risk<-scen2$currC/scen2$st.dose
scen3<-ScenSpec(Cp.vec=c(20),ts.vec=c(900),tf.vec=c(1200),studyt=1200);scen3$risk<-scen3$currC/scen3$st.dose
par(resetPar()) #reset graphics parameter to original


## PLOT Slide 9
plot(scen1$currC~scen1$time,col="darkorchid4",type="l",lwd=2,ylim=c(0,20),xlab="Time (in days)",main="Half-Life=100 days",ylab="Effective Exposure Concentration")
lines(scen2$currC[scen3$time>=300]~scen2$time[scen3$time>=300],col="red",lwd=2)
lines(scen3$currC[scen3$time>=900]~scen3$time[scen3$time>=900],col="darkgreen",lwd=2)
legend(locator(1), inset=c(-0.01,0), bty="n",seg.len=1,ncol=2,
       legend=c("Dose1 (20mg)","Dose2 (10mg)","Dose3 (20mg)"), 
       cex=0.75, col=c("darkorchid4","red","darkgreen"),lty=c(1,1,1),lwd=c(2,2,2))

plot(scen1$risk~scen1$time,col="darkorchid4",type="l",lwd=2,ylim=c(0,1.0),xlab="Time (in days)",main="Half-Life=100 days",ylab="Effective Exposure Risk")
lines(scen2$risk[scen3$time>=300]~scen2$time[scen3$time>=300],col="red",lwd=2)
lines(scen3$risk[scen3$time>=900]~scen3$time[scen3$time>=900],col="darkgreen",lwd=2)
legend(locator(1), inset=c(-0.01,0), bty="n",seg.len=1,ncol=2,
       legend=c("Dose1 (20mg)","Dose2 (10mg)","Dose3 (20mg)"), 
       cex=0.75, col=c("darkorchid4","red","darkgreen"),lty=c(1,1,1),lwd=c(2,2,2))

plot(scen1$risk~scen1$time,col="darkorchid4",type="l",lwd=2,ylim=c(0,1.0),xlab="Time (in days)",main="Half-Life=100 days",ylab="Effective Exposure Risk")
lines(scen2$risk[scen3$time>=300]~scen2$time[scen3$time>=300],col="red",lwd=2)
lines(scen3$risk[scen3$time>=900]~scen3$time[scen3$time>=900],col="darkgreen",lwd=2)
lines(scen.multi$risk,lwd=3,lty=2,col="blue")
legend(locator(1), inset=c(-0.01,0), bty="n",seg.len=1,ncol=2,
       legend=c("Dose1 (20mg)","Dose2 (10mg)","Dose3 (20mg)","Effective Exposure"), 
       cex=0.75, col=c("darkorchid4","red","darkgreen","blue"),lty=c(1,1,1,2),lwd=c(2,2,2,3))
