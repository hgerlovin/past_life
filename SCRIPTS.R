require(survival)
require(reshape)

#Simulate one dataset of time-intervals and true concentration
ScenarioSim=function(half=100,Cp.vec=c(20,40,0),tf.vec=c(900,900,2000),intlen=20) {
  
  k.e=log(2)/half #Set decay rate
  
  nCp=length(Cp.vec) #Set number of dosing levels
  if(Cp.vec[nCp]!=0) { #If final dose is not equal to 0, set to 0 with follow-up time for 20 half-lives
    nCp=nCp+1
    Cp.vec[nCp]=0
    tf.vec[nCp]=half*20
  }
  #Create vectors for... 
  begD=numeric(length=nCp) #starting dose
  begT=numeric(length=nCp) #starting time in study
  dt=numeric(length=nCp)   #decay time for dropping doses
  tnew=numeric(length=nCp) #starting time for dose changes
  stpD=numeric(length=nCp) #ending dose
  
  #Initialize...
  begD[1]=0 #all subjects start at no concentration (not on drug)
  begT[1]=0 #all subjects start at time=0
  tnew[1]=0 #equivalent time=0 for all zero-doses
  dt[1]=0 #no dropping time for first dose
  stpD[1]=Cp.vec[1]*(1-exp(-k.e*tf.vec[1])) #stopping concentration for first dose
  begD[2]=stpD[1] #set starting concentration for dose 2 equal to stopping concentration at first dose
  
  if (nCp >= 2) {
    
    for(i in 2:(nCp)){
      
      begT[i]=begT[i-1]+tf.vec[i-1]  #overall time markers for each dose (sum of follow-up times)
      
      if (begD[i]<=Cp.vec[i]){  #In situations where starting concentration is smaller than the next dose
        
        tnew[i]=round(log(1-(begD[i]/Cp.vec[i]))/-k.e) #create new time index based on next dose
        stpD[i]=Cp.vec[i]*(1-exp(-k.e*(tf.vec[i]+tnew[i]))) #determine concentration at end of dose follow-up (tf.vec is follow-up time for dose i + time index for dose i)
        begD[i+1]=stpD[i] #set the next starting concentration
        
      } else { #In situations where concentration is greater than the next dose
        
        if(Cp.vec[i]!=0)  dt[i]=round(log(begD[i]/Cp.vec[i])/k.e)  #set amount of time required to drop to concentration level i
        else dt[i]=1000000  #for discontinued drug administration set amount of time to achieve 0 concentration as infinite
        
        if (tf.vec[i]<=dt[i]) { #For follow-up time that is shorter than the time required to reach concentration i
          stpD[i]=begD[i]*exp(-k.e*tf.vec[i]) #calculate stopping concentration as a function of the previous concentration and decay over follow-up time
          begD[i+1]=stpD[i] #set the next starting concentration
        } else {
          stpD[i]=Cp.vec[i] #For follow-up time longer than time needed to achieve lower concentration, stopping concentration is the steady state of the dose
          begD[i+1]=stpD[i] #set the next starting concentration
        }
        
      }
      
    }
  }
  
  #Create lists of values for each individual
  timer=list()
  C=list()
  tottime=list()
  currD=numeric()
  total.time=numeric()
  
  for(x in 1:nCp){
    if(tf.vec[x]>=intlen) { #When follow-up is at least as long as the measurement intervals
      
      if(x==1) { timer[[x]]=c(0,seq(from=intlen,to=tf.vec[x],by=intlen)) }  #Create vector for measurement times on first dose (starts at 0)
      else { timer[[x]]=seq(from=intlen,to=tf.vec[x],by=intlen) } #Create vector for measurement times on following doses (start at 1 interval length from previous time)
      
    } else { timer[[x]]=tf.vec[x] } #when follow-up is shorter than the measurement intervals, create time vector with single value
    
    C[[x]]=numeric(length=length(timer[[x]])) #initialize a vector for concentrations at dose x across intervals in the corresponding time vector
    tottime[[x]]=numeric(length=length(timer[[x]])) #initialize a vector to keep track of overall time in study
    
    for(t in seq_along(timer[[x]])){ #within each dose x, calculate concentration and overall time
      
      tottime[[x]][t]=begT[x]+timer[[x]][t]  #starting time for dose x + sequence in corresponding time vector on dose x
      
      if (begD[x]<=Cp.vec[x]) { #In situations where starting concentration is smaller than the next dose
        
        C[[x]][t]=Cp.vec[x]*(1-exp(-k.e*(tnew[x]+timer[[x]][t]))) #Calculate concentration at each interval - increasing
        
      } else { #In situations where concentration is greater than the next dose
        
        if (timer[[x]][t]<=dt[x]) {
          C[[x]][t]=begD[x]*exp(-k.e*timer[[x]][t]) #calculate concentration as a function of the starting concentration and decay over time intervals
        } else {
          C[[x]][t]=Cp.vec[x] #For time longer than time needed to achieve lower concentration, set concentration to the steady state of the dose
        }
      }
    }
  }
  
  #Returns two calculated vectors - dose and overall time
  currD=unlist(C)
  total.time=unlist(tottime)
  cbind(half,currD,total.time)
}

#Simulate subjects based on scenario generated from ScenarioSim where abe is dataset with true concentrations at study intervals
DataSim=function(abe,repper=10000,baser=0.1,OR=1.5,st.dose=20) {
  studyt=max(abe[,"total.time"])
  intlen=as.numeric(abe[3,"total.time"]-abe[2,"total.time"])
  frac=intlen/studyt
  beta0=log(baser*frac)
  beta1=log(OR)/st.dose
  conc=abe[,"currD"]
  time=abe[,"total.time"]
  prob=exp(beta0+beta1*conc)/(1+exp(beta0+beta1*conc))
  event=matrix(NA,nrow=repper,ncol=length(abe[,"total.time"]))
  r=matrix(runif(length(abe[,"total.time"])*repper),nrow=repper,ncol=length(abe[,"total.time"]))
  for(i in 1:repper){
    for(t in 1:length(abe[,"total.time"])){
      event[i,t]=(r[i,t]<prob[t])
      if(event[i,t]==TRUE)     break
    }
  }
  newdat=melt.matrix(event)
  colnames(newdat)<-c("ID","timeLev","event")
  newdat=newdat[!is.na(newdat$event),]
  newdat$time.tot=time[newdat$timeLev]
  newdat$currC=conc[newdat$timeLev]
  newdat$yes=as.numeric(newdat$event)
  newdat
}


#SINGLE SUBJECT CREATION
subject<-function(aid,fup,grpx,exposure,half,altdose){
  id<-rep(aid, len=fup)
  time<-seq(1:fup)
  wt<-ifelse(time==1,0,1)
  dose<-rep(0,len=fup)
  dose[grpx==2]<-rep(c(1,0),each=altdose,len=fup)
  dose[grpx==3]<-rep(c(0,1),each=altdose,len=fup)
  dose[grpx==4]<-rep(1,len=fup)
  mins<-numeric(length=fup)
  maxs<-numeric(length=fup)
  probs<-numeric(length=fup)
  mids<-numeric(length=fup)
  for (i in seq_along(time)) {
    if (i == 1) {
      mins[i]<-(dose[i]*exposure)*exp((log(0.5))/half)
      maxs[i]<-mins[i]+dose[i]*exposure
      probs[i]<-(exp(maxs[i]))/(1+exp(maxs[i]))
      mids[i]=(mins[i]+maxs[i])/2
    } else {
      mins[i]<-(wt[i]*mins[i-1]+(dose[i]*exposure))*exp((log(0.5))/half)
      maxs[i]<-mins[i]+dose[i]*exposure
      probs[i]<-(exp(maxs[i]))/(1+exp(maxs[i]))
      mids[i]=(mins[i]+maxs[i])/2
    }
  } 
  data.frame(id=id,time=time,dose=dose,exposure=exposure,half=half,grpx=grpx,mins=mins,maxs=maxs,probs=probs,mids=mids)
}

#GENERATE SUBJECTS FOR EACH GROUP
gener<-function(subjn,edose,hf,tfup){
  all<-data.frame()
  enum<-nlevels(as.factor(edose))
  hnum<-nlevels(as.factor(hf))
  numsub<-4*subjn*enum*hnum 
  g<-rep(c(1:4),each=subjn*enum*hnum,len=numsub)
  h<-rep(hf,len=numsub)
  e<-rep(edose,each=hnum,len=numsub)
  for(i in 1:numsub){
    all<-rbind(all,subject(i,tfup,g[i],e[i],h[i],5))
  }
  all
}
#GENERATE SUBJECTS FOR GROUP 4 ONLY -- up to 20 time points (for hfs<=1) or 20*half lives (for hfs>1)
gener4b<-function(subjn,edose,hf){
  all<-data.frame()
  enum<-nlevels(as.factor(edose))
  hnum<-nlevels(as.factor(hf))
  numsub<-subjn*enum*hnum 
  h<-rep(as.numeric(hf),len=numsub)
  e<-rep(edose,each=hnum,len=numsub)
  for(i in 1:numsub){
    tfup=ifelse(h[i]<=1,20,round(h[i])*20)
    all<-rbind(all,subject(i,tfup,4,e[i],h[i],5))
  }
  all
}
#This method calculated cycles up to the maximum half-life's iteration * 20
gener4<-function(subjn,edose,hf){
  all<-data.frame()
  enum<-nlevels(as.factor(edose))
  hnum<-nlevels(as.factor(hf))
  numsub<-subjn*enum*hnum 
  h<-rep(as.numeric(hf),len=numsub)
  e<-rep(edose,each=hnum,len=numsub)
  maxhf=max(h)
  for(i in 1:numsub){
    tfup=round(maxhf)*20
    all<-rbind(all,subject(i,tfup,4,e[i],h[i],5))
  }
  all
}

#UPDATED
subject2<-function(aid,fup,grpx,exposure,half,altdose){
  id<-rep(aid, len=fup)
  time<-seq(1:fup)
  wt<-ifelse(time==1,0,1)
  dose<-rep(0,len=fup)
  dose[grpx==2]<-rep(c(1,0),each=altdose,len=fup)
  dose[grpx==3]<-rep(c(0,1),each=altdose,len=fup)
  dose[grpx==4]<-rep(1,len=fup)
  mins<-numeric(length=fup)
  maxs<-numeric(length=fup)
  probs<-numeric(length=fup)
  rel<-(0.7150025+1.344543*half) #beta coefficients based on regression: Y=(max dose/exposure)|time=20, X=half-life=[0.1,0.2,...,4.9,5.0]
  for (i in seq_along(time)) {
    if (i == 1) {
      mins[i]<-(dose[i]*exposure)*exp(-0.693/half)
      maxs[i]<-(mins[i]+dose[i]*exposure)/rel
      probs[i]<-(exp(maxs[i]))/(1+exp(maxs[i]))
    } else {
      mins[i]<-(wt[i]*mins[i-1]+(dose[i]*exposure))*exp(-0.693/half)
      maxs[i]<-(mins[i]+dose[i]*exposure)/rel
      probs[i]<-(exp(maxs[i]))/(1+exp(maxs[i]))
    }
  } 
  data.frame(id=id,time=time,dose=dose,exposure=exposure,half=half,grpx=grpx,mins=mins,maxs=maxs,probs=probs)
}

gener.2<-function(subjn,edose,hf,tfup){
  all<-data.frame()
  enum<-nlevels(as.factor(edose))
  hnum<-nlevels(as.factor(hf))
  numsub<-4*subjn*enum*hnum 
  g<-rep(c(1:4),each=subjn*enum*hnum,len=numsub)
  h<-rep(hf,len=numsub)
  e<-rep(edose,each=hnum,len=numsub)
  for(i in 1:numsub){
    all<-rbind(all,subject2(i,tfup,g[i],e[i],h[i],5))
  }
  all
}
gener4.2<-function(subjn,edose,hf,tfup){
  all<-data.frame()
  enum<-nlevels(as.factor(edose))
  hnum<-nlevels(as.factor(hf))
  numsub<-subjn*enum*hnum 
  h<-rep(hf,len=numsub)
  e<-rep(edose,each=hnum,len=numsub)
  for(i in 1:numsub){
    all<-rbind(all,subject2(i,tfup,4,e[i],h[i],5))
  }
  all
}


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
  if(!is.null(bycond)) par(xpd=T, mar=par()$mar+c(0,0,0,5))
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
    tree<-tree[with(tree, order(tree[,ind],tree$id)),]
    lines(tree[,ind], tree[,dep], type="l", lwd=3,lty=linetype[i], col=colors[i]) 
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

## Single subject continuous infusion two-dose scheme
newgen<-function(aid,Cp.1,Cp.2,fup1,fup2,half,baser,OR){
  decay=half*20
  time.dose1=seq(1:fup1)
  k.el=log(2)/half
  chgdose <- Cp.1*(1-exp(-k.el*fup1))
  t2.start <- round((log(1-(chgdose/Cp.2))/-k.el),0)
  diff=fup1-t2.start
  t2.stop <- t2.start+fup2
  stop.time=fup1+fup2
  tot.time=stop.time+decay
  stopinf <- Cp.2*(1-exp(-k.el*t2.stop))
  id<-rep(aid, len=tot.time)
  time<-seq(1:tot.time)
  mins<-numeric(length=tot.time)
  prob<-numeric(length=tot.time)
  beta0=log(baser)
  beta1=log(OR)
  for (i in seq_along(time)) {
    if (i <= fup1) {
      mins[i]<-(Cp.1)*(1-exp(-k.el*i))
      prob[i]=exp(beta0+beta1*mins[i])/(1+exp(beta0+beta1*mins[i]))
    } else {
      if (i > fup1 & i <= stop.time) {
        mins[i]<-(Cp.2)*(1-exp(-k.el*(i-diff)))
        prob[i]=exp(beta0+beta1*mins[i])/(1+exp(beta0+beta1*mins[i]))
      } else {
        mins[i]<-(stopinf)*exp(-k.el*(i-stop.time))
        prob[i]=exp(beta0+beta1*mins[i])/(1+exp(beta0+beta1*mins[i]))
      }
    }
  } 
  data.frame(id=id,time=time,mins=mins,prob=prob,half=half,tot.time=tot.time,Cp.1=Cp.1,Cp.2=Cp.2,k.el=k.el,fup1=fup1,fup2=fup2,stopinf=stopinf,t2.start=t2.start,t2.stop=t2.stop,chgdose=chgdose)
}

## Generate multiple subjects with varying two-dose and/or half-life scheme
contgen<-function(edose1,edose2,tf1,tf2,hf,bases,odds){
  all<-data.frame()
  e1num<-nlevels(as.factor(edose1))
  e2num<-nlevels(as.factor(edose2))
  ntime1<-nlevels(as.factor(tf1))
  ntime2<-nlevels(as.factor(tf2))
  hnum<-nlevels(as.factor(hf))
  e1rep<-hnum*ntime1
  t2rep<-e1rep*e1num
  e2rep<-t2rep*ntime2
  numsub<-e2rep*e2num
  h<-rep(hf,len=numsub)
  e1time<-rep(tf1,each=hnum,len=numsub)
  e1<-rep(edose1,each=e1rep,len=numsub)
  e2time<-rep(tf2,each=t2rep,len=numsub)
  e2<-rep(edose2,each=e2rep,len=numsub)
  baser=bases
  OR=odds
  for(j in 1:numsub){
    all<-rbind(all,newgen(j,e1[j],e2[j],e1time[j],e2time[j],h[j],baser,OR))
  }
  all
}

newgen2<-function(aid,Cp.1,Cp.2,fup1,fup2,half,baser,OR,st.dose){
  decay=half*20
  k.el=log(2)/half
  chgdose <- Cp.1*(1-exp(-k.el*fup1))
  stop.time=fup1+fup2
  tot.time=stop.time+decay
  id<-rep(aid, len=tot.time)
  time<-seq(1:tot.time)
  mins<-numeric(length=tot.time)
  prob<-numeric(length=tot.time)
  beta0=log(baser)
  beta1=log(OR)/st.dose
  for (i in seq_along(time)) {
    if (i <= fup1) {
      mins[i]<-(Cp.1)*(1-exp(-k.el*i))
      prob[i]=exp(beta0+beta1*mins[i])/(1+exp(beta0+beta1*mins[i]))
    } else {
      if (i > fup1 & i <= stop.time) {
        if (chgdose<Cp.2) {
          diff=fup1-round((log(1-(chgdose/Cp.2))/-k.el))
          t2=i-diff
          mins[i]=Cp.2*(1-exp(-k.el*t2))
          prob[i]=exp(beta0+beta1*mins[i])/(1+exp(beta0+beta1*mins[i]))
        } else {
          dt=log(chgdose/Cp.2)/k.el
          t2=i-fup1
          if (t2<=dt) {
            mins[i]=chgdose*exp(-k.el*t2)
            prob[i]=exp(beta0+beta1*mins[i])/(1+exp(beta0+beta1*mins[i]))
          } else {
            mins[i]=Cp.2
            prob[i]=exp(beta0+beta1*mins[i])/(1+exp(beta0+beta1*mins[i]))
          }
        } } else {
          stopinf=mins[stop.time]
          mins[i]<-(stopinf)*exp(-k.el*(i-stop.time))
          prob[i]=exp(beta0+beta1*mins[i])/(1+exp(beta0+beta1*mins[i]))
        }
    }
  } 
  data.frame(id=id,time=time,mins=mins,prob=prob,half=half,tot.time=tot.time,Cp.1=Cp.1,Cp.2=Cp.2,k.el=k.el,fup1=fup1,fup2=fup2,stopinf=stopinf,chgdose=chgdose)
}

## Generate multiple subjects with varying two-dose and/or half-life scheme
contgen2<-function(edose1,edose2,tf1,tf2,hf,bases,odds,st.dose){
  all<-data.frame()
  e1num<-nlevels(as.factor(edose1))
  e2num<-nlevels(as.factor(edose2))
  ntime1<-nlevels(as.factor(tf1))
  ntime2<-nlevels(as.factor(tf2))
  hnum<-nlevels(as.factor(hf))
  e1rep<-hnum*ntime1
  t2rep<-e1rep*e1num
  e2rep<-t2rep*ntime2
  numsub<-e2rep*e2num
  h<-rep(hf,len=numsub)
  e1time<-rep(tf1,each=hnum,len=numsub)
  e1<-rep(edose1,each=e1rep,len=numsub)
  e2time<-rep(tf2,each=t2rep,len=numsub)
  e2<-rep(edose2,each=e2rep,len=numsub)
  baser=bases
  OR=odds
  st.dose=st.dose
  for(j in 1:numsub){
    all<-rbind(all,newgen2(j,e1[j],e2[j],e1time[j],e2time[j],h[j],baser,OR,st.dose))
  }
  all
}

newgen3<-function(aid,Cp.1,Cp.2,fup1,fup2,half,baser,OR,st.dose){
  decay=half*20
  k.el=log(2)/half
  chgdose <- Cp.1*(1-exp(-k.el*fup1))
  stop.time=fup1+fup2
  tot.time=stop.time+decay
  id<-rep(aid, len=tot.time)
  time<-seq(1:tot.time)
  mins<-numeric(length=tot.time)
  prob<-numeric(length=tot.time)
  currd<-numeric(length=tot.time)
  beta0=log(baser)
  beta1=log(OR)/st.dose
  for (i in seq_along(time)) {
    if (i <= fup1) {
      currd[i]<-Cp.1
      mins[i]<-(Cp.1)*(1-exp(-k.el*i))
      prob[i]=exp(beta0+beta1*mins[i])/(1+exp(beta0+beta1*mins[i]))
    } else {
      if (i > fup1 & i <= stop.time) {
        if (chgdose<Cp.2) {
          currd[i]<-Cp.2
          diff=fup1-round((log(1-(chgdose/Cp.2))/-k.el))
          t2=i-diff
          mins[i]=Cp.2*(1-exp(-k.el*t2))
          prob[i]=exp(beta0+beta1*mins[i])/(1+exp(beta0+beta1*mins[i]))
        } else {
          dt=log(chgdose/Cp.2)/k.el
          t2=i-fup1
          if (!is.na(t2) & !is.na(dt) & t2<=dt) {
            currd[i]<-Cp.2
            mins[i]=chgdose*exp(-k.el*t2)
            prob[i]=exp(beta0+beta1*mins[i])/(1+exp(beta0+beta1*mins[i]))
          } else {
            currd[i]<-Cp.2
            mins[i]=Cp.2
            prob[i]=exp(beta0+beta1*mins[i])/(1+exp(beta0+beta1*mins[i]))
          }
        } } else {
          currd[i]<-0
          stopinf=mins[stop.time]
          mins[i]<-(stopinf)*exp(-k.el*(i-stop.time))
          prob[i]=exp(beta0+beta1*mins[i])/(1+exp(beta0+beta1*mins[i]))
        }
    }
  } 
  data.frame(id=id,time=time,mins=mins,prob=prob,half=half,tot.time=tot.time,Cp.1=Cp.1,Cp.2=Cp.2,k.el=k.el,fup1=fup1,fup2=fup2,stop.time=stop.time,stopinf=stopinf,chgdose=chgdose,baser=baser,OR=OR,st.dose=st.dose,currd=currd)
}

## Generate multiple subjects with varying two-dose and/or half-life scheme
contgen3<-function(edose1=20,edose2=40,tf1=600,tf2=600,hf=100,bases=0.25,odds=1,st.dose=1){
  all<-data.frame()
  e1num<-nlevels(as.factor(edose1))
  e2num<-nlevels(as.factor(edose2))
  ntime1<-nlevels(as.factor(tf1))
  ntime2<-nlevels(as.factor(tf2))
  hnum<-nlevels(as.factor(hf))
  p0num<-nlevels(as.factor(bases))
  ORnum<-nlevels(as.factor(odds))
  goldnum<-nlevels(as.factor(st.dose))
  e1rep<-hnum*ntime1
  t2rep<-e1rep*e1num
  e2rep<-t2rep*ntime2
  t2rep<-e2rep*e2num
  prevrep<-t2rep*p0num
  oddsrep<-prevrep*ORnum
  numsub<-oddsrep*goldnum
  h<-rep(hf,len=numsub)
  e1time<-rep(tf1,each=hnum,len=numsub)
  e1<-rep(edose1,each=e1rep,len=numsub)
  e2time<-rep(tf2,each=t2rep,len=numsub)
  e2<-rep(edose2,each=e2rep,len=numsub)
  baser<-rep(bases,each=t2rep,len=numsub)
  OR<-rep(odds,each=prevrep,len=numsub)
  stdose<-rep(st.dose,each=oddsrep,len=numsub)
  for(j in 1:numsub){
    all<-rbind(all,newgen3(j,e1[j],e2[j],e1time[j],e2time[j],h[j],baser[j],OR[j],stdose[j]))
  }
  all
}

small=function(setx,bid,intlen){
  mfup<-max(as.numeric(setx[setx[,"id"]==bid,"time"]))
  tc=c(1,seq(from=intlen,to=mfup,by=intlen))  
  currCp=setx[setx[,"id"]==bid & setx[,"time"] %in% tc,"mins"]
  currDose=setx[setx[,"id"]==bid & setx[,"time"] %in% tc,"currd"]
  temp<-setx[setx[,"id"]==bid & setx[,"time"] %in% tc,"prob"]
  follow1=setx[setx[,"id"]==bid & setx[,"time"]==1,"fup1"]
  follow2=setx[setx[,"id"]==bid & setx[,"time"]==1,"stop.time"]
  event=logical(length=length(tc))
  setter=data.frame()
  for(t in seq_along(tc)){
    r=runif(1)
    event[t]=(r<temp[t])
    sets=cbind(id=bid,event=event[t],prob=temp[t],rand=r,intlen=intlen,time=tc[t],currCp=currCp[t],currDose=currDose[t])
    if(event[t]==TRUE) {
      setter=rbind(setter,sets)
      break
    } else {
      if(tc[t]==follow1 | tc[t]==follow2){
        setter=rbind(setter,sets)
      }
    }
  }
  setter
}

big=function(setx,intlen=10){
  ntot=nlevels(as.factor(setx[,"id"]))
  nsub=as.numeric(levels(as.factor(setx[,"id"])))
  sets=data.frame()
  for(idme in 1:ntot){
    iAM=nsub[idme]
    sets=rbind(sets,small(setx,bid=iAM,intlen))
  }
  sets
}

build=function(setx,intlen=10,repper=100){
  trip=data.frame()
  for(j in 1:repper){
    trip=rbind(trip,big(setx,intlen))
  }
  trip  
}

build2=function(setx,intlen=10,repper=100){
  trip=data.frame()
  maxid=max(setx[,"id"])
  for(j in 1:repper){
    chgid=maxid*(j-1)
    trip=rbind(trip,cbind(chgid=chgid,big(setx,intlen)))
  }
  trip$newid=trip$id+trip$chgid
  trip  
}

small2=function(setx,bid,intlen){
  mfup<-max(as.numeric(setx[setx[,"id"]==bid,"time"]))
  tc=c(1,seq(from=intlen,to=mfup,by=intlen))  
  currCp=setx[setx[,"id"]==bid & setx[,"time"] %in% tc,"mins"]
  currDose=setx[setx[,"id"]==bid & setx[,"time"] %in% tc,"currd"]
  temp<-setx[setx[,"id"]==bid & setx[,"time"] %in% tc,"prob"]
  follow1=setx[setx[,"id"]==bid & setx[,"time"]==1,"fup1"]
  follow2=setx[setx[,"id"]==bid & setx[,"time"]==1,"stop.time"]
  event=logical(length=length(tc))
  setter=data.frame()
  for(t in seq_along(tc)){
    r=runif(1)
    event[t]=(r<temp[t])
    ptime=ifelse(tc[t]==1,0,tc[t-1])
    sets=cbind(id=bid,event=event[t],prob=temp[t],rand=r,intlen=intlen,time.start=ptime,time.end=tc[t],currCp=currCp[t],currDose=currDose[t])
    setter=rbind(setter,sets)
    if(event[t]==TRUE) {
      break
    } 
  }
  setter
}

big2=function(setx,intlen=10){
  ntot=nlevels(as.factor(setx[,"id"]))
  nsub=as.numeric(levels(as.factor(setx[,"id"])))
  sets=data.frame()
  for(idme in 1:ntot){
    iAM=nsub[idme]
    sets=rbind(sets,small2(setx,bid=iAM,intlen))
  }
  sets
}

build3=function(setx,intlen=10,repper=100){
  trip=data.frame()
  maxid=max(setx[,"id"])
  for(j in 1:repper){
    chgid=maxid*(j-1)
    trip=rbind(trip,cbind(chgid=chgid,big2(setx,intlen)))
  }
  trip$newid=trip$id+trip$chgid
  trip  
}

singledf<-function(edose1=20,edose2=40,tf1=600,tf2=600,hf=100,bases=0.25,odds=1,st.dose=1){
  all<-data.frame()
  e1num<-nlevels(as.factor(edose1))
  e2num<-nlevels(as.factor(edose2))
  ntime1<-nlevels(as.factor(tf1))
  ntime2<-nlevels(as.factor(tf2))
  t2rep<-ntime1*e1num
  e2rep<-t2rep*ntime2
  numsub<-e2rep*e2num
  e1time<-rep(tf1,len=numsub)
  e1<-rep(edose1,each=e1num,len=numsub)
  e2time<-rep(tf2,each=t2rep,len=numsub)
  e2<-rep(edose2,each=e2rep,len=numsub)
  for(j in 1:numsub){
    all<-rbind(all,newgen3(j,e1[j],e2[j],e1time[j],e2time[j],hf,bases,odds,st.dose))
  }
  all
}

datgen<-function(aid,Cp.1,Cp.2,fup1,fup2,half,baser,OR,st.dose,intlen,studyt){
  decay=half*20
  k.el=log(2)/half
  frac=intlen/studyt
  beta0=log(baser*frac)
  beta1=log(OR)/st.dose
  Cp.vec=c(Cp.1,Cp.2)
  tf.vec=c(fup1,fup2)
  nCp=length(Cp.vec)
  chgD=numeric(length=nCp-1)
  dt=numeric(length=nCp-1)
  tnew=numeric(length=nCp-1)
  chgD[1]=Cp.vec[1]*(1-exp(-k.el*tf.vec[1]))
  
  for(i in 1:(nCp-1)){
    if (chgD[i]<=Cp.vec[i+1]){
      tnew[i]=round(log(1-(chgD[i]/Cp.vec[i+1]))/-k.el)
      chgD[i+1]=Cp.vec[i+1]*(1-exp(-k.el*(tf.vec[i+1]+tnew[i])))
    } else {
      if(Cp.vec[i+1]!=0)  dt[i]=round(log(chgD[i]/Cp.vec[i+1])/k.el)
      else dt[i]=1000000
      if (tf.vec[i+1]<=dt[i]) {
        chgD[i+1]=chgD[i]*exp(-k.el*tf.vec[i+1])
      } else {
        chgD[i+1]=Cp.vec[i+1]
      }
    }
  }
  stop.time=fup1+fup2
  tot.time=stop.time+decay
  time<-c(1,seq(from=intlen,to=studyt,by=intlen))
  lent=length(time)
  all=data.frame()
  for (j in 1:lent) {
    if (time[j] <= fup1) {
      currd<-Cp.vec[1]
      mins<-(Cp.vec[1])*(1-exp(-k.el*time[j]))    
      prob=exp(beta0+beta1*mins)/(1+exp(beta0+beta1*mins))
      r=runif(1)    
      event=(r<prob)
      sets=cbind(id=aid,event=event,prob=prob,rand=r,time=time[j],mins=mins,half=half,Cp.1=Cp.1,Cp.2=Cp.2,k.el=k.el,fup1=fup1,fup2=fup2,stop.time=stop.time,baser=baser,OR=OR,st.dose=st.dose,currd=currd)
      all=rbind(all,sets)
      if(event==TRUE) break
    } else {
      if (time[j] > fup1 & time[j] <= stop.time) {
        currd<-Cp.vec[2]
        if (chgD[1]<Cp.vec[2]) {
          diff=fup1-tnew[1]
          t2=time[j]-diff
          mins=Cp.vec[2]*(1-exp(-k.el*t2))  
          prob=exp(beta0+beta1*mins)/(1+exp(beta0+beta1*mins))
          r=runif(1)    
          event=(r<prob)
          sets=cbind(id=aid,event=event,prob=prob,rand=r,time=time[j],mins=mins,half=half,Cp.1=Cp.1,Cp.2=Cp.2,k.el=k.el,fup1=fup1,fup2=fup2,stop.time=stop.time,baser=baser,OR=OR,st.dose=st.dose,currd=currd)
          all=rbind(all,sets)
          if(event==TRUE) break
        } else {
          t2=time[j]-tf.vec[1]
          mins=ifelse(!is.na(t2) & !is.na(dt[1]) & t2<=dt[1],chgD[1]*exp(-k.el*t2),Cp.vec[2])  
          prob=exp(beta0+beta1*mins)/(1+exp(beta0+beta1*mins))
          r=runif(1)    
          event=(r<prob)
          sets=cbind(id=aid,event=event,prob=prob,rand=r,time=time[j],mins=mins,half=half,Cp.1=Cp.1,Cp.2=Cp.2,k.el=k.el,fup1=fup1,fup2=fup2,stop.time=stop.time,baser=baser,OR=OR,st.dose=st.dose,currd=currd)
          all=rbind(all,sets)
          if(event==TRUE) break
        }
      } else {
        if (time[j]>= stop.time) {
          stopinf=chgD[2]
          currd<-0
          mins<-(stopinf)*exp(-k.el*(time[j]-stop.time))  
          prob=exp(beta0+beta1*mins)/(1+exp(beta0+beta1*mins))
          r=runif(1)    
          event=(r<prob)
          sets=cbind(id=aid,event=event,prob=prob,rand=r,time=time[j],mins=mins,half=half,Cp.1=Cp.1,Cp.2=Cp.2,k.el=k.el,fup1=fup1,fup2=fup2,stop.time=stop.time,baser=baser,OR=OR,st.dose=st.dose,currd=currd)
          all=rbind(all,sets)
          if(event==TRUE) break
        }
      }
    }
  }
  all
}

## Generate multiple subjects with varying two-dose and/or half-life scheme
datgen2<-function(edose1=20,edose2=40,tf1=600,tf2=600,hf=100,bases=0.1,odds=1.5,st.dose=20,intlen=20,studyt=1000,repper=100){
  all<-data.frame()
  e1num<-nlevels(as.factor(edose1))
  e2num<-nlevels(as.factor(edose2))
  ntime1<-nlevels(as.factor(tf1))
  ntime2<-nlevels(as.factor(tf2))
  t2rep<-ntime1*e1num
  e2rep<-t2rep*ntime2
  t2rep<-e2rep*e2num
  numsub<-t2rep*repper
  e1time<-rep(tf1,len=numsub)
  e1<-rep(edose1,each=ntime1,len=numsub)
  e2time<-rep(tf2,each=t2rep,len=numsub)
  e2<-rep(edose2,each=e2rep,len=numsub)
  for(j in 1:numsub){
    all<-rbind(all,datgen(j,e1[j],e2[j],e1time[j],e2time[j],half=hf,baser=bases,OR=odds,st.dose=st.dose,intlen=intlen,studyt=studyt))
  }
  all
}

datgenb<-function(aid,Cp.1,Cp.2,fup1,fup2,half,baser,OR,st.dose,intlen){
  decay=half*20
  k.el=log(2)/half
  beta0=log(baser)
  beta1=log(OR)/st.dose
  Cp.vec=c(Cp.1,Cp.2)
  tf.vec=c(fup1,fup2)
  nCp=length(Cp.vec)
  chgD=numeric(length=nCp-1)
  dt=numeric(length=nCp-1)
  tnew=numeric(length=nCp-1)
  chgD[1]=Cp.vec[1]*(1-exp(-k.el*tf.vec[1]))
  
  for(i in 1:(nCp-1)){
    if (chgD[i]<=Cp.vec[i+1]){
      tnew[i]=round(log(1-(chgD[i]/Cp.vec[i+1]))/-k.el)
      chgD[i+1]=Cp.vec[i+1]*(1-exp(-k.el*(tf.vec[i+1]+tnew[i])))
    } else {
      if(Cp.vec[i+1]!=0)  dt[i]=round(log(chgD[i]/Cp.vec[i+1])/k.el)
      else dt[i]=1000000
      if (tf.vec[i+1]<=dt[i]) {
        chgD[i+1]=chgD[i]*exp(-k.el*tf.vec[i+1])
      } else {
        chgD[i+1]=Cp.vec[i+1]
      }
    }
  }
  stop.time=fup1+fup2
  tot.time=stop.time+decay
  time<-c(1,seq(from=intlen,to=studyt,by=intlen))
  lent=length(time)
  all=data.frame()
  for (j in 1:lent) {
    if (time[j] <= fup1) {
      currd<-Cp.vec[1]
      mins<-(Cp.vec[1])*(1-exp(-k.el*time[j]))    
      prob=exp(beta0+beta1*mins)/(1+exp(beta0+beta1*mins))
      r=runif(1)    
      event=(r<prob)
      sets=cbind(id=aid,event=event,prob=prob,rand=r,time=time[j],mins=mins,half=half,Cp.1=Cp.1,Cp.2=Cp.2,k.el=k.el,fup1=fup1,fup2=fup2,stop.time=stop.time,baser=baser,OR=OR,st.dose=st.dose)
      all=rbind(all,sets)
      if(event==TRUE) break
    } else {
      if (time[j] > fup1 & time[j] <= stop.time) {
        currd<-Cp.vec[2]
        if (chgD[1]<Cp.vec[2]) {
          diff=time[j]-tnew[1]
          t2=time[j]-diff
          mins=Cp.vec[2]*(1-exp(-k.el*t2))  
          prob=exp(beta0+beta1*mins)/(1+exp(beta0+beta1*mins))
          r=runif(1)    
          event=(r<prob)
          sets=cbind(id=aid,event=event,prob=prob,rand=r,time=time[j],mins=mins,half=half,Cp.1=Cp.1,Cp.2=Cp.2,k.el=k.el,fup1=fup1,fup2=fup2,stop.time=stop.time,baser=baser,OR=OR,st.dose=st.dose)
          all=rbind(all,sets)
          if(event==TRUE) break
        } else {
          t2=time[j]-tf.vec[1]
          mins=ifelse(!is.na(t2) & !is.na(dt[1]) & t2<=dt[1],chgD[1]*exp(-k.el*t2),Cp.vec[2])  
          prob=exp(beta0+beta1*mins)/(1+exp(beta0+beta1*mins))
          r=runif(1)    
          event=(r<prob)
          sets=cbind(id=aid,event=event,prob=prob,rand=r,time=time[j],mins=mins,half=half,Cp.1=Cp.1,Cp.2=Cp.2,k.el=k.el,fup1=fup1,fup2=fup2,stop.time=stop.time,baser=baser,OR=OR,st.dose=st.dose)
          all=rbind(all,sets)
          if(event==TRUE) break
        }
      } else {
        if (time[j]>= stop.time) {
          stopinf=chgD[2]
          currd<-0
          mins<-(stopinf)*exp(-k.el*(time[j]-stop.time))  
          prob=exp(beta0+beta1*mins)/(1+exp(beta0+beta1*mins))
          r=runif(1)    
          event=(r<prob)
          sets=cbind(id=aid,event=event,prob=prob,rand=r,time=time[j],mins=mins,half=half,Cp.1=Cp.1,Cp.2=Cp.2,k.el=k.el,fup1=fup1,fup2=fup2,stop.time=stop.time,baser=baser,OR=OR,st.dose=st.dose)
          all=rbind(all,sets)
          if(event==TRUE) break
        }
      }
    }
  }
  all
}

## Generate multiple subjects with varying two-dose and/or half-life scheme
datgenb2<-function(edose1=20,edose2=40,tf1=600,tf2=600,hf=100,bases=0.1,odds=1.5,st.dose=20,intlen=20,repper=100){
  all<-data.frame()
  e1num<-nlevels(as.factor(edose1))
  e2num<-nlevels(as.factor(edose2))
  ntime1<-nlevels(as.factor(tf1))
  ntime2<-nlevels(as.factor(tf2))
  t2rep<-ntime1*e1num
  e2rep<-t2rep*ntime2
  t2rep<-e2rep*e2num
  numsub<-t2rep*repper
  e1time<-rep(tf1,len=numsub)
  e1<-rep(edose1,each=ntime1,len=numsub)
  e2time<-rep(tf2,each=t2rep,len=numsub)
  e2<-rep(edose2,each=e2rep,len=numsub)
  for(j in 1:numsub){
    all<-rbind(all,datgenb(j,e1[j],e2[j],e1time[j],e2time[j],half=hf,baser=bases,OR=odds,st.dose=st.dose,intlen=intlen))
  }
  all
}