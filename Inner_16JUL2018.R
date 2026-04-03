library(speedglm)
library(survival)
library(reshape)
library(plyr)
library(dplyr)
library(boot)
options(scipen=9)

#Reads in dose, start and end times, and half-life
#Calculates concentration for inputs
C1fn.h=function(d,s,e,h){
  return(d*(exp(-log(2)*e/h)-exp(-log(2)*s/h)))
}

#Reads in dose, start and end times, and two half-life values - one in, one out
#Calculates concentration for inputs
#Allows for two differing half-lives
C1.new<-function(d,s,e,h1,h2){
  return(d*(1-exp(-log(2)*(s-e)/h1))*exp(-log(2)*e/h2))
}

#Reads in dataset and input half-life
#Uses lapply  and C1fn.h to calculate concentration for each observation for each regimen given in the dataset
#Sums each dose for each subject at each time point
#Outputs vector of concentrations for all observations in the dataset (should match the event vector length)
C1fun.h=function(thalf=NULL,dat){
  Ntimes=length(grep("^Dose",names(dat)))
  Snames=grep("^tStart",names(dat))
  Enames=grep("^tEnd",names(dat))
  Dnames=grep("^Dose",names(dat))
  
  C1=lapply(1:Ntimes,function(q) C1fn.h(d=dat[,Dnames[q]],s=dat[,Snames[q]],e=dat[,Enames[q]],h=thalf))
  Conc=Reduce("+",lapply(C1, function(s) replace(s, is.na(s),0)))
  return(Conc)
}

#Reads in dataset and input half-life
#Uses lapply and C1.new to calculate concentration for each observation for each regimen given in the dataset
#Sums each dose for each subject at each time point
#Outputs vector of concentrations for all observations in the dataset (should match the event vector length)
C1fun.2h=function(thalf=NULL,dat){
  out<-list()
  if(length(thalf)==1) {
      out$footnote<-"Assuming the same half-life for incline and decline"
      thalf<-c(thalf,thalf)
  }
  if(length(thalf)>2) return(print("ERROR: Only one half per direction allowed"))
  
  Ntimes<-length(grep("^Dose",names(dat)))
  Snames<-grep("^tStart",names(dat))
  Enames<-grep("^tEnd",names(dat))
  Dnames<-grep("^Dose",names(dat))
  
  C1<-lapply(1:Ntimes,function(q) C1.new(d=dat[,Dnames[q]],s=dat[,Snames[q]],e=dat[,Enames[q]],h1=thalf[1],h2=thalf[2]))
  out$Conc<-Reduce("+",lapply(C1, function(s) replace(s, is.na(s),0)))
  return(out)
}

#Simplified version of constructing dose regimen vectors
#Input vectors for doses, time starting and time ending each regimen. Also input the study length and interval lengths
#Outputs dataframe of study intervals with corresponding/useable dose regimen vectors, current dose vector
makeDVecs=function(struct=0,Cp.vec=c(1),ts.vec=c(0),tf.vec=c(900),intlen=1,studyt=NULL) {
  
  nCp=length(Cp.vec) #Set number of dosing levels
  
  #Pre-specifying that study end time is dependent on decay from dosing. Only use this for discontinued drugs with follow-up
  if(struct==1 & Cp.vec[nCp]!=0) { #If final dose is not equal to 0, set to 0 with follow-up time for 20 half-lives
    nCp=nCp+1
    Cp.vec[nCp]=0
    tf.vec[nCp]=half*20
    ts.vec[nCp]=tf.vec[nCp-1]
  }
  
  if(is.null(studyt)) studyt=max(tf.vec) #set study length equal to total follow-up time if not explicitly defined
  time=seq(0,to=studyt,by=intlen)
  
  #Create lists of values for each individual
  delTstart=lapply(ts.vec, function(x) unlist(lapply(time, function(t) max(0,t-x)),use.names=F))
  delTend=lapply(tf.vec, function(x) unlist(lapply(time, function(t) max(0,t-x)),use.names=F))
  Dose=lapply(Cp.vec,function(q) rep(q,length=length(time)))

  names(delTend)=paste0("tEnd",1:nCp)
  names(delTstart)=paste0("tStart",1:nCp)
  names(Dose)=paste0("Dose",1:nCp)
 
  currD=colSums(do.call(rbind,lapply(1:nCp, function(q) (time<=tf.vec[q] & time>ts.vec[q])*Cp.vec[q])))
  everD=colSums(do.call(rbind,lapply(1:nCp, function(t) ifelse(any(Cp.vec[1:t]>0),1,0))))
  
  temp=as.data.frame(cbind(time,currD,everD,as.data.frame(Dose),as.data.frame(delTstart),as.data.frame(delTend)))
  temp=temp[(time<=studyt),] #For study lengths shorter than dosing length, remove extra measurement intervals
  temp
}

# Default Cp.vec, ts.vec, tf.vec, intlen, studyt, and structure already in "makeDVecs" function
ScenSpec=function(half=90,st.dose=1,baser=0.1,OR=1.5,struct=0,Cp.vec=c(1),ts.vec=c(0),tf.vec=c(900),intlen=1,studyt=NULL) {
  
  
  if(is.null(studyt)) studyt=max(tf.vec) #set study length equal to total follow-up time if not explicitly defined
  #Pull in dataframe with time intervals and dosings
  made=makeDVecs(struct=struct,Cp.vec=Cp.vec,ts.vec=ts.vec,tf.vec=tf.vec,intlen=intlen,studyt=studyt)
  
  #For risk assessment, set prevalence rate beta per interval per study length
  frac=intlen/studyt 
  beta0=log(baser*frac)
  #Increased odds of risk as a function of the standard dose of risk
  beta1=log(OR)/st.dose
  
  currC=C1fun.h(thalf=half,dat=made) 
  prob=exp(beta0+beta1*currC)/(1+exp(beta0+beta1*currC))
  
  temp=cbind(half,OR,baser,st.dose,currC,prob,intlen,made)
  temp
}

#Default Cp.vec, ts.vec, tf.vec, intlen, studyt, and structure already in "makeDVecs" function
#Similar to ScenSpec(), but here you can include different half-life specs for incline vs. decline
ScenSpec2=function(half=c(50,100),st.dose=1,baser=0.1,OR=1.5,struct=0,Cp.vec=c(1),ts.vec=c(0),tf.vec=c(900),intlen=1,studyt=NULL) {

  if(length(half)==1) {
    print("Assuming the same half-life for incline and decline")
    half<-c(half,half)
  }
  if(length(half)>2) return(print("ERROR: Only one half per direction allowed"))
  
  if(is.null(studyt)) studyt=max(tf.vec) #set study length equal to total follow-up time if not explicitly defined
  #Pull in dataframe with time intervals and dosings
  made=makeDVecs(struct=struct,Cp.vec=Cp.vec,ts.vec=ts.vec,tf.vec=tf.vec,intlen=intlen,studyt=studyt)
  
  #For risk assessment, set prevalence rate beta per interval per study length
  frac=intlen/studyt 
  beta0=log(baser*frac)
  #Increased odds of risk as a function of the standard dose of risk
  beta1=log(OR)/st.dose
  
  currC=C1fun.2h(thalf=half,dat=made)$Conc 
  prob=exp(beta0+beta1*currC)/(1+exp(beta0+beta1*currC))
  
  temp=cbind(half.in=half[1],half.out=half[2],OR,baser,st.dose,currC,prob,intlen,made)
  temp
}

DatSpec <- function(repper=10000,half=90,st.dose=1,baser=0.1,OR=1.5,struct=0,Cp.vec=c(1),ts.vec=c(0),tf.vec=c(900),intlen=1,studyt=NULL,seedno=25) {
  
  Scen1=ScenSpec(half=half,st.dose=st.dose,baser=baser,OR=OR,struct=struct,Cp.vec=Cp.vec,ts.vec=ts.vec,tf.vec=tf.vec,intlen=intlen,studyt=studyt)
  return(DatScen(scendat=Scen1,repper=repper,seedno=seedno))
}

DatSpec2 <- function(repper=10000,half=c(50,100),st.dose=1,baser=0.1,OR=1.5,struct=0,Cp.vec=c(1),ts.vec=c(0),tf.vec=c(900),intlen=1,studyt=NULL,seedno=25) {
  
  Scen1=ScenSpec2(half=half,st.dose=st.dose,baser=baser,OR=OR,struct=struct,Cp.vec=Cp.vec,ts.vec=ts.vec,tf.vec=tf.vec,intlen=intlen,studyt=studyt)
  return(DatScen(scendat=Scen1,repper=repper,seedno=seedno))
}

DatScen <- function(scendat=Scen1, repper=10000, seedno=25) {
  time=scendat[,"time"] #Check .subset2 function to speed things up #looked it up and could not find a faster alternative
  prob=scendat[,"prob"]
  
  keeps=scendat[,!(names(scendat) %in% c("half","prob","OR","baser"))] #requires the names(scendat)
  
  set.seed(seedno)

  event=matrix(NA,nrow=repper,ncol=length(time))
  r=matrix(runif(length(time)*repper),nrow=repper,ncol=length(time))
  for(i in 1:repper) {
      for(t in 1:length(time)){
        event[i,t]=(r[i,t]<prob[t])
        if(event[i,t]==TRUE)  break
      }
  }
  newdat<-reshape::melt.matrix(event)
  colnames(newdat)<-c("ID","time","event")
  newdat=newdat[!is.na(newdat$event),]
  newdat=merge(newdat,keeps,by=c("time"))
  
  newdat=newdat[with(newdat, order(ID,time)),]
  rownames(newdat)=NULL
  newdat$scen.num<-1
  
  return(newdat)
}

# Reads in pre-created scenarios, set number of subjects per scenario, set random seed
# Creates dataset for nperscen subjects for each scenario in the combo list using given seed
MultiScen <- function(combo=list(scen1,scen2,scen3), nperscen=5000, seedno=25) {
  scen.num<-length(combo)
  if (scen.num==1) return(print("ERROR: Only one scenario specified, use DatScen() function"))  
  
  if(length(nperscen)==1) nperscen<-rep(nperscen,scen.num)
  if(length(nperscen)!=scen.num) return(print("ERROR: NPERSCEN must have length of 1 or equal to number of scenarios"))

  set.seed(seedno)
  
  rs<-lapply(1:scen.num, function(s) matrix(runif(length(combo[[s]]$time)*nperscen[s]),nrow=nperscen[s],ncol=length(combo[[s]]$time)))
  probs<-lapply(1:scen.num, function(sn) combo[[sn]][,"prob"])
  
  newerdat<-list()
  events<-list()
  lt<-sapply(1:scen.num, function(s) as.numeric(length(combo[[s]]$time)))
  for(snum in 1:scen.num){
    events[[snum]]<-t(apply(sweep(rs[[snum]],2,probs[[snum]]), 1, 
                            function(s) { a=which(s<0)
                              if(length(a)<1) {
                                rep(FALSE, lt[snum])
                              } else if(min(a)==1) {
                                c(TRUE,rep(NA, lt[snum]-1))
                              } else if(min(a)==lt[snum]) {
                                c(rep(FALSE, lt[snum]-1),TRUE)
                              } else {
                                c(rep(FALSE, min(a)-1),TRUE,rep(NA, lt[snum]-min(a)))
                              }
                            }))
    
    newerdat[[snum]]<-reshape::melt.matrix(events[[snum]])
    
    colnames(newerdat[[snum]])<-c("ID","time","event")
    newerdat[[snum]]<-newerdat[[snum]][!is.na(newerdat[[snum]]$event),]
    newerdat[[snum]]<-merge(newerdat[[snum]],combo[[snum]][,!(names(combo[[snum]]) %in% c("half","prob","OR","baser"))],by=c("time"))
    newerdat[[snum]]<-newerdat[[snum]][with(newerdat[[snum]], order(ID,time)),]
    rownames(newerdat[[snum]])<-NULL
    
    newerdat[[snum]]$scen.num<-snum
  }
  
  rm(rs,events,probs,lt)
  IDvec<-sapply(1:scen.num, function(f) max(newerdat[[f]]$ID))
  for(snum in 2:scen.num){
    newerdat[[snum]]$ID<-newerdat[[snum]]$ID+sum(IDvec[1:(snum-1)])
  }
  
  fin.dat<-do.call(plyr::rbind.fill,newerdat)
  rownames(fin.dat)=NULL
  
  return(fin.dat)
}

# Prepare dataset for survival analysis
# Requires dataset with $time, $event, with data points for all subjects at all event times
# Outputs full dataset at event times
full.surv<-function(datin){
  ts<-unique(sort(datin$time[datin$event==TRUE])) # event times
  studyt<-unique(max(datin$time))
  if(ts[1]==0) ts<-ts[-1]
  if(ts[length(ts)]!=studyt) ts<-c(ts,studyt)
  
  set2<-datin[datin$time %in% ts,] # create set with only event times
  set2$tstop<-set2$time
  set2<-set2[,!(names(set2) %in% c("time","intlen"))]
  set2<-set2[order(set2$tstop,set2$ID),]

  # Set tstop to event time+1 for coxph
  loc<-match(ts,set2$tstop)
  loc1<-loc[-1]
  loc2<-c(loc[-c(1,2)]-1,length(set2$tstop))
  rm(loc)
  repl<-loc2-loc1+1
  tnew<-rep(ts[-length(ts)], times=repl)
  repz<-as.numeric(length(set2$tstop)-length(tnew))
  set2$time<-c(rep(0,repz),tnew)
  rm(tnew,repz,ts,repl,loc1,loc2)
  
  set2<-set2[!is.na(set2$tstop),]
  return(set2)
}

# Fit a cox model with given covariates - use a cox-prepared data set
# Surv(time,tstop,event)
fit.cph<-function(C.in,dat=coxdat,covs=NULL){
  if(is.null(covs)) {
    mod<-survival::coxph(as.formula("Surv(time,tstop,event) ~ C.in"),data=data.frame(cbind(dat,C.in)),ties="breslow")
  } else {
    mod<-survival::coxph(as.formula(paste("Surv(time,tstop,event) ~ C.in + ",paste(covs,collapse="+"))),data=data.frame(cbind(dat,C.in)),ties="breslow")
  }
  return(mod)
}

# Fit a pooled logistic model with given covariates - use a pooled logistic-prepared data set
# event ~ pl.C
fit.pool<-function(C.in,dat=pooldat,covs=NULL){
  if(is.null(covs)) {
    mod<-speedglm::speedglm(as.formula("event ~ C.in"),family=binomial(),data=data.frame(cbind(dat,C.in)))
    } else {
      mod<-speedglm::speedglm(as.formula(paste("event ~ C.in + ",paste(covs,collapse="+"))),family=binomial(),data=data.frame(cbind(dat,C.in)))
    }
  return(mod)
}

# Fit a cox model with given covariates and strata - use a cox-prepared data set
# This is to speed up the computation time and will only return limited information on the Effective Exposure coefficient and log likelihood
# Surv(time,tstop,event), type=1 implies "breslow" for handling of ties
# August 26 -- turned into vector notation
# Default type for dealing with tied event times is BRESLOW
# July 18, 2018 -- not used
cph.spec<-function(C.in, dat, covs=NULL, strats=NULL, offs=NULL, inits=NULL, wts=NULL, rnames=NULL, cntrl=coxph.control(), type=1) {
  t1<-grep("time",names(dat),fixed=TRUE)
  t2<-grep("tstop",names(dat),fixed=TRUE)
  case<-grep("event",names(dat),fixed=TRUE)
  
  if(!is.null(covs)) {
    cv<-which(names(dat) %in% covs)
  } else {
    cv<-NULL
  }
  
  if(!is.null(strats)) {
    s<-which(names(dat) %in% strats)
    fitme<-survival::agreg.fit(x=as.matrix(cbind(C.in,dat[,c(cv)])), y=Surv(dat[,t1],dat[,t2],dat[,case]), strata=as.numeric(strata(dat[,c(s)],shortlabel=TRUE)), method=type, offset=offs, init=inits, weights=wts, control=cntrl, rownames=rnames)
  } else {
    fitme<-survival::agreg.fit(x=as.matrix(cbind(C.in,dat[,c(cv)])), y=Surv(dat[,t1],dat[,t2],dat[,case]), strata=strats, method=type, offset=offs, init=inits, weights=wts, control=cntrl, rownames=rnames)
  }
  
  
  fityou<-list()
  
  fityou$logLik<-fitme$loglik[2]
  fityou$beta.C<-as.numeric(fitme$coefficients[1])
  fityou$beta.C.se<-sqrt(fitme$var[1,1])
  attr(fityou,"class")[1]<-"cph"
  
  return(fityou)
}

# Pre-specify the columns (numeric values) in dat to use for time (t1), tstop (t2), event (case), stratas (strats), and covariates (covs)
# Input the C.in as a vector of length=nrow(dat)
# Use BRESLOW method for handling of tied event times
# Outputs a model of class="cph" with the log-likelihood, the beta estimate for C.in and the corresponding std. error
quick.cph<-function(C.in,dat,t1,t2,
                    case,strats=NULL,covs=NULL, 
                    offs=NULL,inits=NULL,wts=NULL, 
                    rnames=NULL,cntrl=coxph.control(),type=1){
  
  if(length(strats)==0){
    if(length(covs)==0){
      fitme<-survival::agreg.fit(x=as.matrix(C.in), y=Surv(dat[,t1],dat[,t2],dat[,case]), strata=strats, method=type, offset=offs, init=inits, weights=wts, control=cntrl, rownames=rnames)
    } else if(length(covs)>0){
      fitme<-survival::agreg.fit(x=as.matrix(cbind(C.in,dat[,c(covs)])), y=Surv(dat[,t1],dat[,t2],dat[,case]), strata=strats, method=type, offset=offs, init=inits, weights=wts, control=cntrl, rownames=rnames)
    } 
  } else if(length(strats)>0){
    if(length(covs)==0){
      fitme<-survival::agreg.fit(x=as.matrix(C.in), y=Surv(dat[,t1],dat[,t2],dat[,case]), strata=as.numeric(strata(dat[,c(strats)],shortlabel=TRUE)), method=type, offset=offs, init=inits, weights=wts, control=cntrl, rownames=rnames)
    } else if(length(covs)>0){
      fitme<-survival::agreg.fit(x=as.matrix(cbind(C.in,dat[,c(covs)])), y=Surv(dat[,t1],dat[,t2],dat[,case]), strata=as.numeric(strata(dat[,c(strats)],shortlabel=TRUE)), method=type, offset=offs, init=inits, weights=wts, control=cntrl, rownames=rnames)
    } 
  }
  
  fityou<-list()
  
  fityou$logLik<-as.numeric(fitme$loglik[2])
  fityou$beta.C<-as.numeric(fitme$coefficients[1])
  fityou$beta.C.se<-sqrt(fitme$var[1,1])
  
  return(fityou)
}
# Object returned contains the following order of information: obj[1]=logLik, obj[2]=beta.C, obj[3]=beta.C.se

#Reads in model object to create variables for beta1, se(beta1), odds/hazard ratio + CI, log-likelihood and model type
#Uses logLik()
#Need to specify the model, and standard dose
getSummary=function(mod,dose=1){
  out<-tryCatch({
  
  if(attr(mod,"class")[1]=="speedglm"){
    llike=as.numeric(logLik(mod)[1])
    b1=as.numeric(summary(mod)$coefficients[2,"Estimate"])
    OR=as.numeric(exp(b1*dose))
    
    b1.se=as.numeric(summary(mod)$coefficients[2,"Std. Error"])
    
    OR.95L=as.numeric(exp(b1*dose-1.96*b1.se*dose))
    OR.95U=as.numeric(exp(b1*dose+1.96*b1.se*dose))
    
    out<-cbind(round(b1,4),round(b1.se,4),round(OR,4),round(OR.95L,4),
               round(OR.95U,4),round(llike,4),dose,"pool")
    
    outnames=c("Beta1.Est","Beta1.SE","Ratio","Ratio.95L","Ratio.95U",
               "logL","RatioDose","modtype")
    colnames(out)<-outnames
    return(out)
  }
  
  if(attr(mod,"class")[1]=="coxph"){
    llike=as.numeric(logLik(mod)[1])
    b1<-as.numeric(mod$coefficients[1])
    HR<-as.numeric(exp(b1*dose))
    
    b1.se<-as.numeric(summary(mod)$coefficients[1,"se(coef)"])
    
    HR.95L<-as.numeric(exp(b1*dose-1.96*b1.se*dose))
    HR.95U<-as.numeric(exp(b1*dose+1.96*b1.se*dose))
    
    out<-cbind(round(b1,4),round(b1.se,4),round(HR,4),round(HR.95L,4),
               round(HR.95U,4),round(llike,4),dose,"cph")
    
    outnames=c("Beta1.Est","Beta1.SE","Ratio","Ratio.95L","Ratio.95U",
               "logL","RatioDose","modtype")
    colnames(out)<-outnames
    return(out)
  }
    
  if(attr(mod,"class")[1]=="cph"){
    llike=as.numeric(mod$logLik)
    b1<-as.numeric(mod$beta.C)
    HR<-as.numeric(exp(b1*dose))
      
    b1.se<-as.numeric(mod$beta.C.se)
      
    HR.95L<-as.numeric(exp(b1*dose-1.96*b1.se*dose))
    HR.95U<-as.numeric(exp(b1*dose+1.96*b1.se*dose))
      
    out<-cbind(round(b1,4),round(b1.se,4),round(HR,4),round(HR.95L,4),
                 round(HR.95U,4),round(llike,4),dose,"cph")
    
    outnames=c("Beta1.Est","Beta1.SE","Ratio","Ratio.95L","Ratio.95U",
               "logL","RatioDose","modtype")
    colnames(out)<-outnames
    return(out)
  }
  }, error=function(e) cbind(NA, NA, NA, NA, NA, NA, NA, NA) )
  
  outnames=c("Beta1.Est","Beta1.SE","Ratio","Ratio.95L","Ratio.95U",
             "logL","RatioDose","modtype")
  colnames(out)<-outnames
  
  return(out)
}

returnHR<-function(modspec,coefname){
  ncoef<-as.numeric(length(coefname))
  HR<-numeric(length=ncoef)
  HR.95CI<-character(length=ncoef)
  Beta<-character(length=ncoef)
  param<-character(length=ncoef)
  
  for(y in 1:ncoef){
    beta.C<-as.numeric(modspec$coefficients[coefname[y]])
    se.C<-as.numeric(summary(modspec)$coefficients[coefname[y],"se(coef)"])
    HR.95L<-format(round(as.numeric(summary(modspec)$conf.int[coefname[y],"lower .95"]),3),nsmall=3)
    HR.95U<-format(round(as.numeric(summary(modspec)$conf.int[coefname[y],"upper .95"]),3),nsmall=3)
    
    HR[y]<-format(round(as.numeric(summary(modspec)$conf.int[coefname[y],"exp(coef)"]),4),nsmall=4)
    HR.95CI[y]<-paste0("(",paste0(HR.95L,paste0("-",paste0(HR.95U,")"))))
    Beta[y]<-paste(format(round(beta.C,4),nsmall=4),paste0("(",paste0(format(round(se.C,3),nsmall=3),")")))
    param[y]<-coefname[y]
  }
  resout<-cbind(param=param,Beta.SE=Beta,HR=HR,HR.95CI=HR.95CI)
  modname<-deparse(substitute(modspec))
  return(cbind(resout,logL=round(logLik(modspec),2),AIC=round(AIC(modspec),2),modname))
}
#   HALF-LIFE FINDING ALGORITHMS  ##########################
#   
#   Use the find.1half and find.2half algorithms in practice
#
# Iterates through half-lives and fits specified regressions (estimates betas) for concentration to event association
# Use speedglm OR coxph/agreg.fit, logLik(), fit.pool or fit.cph/cph.spec, library(dplyr)-bind_rows
# Requires a dataset with appropriately named vectors for each regimen for tStart, tEnd, Dose
# For modtype="cph": requires a time, tstop, event for use in the coxph(Surv(time,tstop,event)~) formula
# Edit: August 10, 2017 -- Iterations now include new agreg.fit() function instead of fit.cph() to speed calculations
#             -- may need to rerun BWHS simulation examples to use separate "stratas" and "covar" specifications
# Edit: August 24, 2017 -- Added 'centering' to indices in the 2-parameter estimation algorithm, due to issues with multiple maxima. When multiple maxima present, selects index==5 or closest index to center that maximizes the value
# Edit: November 6, 2017  -- revised CPH code to use the quick.cph function, which allows for pre-specification of the column pointers.
#                         -- revised code to allow for iteration history and printing during runs. Nominal changes in speed.
############################################################

# Multivariate-capable algorithm for finding the optimal half-life single parameter -
# Calculates Effective Exposure using function C1fun.h
find.1half=function(h0=NULL,k0=NULL,datter,modtype="cph",stdose=1,covar=NULL,stratas=NULL,iterh=NULL,printer=NULL,txtadd=NULL){
  
  ####
  ###
  #       data preparedness checks
  ###
  ####
  
  if(is.null(k0) & is.null(h0)) return(print("ERROR: Specify either k0 or h0"))
  
  if(!is.null(k0) & is.null(h0)){
    h.0<-log(2)/k0
  } else {
    h.0=h0
  }
  
  # Specify the column pointers for the most-used data vectors
  t1<-grep("time",names(datter),fixed=TRUE)
  t2<-grep("tstop",names(datter),fixed=TRUE)
  case<-grep("event",names(datter),fixed=TRUE)
  
  if(length(covar)>0) {
    cv<-which(names(datter) %in% covar)
  } else {
    cv<-NULL
  }
  
  if(length(stratas)>0) {
    s<-which(names(datter) %in% stratas)
  } else {
    s<-NULL
  }
  
  ####
  ###
  #       initial model fits
  ###
  ####
  
  hgrid<-c(h.0/2,h.0,h.0*2)  # initialize the first three half-lives
  
  # Calculate the effective exposure concentration for each half-life
  Cgrid<-sapply(1:3,function(i) C1fun.h(thalf=hgrid[i],dat=datter))
  
  # Fit the half-life specific models
  if(modtype=="cph") {
    mgrid<-lapply(1:3,function(i) quick.cph(C.in=Cgrid[,i],dat=datter,t1=t1,t2=t2,case=case,strats=s,covs=cv))
    # Pull out the model components - log likelihood, beta1, Ratio
    llgrid<-sapply(1:3,function(i) mgrid[[i]]$logLik)
    b1.grid<-sapply(1:3, function(c) mgrid[[c]]$beta.C)
  } else {
    mgrid<-lapply(1:3,function(i) fit.pool(C.in=Cgrid[,i],dat=datter,covs=covar))
    # Pull out the model components - log likelihood, beta1, Ratio
    llgrid<-sapply(1:3,function(i) as.numeric(logLik(mgrid[[i]])))
    b1.grid<-sapply(1:3, function(c) as.numeric(mgrid[[c]]$coefficients["C.in"]))
  }
  
  Ratiogrid<-sapply(1:3, function(q) exp(b1.grid[q]*stdose))
  
  rm(Cgrid,mgrid)
  
  # Set the initial difference markers to NA
  diff.h<-NA
  diff.Ratio<-NA
  diff.llike<-NA
  algostep<-0
  numiter<-0
  
  half<-hgrid[2]
  llike<-llgrid[2]
  beta1<-b1.grid[2]
  Ratioest<-Ratiogrid[2]
  
  if(length(printer)>0) {
    init.fit<-c(round(half,2),round(beta1,3),round(llike,2))
    addtxt<-ifelse(length(txtadd)>0,paste("Sim:",paste(txtadd,c(", Starting Values (Lag Half-Life, Beta, LogLik)"))),c("Starting Values (Lag Half-Life, Beta, LogLik)"))     
    print(addtxt)
    print(init.fit)
  }
  
  if(length(iterh)>0){
    # Output the initialized half-life values
    iter.hist<-data.frame(diff.h=diff.h,
                          half=half,
                          llike=round(llike,3),
                          diff.llike=diff.llike,
                          beta1=round(beta1,3),
                          Ratioest=round(Ratioest,3),
                          diff.Ratio=diff.Ratio,
                          step=algostep)
  }
  
  # Combine the logL results with the half-life params
  iterpath<-as.data.frame(cbind(hgrid,llgrid,b1.grid))
  iterpath$id<-rownames(iterpath)
  
  if(length(printer)>0) {
    addtxt<-ifelse(length(txtadd)>0,paste("Sim:",paste(txtadd,c(", Step:"))),c("Step:"))     
    print(paste(addtxt,numiter))
    print(algostep)
    print(iterpath)
  }
  iterout<-data.frame(iterpath,step=numiter)
  
  # Identify the maximum logL for the first 3 combinations
  index0<-as.numeric(iterpath$id[which.max(iterpath$llgrid)])
  if(length(index0)>0){
    index<-ifelse(any(index0==2),2,ifelse(all(index0>=2),min(index0),max(index0)))
    rm(index0)
  }else {index<-index0}
  
  
  
  ####
  ###
  #       First iterations - 
  #         Drop or increase to the area of the max - i.e. center-up
  ###
  ####
  
  while(index != 2 & numiter < 100 & (diff.llike>1e-2 | is.na(diff.llike))){
    algostep<-1
    numiter<-numiter+1
    
    llike2<-llgrid[index]
    half2<-hgrid[index]
    Ratioest2<-Ratiogrid[index]
    beta2<-b1.grid[index]
    
    diff.h<-abs(half2-half) # determine the distance between index h and center
    diff.llike<-abs(llike2-llike) # determine the distance between max logLik and center
    diff.Ratio<-abs(Ratioest2-Ratioest)  # determine the distance between index Ratio and center
    
    if(length(iterh)>0){
      # append the summary history
      iter.hist<-rbind(iter.hist,
                       cbind(diff.h=round(diff.h,2),
                             half=half2,
                             llike=round(llike2,3),
                             diff.llike=round(diff.llike,3),
                             beta1=round(beta2,3),
                             Ratioest=round(Ratioest2,3),
                             diff.Ratio=round(diff.Ratio,3),
                             step=algostep))
    }
    
    if(index==1){
      hgrid[2:3]<-hgrid[1:2]
      # Cgrid[,2:3]<-Cgrid[,1:2]
      llgrid[2:3]<-llgrid[1:2]
      b1.grid[2:3]<-b1.grid[1:2]
      Ratiogrid[2:3]<-Ratiogrid[1:2]
      
      hgrid[1]<-hgrid[2]/2
      Cnew<-C1fun.h(thalf=hgrid[1],dat=datter)
    } else if(index==3){
      hgrid[1:2]<-hgrid[2:3]
      # Cgrid[,1:2]<-Cgrid[,2:3]
      llgrid[1:2]<-llgrid[2:3]
      b1.grid[1:2]<-b1.grid[2:3]
      Ratiogrid[1:2]<-Ratiogrid[2:3]
      
      hgrid[3]<-hgrid[2]*2
      Cnew<-C1fun.h(thalf=hgrid[3],dat=datter)
    }
    
    if(modtype=="cph") {
      newmod<-quick.cph(C.in=Cnew,dat=datter,t1=t1,t2=t2,case=case,strats=s,covs=cv)
      llgrid[index]<-newmod$logLik
      b1.grid[index]<-newmod$beta.C
    } else {
      newmod<-fit.pool(C.in=Cnew,dat=datter,covs=covar)
      llgrid[index]<-as.numeric(logLik(newmod))
      b1.grid[index]<-as.numeric(newmod$coefficients["C.in"])
    }
    
    rm(Cnew, newmod)
    Ratiogrid[index]<-exp(b1.grid[index]*stdose)
    
    iterpath<-as.data.frame(cbind(hgrid,llgrid,b1.grid))
    iterpath<-iterpath[order(iterpath$hgrid),]
    iterpath$id<-rownames(iterpath)
    if(length(printer)>0) {
      addtxt<-ifelse(length(txtadd)>0,paste("Sim:",paste(txtadd,c(", Step:"))),c("Step:"))          
      print(paste(addtxt,numiter)) 
      print(algostep)
      print(iterpath)
    }
    iterout<-rbind(iterout,data.frame(iterpath,step=numiter))
    llike<-llike2
    beta1<-beta2
    Ratioest<-Ratioest2
    half<-half2
    
    index0<-as.numeric(iterpath$id[which.max(iterpath$llgrid)])
    if(length(index0)>1){
      index<-ifelse(any(index0==2),2,ifelse(all(index0>=2),min(index0),max(index0)))
      rm(index0)
    }else {index<-index0}
    
  }
  
  ####
  ###
  #  Second iterations - start once centered value is max loglik
  # Adjust the right side to the same distance from center as left
  # At this point, the algorithm sets [1] as 1/2 of [2] which is 1/2 of [3]
  #         Reset [3] to be 3*[1]
  #         Iterate through halving distance until center is no longer [2]
  ###
  ####
  
  algostep<-2
  numiter<-numiter+1
  # Set the distance marker
  diff.h<-hgrid[1]
  
  # Calculate the new half [3] info
  hgrid[3]<-3*hgrid[1]
  
  C.3<-C1fun.h(thalf=hgrid[3],dat=datter)
  
  if(modtype=="cph") {
    m.3<-quick.cph(C.in=C.3,dat=datter,t1=t1,t2=t2,case=case,strats=s,covs=cv)
    llgrid[3]<-m.3$logLik
    b1.grid[3]<-m.3$beta.C
  } else {
    m.3<-fit.pool(C.in=C.3,dat=datter,covs=covar)
    llgrid[3]<-as.numeric(logLik(m.3))
    b1.grid[3]<-as.numeric(m.3$coefficients["C.in"])
  }
  
  rm(C.3, m.3)
  Ratiogrid[3]<-exp(b1.grid[3]*stdose)
  iterpath<-as.data.frame(cbind(hgrid,llgrid,b1.grid))
  iterpath<-iterpath[order(iterpath$hgrid),]
  iterpath$id<-rownames(iterpath)
  if(length(printer)>0) {
    addtxt<-ifelse(length(txtadd)>0,paste("Sim:",paste(txtadd,c(", Step:"))),c("Step:"))          
    print(paste(addtxt,numiter)) 
    print(algostep)
    print(iterpath)
  }
  iterout<-rbind(iterout,data.frame(iterpath,step=numiter))
  
  index0<-as.numeric(iterpath$id[which.max(iterpath$llgrid)])
  if(length(index0)>1){
    index<-ifelse(any(index0==2),2,ifelse(all(index0>=2),min(index0),max(index0)))
    rm(index0)
  }else {index<-index0}
  
  while(index==2 & (diff.llike > 1e-2 | is.na(diff.llike)) & numiter < 100){
    numiter<-numiter+1
    ll2<-max(llgrid[-2]) # Find the second max logLike
    i2<-which(llgrid==ll2)
    
    diff.llike<-abs(llgrid[i2]-llgrid[2])
    diff.Ratio<-abs(Ratiogrid[i2]-Ratiogrid[2])
    
    if(length(iterh)>0){
      iter.hist <- rbind(iter.hist, 
                         data.frame(diff.h=round(diff.h,2), 
                           half=hgrid[2], 
                           llike=round(llgrid[2],3), 
                           diff.llike=round(diff.llike,3),
                           beta1=round(b1.grid[2],3),
                           Ratioest=round(Ratiogrid[2],3),
                           diff.Ratio=round(diff.Ratio,3),
                           step=algostep))    
    }
    
    # Set the distance marker
    diff.h<-diff.h/2
    hgrid[1]<-hgrid[2]-diff.h
    hgrid[3]<-hgrid[2]+diff.h
    
    C.1<-C1fun.h(thalf=hgrid[1],dat=datter)
    C.3<-C1fun.h(thalf=hgrid[3],dat=datter)
    
    if(modtype=="cph") {
      m.1<-quick.cph(C.in=C.1,dat=datter,t1=t1,t2=t2,case=case,strats=s,covs=cv)
      llgrid[1]<-m.1$logLik
      b1.grid[1]<-m.1$beta.C
      m.3<-quick.cph(C.in=C.3,dat=datter,t1=t1,t2=t2,case=case,strats=s,covs=cv)
      llgrid[3]<-m.3$logLik
      b1.grid[3]<-m.3$beta.C
    } else {
      m.1<-fit.pool(C.in=C.1,dat=datter,covs=covar)
      llgrid[1]<-as.numeric(logLik(m.1))
      b1.grid[1]<-as.numeric(m.1$coefficients["C.in"])
      m.3<-fit.pool(C.in=C.3,dat=datter,covs=covar)
      llgrid[3]<-as.numeric(logLik(m.3))
      b1.grid[3]<-as.numeric(m.3$coefficients["C.in"])
    }
    
    rm(C.3, C.1, m.3, m.1)
    Ratiogrid[1]<-exp(b1.grid[1]*stdose)
    Ratiogrid[3]<-exp(b1.grid[3]*stdose)
    
    iterpath<-as.data.frame(cbind(hgrid,llgrid,b1.grid))
    iterpath<-iterpath[order(iterpath$hgrid),]
    iterpath$id<-rownames(iterpath)
    if(length(printer)>0) {
      addtxt<-ifelse(length(txtadd)>0,paste("Sim:",paste(txtadd,c(", Step:"))),c("Step:"))          
      print(paste(addtxt,numiter)) 
      print(algostep)
      print(iterpath)
    }
    iterout<-rbind(iterout,data.frame(iterpath,step=numiter))
    
    index0<-as.numeric(iterpath$id[which.max(iterpath$llgrid)])
    if(length(index0)>1){
      index<-ifelse(any(index0==2),2,ifelse(all(index0>=2),min(index0),max(index0)))
      rm(index0)
    } else {index<-index0}
    
  }
  
  diff.llike<-abs(llgrid[index]-llgrid[2])
  diff.Ratio<-abs(Ratiogrid[index]-Ratiogrid[2])
  
  if(length(iterh)>0){
    iter.hist <- rbind(iter.hist, 
                       cbind(diff.h=round(diff.h,2), 
                             half=hgrid[index],
                             llike=round(llgrid[index],3), 
                             diff.llike=round(diff.llike,3),
                             beta1=round(b1.grid[index],3), 
                             Ratioest=round(Ratiogrid[index],3),
                             diff.Ratio=round(diff.Ratio,3),
                             step=algostep))   
  }
  
  ####
  ###
  #  Third iterations - Center direction is determined
  #  Adjust the pointer between the two maxima until sufficient stabilization in loglik
  ###
  ####
  
  while(diff.llike > 1e-2 & numiter < 100){
    numiter<-numiter+1
    algostep<-3
    
    ll2<-max(llgrid[-index]) # Find the second max logLike
    i2<-which(llgrid==ll2)

    h.1<-mean(c(hgrid[index],hgrid[i2])) # set a new half-life to half-way between the two max points
    diff.h<-abs(h.1-hgrid[index])
    
    C.1<-C1fun.h(thalf=h.1,dat=datter)  
    
    if(modtype=="cph") {
      m.1<-quick.cph(C.in=C.1,dat=datter,t1=t1,t2=t2,case=case,strats=s,covs=cv)
      llike.1<-m.1$logLik
      b1.1<-m.1$beta.C
    } else {
      m.1<-fit.pool(C.in=C.1,dat=datter,covs=covar)
      llike.1<-as.numeric(logLik(m.1))
      b1.1<-as.numeric(m.1$coefficients["C.in"])
    }
    
    rm(C.1, m.1)
    
    Ratio.1<-exp(b1.1*stdose)
    diff.llike<-abs(llike.1-llgrid[index])
    diff.Ratio<-abs(Ratio.1-Ratiogrid[index])
    
    hgrid<-c(hgrid[index],h.1,hgrid[i2])
    llgrid<-c(llgrid[index],llike.1,llgrid[i2]); llgrid<-llgrid[order(hgrid)]
    b1.grid<-c(b1.grid[index],b1.1,b1.grid[i2]); b1.grid<-b1.grid[order(hgrid)]
    Ratiogrid<-c(Ratiogrid[index],Ratio.1,Ratiogrid[i2]); Ratiogrid<-Ratiogrid[order(hgrid)]
    hgrid<-hgrid[order(hgrid)]
    
    iterpath<-as.data.frame(cbind(hgrid,llgrid,b1.grid))
    iterpath<-iterpath[order(iterpath$hgrid),]
    rownames(iterpath)<-NULL
    iterpath$id<-rownames(iterpath)
    if(length(printer)>0) {
      addtxt<-ifelse(length(txtadd)>0,paste("Sim:",paste(txtadd,c(", Step:"))),c("Step:"))          
      print(paste(addtxt,numiter)) 
      print(algostep)
      print(iterpath)
    }
    iterout<-rbind(iterout,data.frame(iterpath,step=numiter))
    
    if(length(iterh)>0){
      iter.hist <- rbind(iter.hist, 
                         cbind(diff.h=round(diff.h,2), 
                               half=h.1, 
                               llike=round(llike.1,3), 
                               diff.llike=round(diff.llike,3),
                               beta1=round(b1.1,3),
                               Ratioest=round(Ratio.1,3), 
                               diff.Ratio=round(diff.Ratio,3),
                               step=algostep))    
    }
    
    index0<-as.numeric(iterpath$id[which.max(iterpath$llgrid)])
    if(length(index0)>1){
      index<-ifelse(any(index0==2),2,ifelse(all(index0>=2),min(index0),max(index0)))
      rm(index0)
    } else {index<-index0}
  }
  
  h<-hgrid[index]
  Cfin<-C1fun.h(thalf=h,dat=datter)
   
  # Refit final model for CoxPH with complete info
  if(modtype=="cph"){
    if(!is.null(stratas)) {
      stratnew<-sapply(1:length(stratas),function(t) paste0("strata(",paste0(stratas[t],")")))
      covar2<-c(covar,stratnew)
    } else {
      covar2<-covar
    }
    m.1<-fit.cph(C.in=Cfin,dat=datter,covs=covar2)
    llike.1<-as.numeric(logLik(m.1))
    b1.1<-as.numeric(m.1$coefficients["C.in"])
  } else {
    m.1<-fit.pool(C.in=Cfin,dat=datter,covs=covar)
    llike.1<-as.numeric(logLik(m.1))
    b1.1<-as.numeric(m.1$coefficients["C.in"])
  }
  
  llike<-round(llike.1,4)
  AIC<-2*(length(m.1$coefficients)+1)-2*llike # AIC needs additional parameter for half-life estimation
  b1<-b1.1
  
  b1.se<-ifelse(modtype=="cph",
                summary(m.1)$coefficients["C.in","se(coef)"],
                summary(m.1)$coefficients["C.in","Std. Error"])
  
  Ratio<-round(exp(b1*stdose),4)
  Ratio.95L<-round(exp(b1*stdose-1.96*b1.se*stdose),4)
  Ratio.95U<-round(exp(b1*stdose+1.96*b1.se*stdose),4)
  
  out <- list()
  if(length(iterh)>0){ 
    out$iter.hist<-iter.hist
    out$niter<-dim(iter.hist)[1]
  }
  
  out$final.results<-c(Beta1.Est=round(b1,4),
                       Beta1.SE=round(b1.se,4),
                       Ratio=Ratio,
                       Ratio.95L=Ratio.95L,
                       Ratio.95U=Ratio.95U,
                       Half.in=round(h,2), 
                       Half.out=round(h,2), 
                       h0=h.0,
                       logL=llike,
                       AIC=round(AIC,4),
                       numiter=numiter,
                       modtype=modtype,
                       estalgo="1param",
                       RatioDose=stdose)
  out$final.mod<-summary(m.1)
  out$extra<-iterout
  
  return(out)
}

find.2half=function(h0=NULL,k0=NULL,modtype="cph",datter,stdose=1,covar=NULL,stratas=NULL,tol.in=1e-2,tol.out=1e-2,tol.ll=1e-3,iterh=NULL,printer=NULL,txtadd=NULL){
  
  ####
  ###
  #       data preparedness checks
  ###
  ####
  
  if(is.null(k0) & is.null(h0)) return(print("ERROR: Specify either k0 or h0"))
  
  if(!is.null(k0) & is.null(h0)){
    h.0<-log(2)/k0
  } else {
    h.0=h0
  }
  
  hgrid<-c(h.0/2,h.0,h.0*2)  # initialize the first three half-lives
  
  h.in<-hgrid
  h.out<-hgrid
  
  t1<-grep("time",names(datter),fixed=TRUE)
  t2<-grep("tstop",names(datter),fixed=TRUE)
  case<-grep("event",names(datter),fixed=TRUE)
  
  if(length(covar)>0) {
    cv<-which(names(datter) %in% covar)
  } else {
    cv<-NULL
  }
  
  if(length(stratas)>0) {
    s<-which(names(datter) %in% stratas)
  } else {
    s<-NULL
  }
  
  # Create a grid of all 9 initialized values
  hgrid0<-expand.grid(h.in=h.in,h.out=h.out)
  
  # Calculate the corresponding concentrations
  Cgrid0<-sapply(1:9,function(i) C1fun.2h(thalf=c(hgrid0$h.in[i],hgrid0$h.out[i]),dat=datter)$Conc)
  
  # Fit the initial models
  if(modtype=="cph") {
    mgrid0<-lapply(1:9,function(i) quick.cph(C.in=Cgrid0[,i],dat=datter,t1=t1,t2=t2,case=case,strats=s,covs=cv))
    # Pull out the model components - log likelihood, beta1, Ratio
    llgrid0<-sapply(1:9,function(i) mgrid0[[i]]$logLik)
    beta1.0<-sapply(1:9, function(c) mgrid0[[c]]$beta.C)
  } else {
    mgrid0<-lapply(1:9,function(i) fit.pool(C.in=Cgrid0[,i],dat=datter,covs=covar))
    # Save the initial logL's and betas for EE
    llgrid0<-sapply(1:9,function(i) as.numeric(logLik(mgrid0[[i]])))
    beta1.0<-sapply(1:9, function(c) as.numeric(mgrid0[[c]]$coefficients["C.in"]))
  }
  
  rm(Cgrid0,mgrid0)
  numiter<-0
  # Set the initial difference markers to NA
  diff.inhf<-NA
  diff.outhf<-NA
  diff.llike<-NA
  ll1<-llgrid0[5]
  hin1<-hgrid0$h.in[5]
  hout1<-hgrid0$h.in[5]
  beta1<-beta1.0[5] 
  
  if(length(printer)>0) {
    init.fit<-c(round(hin1,2),round(hout1,2),round(beta1,3),round(ll1,2))
    addtxt<-ifelse(length(txtadd)>0,paste("Sim:",paste(txtadd,c(", Starting Values (Incline, Decline, Beta, LogLik)"))),c("Starting Values (Incline, Decline, Beta, LogLik)"))     
    print(addtxt)
    print(init.fit)
  }
  
  if(length(iterh)>0){
    # Output the initialized half-life values
    iter.hist<-data.frame(diff.inhf=diff.inhf,
                          diff.outhf=diff.outhf,
                          half.in=round(hin1,2),
                          half.out=round(hout1,2),
                          llike=round(ll1,2),
                          diff.llike=diff.llike,
                          beta1=round(beta1,3),
                          Ratio=round(exp(beta1*stdose),3),
                          center=paste(round(hin1,2),round(hout1,2),sep="|"))
  }
  
  # Combine the logL results with the half-life params
  iterpath<-cbind(hgrid0,llgrid0,beta1.0)
  iterpath$id<-rownames(iterpath)
  iterpath$hname<-paste(iterpath$h.in,iterpath$h.out,sep="|")
  iterpath<-iterpath[order(iterpath$id),]
  
  if(length(printer)>0) {
    addtxt<-ifelse(length(txtadd)>0,paste("Sim:",paste(txtadd,c(", Step:"))),c("Step:"))          
    print(paste(addtxt,numiter)) 
    print(iterpath)
  }
  iterout<-data.frame(iterpath,step=numiter)
  
  # Identify the maximum logL for the first 9 combinations
  index0<-as.numeric(iterpath$id[which.max(iterpath$llgrid0)])
  if(length(index0)>0){
    index<-ifelse(any(index0==5),5,ifelse(all(index0>=5),min(index0),max(index0)))
    rm(index0)
    index0<-index
    rm(index)
  }
  
  # If the index0 is NOT centered completely, adjust the in/out grid
  
  while(index0 !=5 & numiter < 100 & (diff.llike>tol.ll | is.na(diff.llike))){
    numiter<-numiter+1
    
    # Record the first maximum
    diff.llike<-abs(iterpath$llgrid0[iterpath$id==index0]-ll1)
    diff.inhf<-abs(iterpath$h.in[iterpath$id==index0]-hin1)
    diff.outhf<-abs(iterpath$h.out[iterpath$id==index0]-hout1)
    ll1<-iterpath$llgrid0[iterpath$id==index0]
    beta1<-iterpath$beta1.0[iterpath$id==index0]
    # Update the center values
    hin1<-iterpath$h.in[iterpath$id==index0]
    hout1<-iterpath$h.out[iterpath$id==index0]
    
    if(length(iterh)>0){
      # Output the initialized half-life values
      iter.hist<-rbind(iter.hist,
                       data.frame(diff.inhf=round(diff.inhf,2),
                         diff.outhf=round(diff.outhf,2),
                         half.in=round(hin1,2),
                         half.out=round(hout1,2),
                         llike=round(ll1,2),
                         diff.llike=round(diff.llike,3),
                         beta1=round(beta1,3),
                         Ratio=round(exp(beta1*stdose),3),
                         center=paste(round(hin1,2),round(hout1,2),sep="|")))
    }
    
    if(index0==1){
      # index0==1: top left corner, expand to 1/2 of both values
      # shift in-param left
      h.in[2:3]<-h.in[1:2]
      h.in[1]<-h.in[2]/2 
      # shift out-param up 
      h.out[2:3]<-h.out[1:2]
      h.out[1]<-h.out[2]/2 
    } else if(index0==2){
      # index0==2: top middle
      # shift out-param up
      h.out[2:3]<-h.out[1:2]
      h.out[1]<-h.out[2]/2 
      # h.in stays the same
    } else if(index0==3){ 
      # index0==3: top right corner
      # shift in-param right
      h.in[1:2]<-h.in[2:3]
      h.in[3]<-h.in[2]*2 
      # shift out-param up
      h.out[2:3]<-h.out[1:2]
      h.out[1]<-h.out[2]/2 
    } else if(index0==4){ 
      # index0==4: center left side
      # shift in-param left
      h.in[2:3]<-h.in[1:2]
      h.in[1]<-h.in[2]/2 
    } else if(index0==6){ 
      # index0==6: center right side
      # shift in-param right
      h.in[1:2]<-h.in[2:3]
      h.in[3]<-h.in[2]*2 
    } else if(index0==7){ 
      # index0==7: bottom left corner
      # shift in-param left
      h.in[2:3]<-h.in[1:2]
      h.in[1]<-h.in[2]/2 
      # shift out-param down
      h.out[1:2]<-h.out[2:3]
      h.out[3]<-h.out[2]*2 
    } else if(index0==8){ 
      # index0==8: bottom middle
      # shift out-param down
      h.out[1:2]<-h.out[2:3]
      h.out[3]<-h.out[2]*2 
    } else if(index0==9){ 
      # index0==9: bottom right corner
      # shift in-param right
      h.in[1:2]<-h.in[2:3]
      h.in[3]<-h.in[2]*2 
      # shift out-param down
      h.out[1:2]<-h.out[2:3]
      h.out[3]<-h.out[2]*2 
    }
    
    # Setup a new grid with the refined incline and decline parameters
    hnew<-expand.grid(h.in=h.in,h.out=h.out)
    
    # Name the combinations to minimize calculations
    # May want to just pull from the iterpath here instead of simply removing
    hnew$hname<-paste(hnew$h.in,hnew$h.out,sep="|")
    hnew$id<-rownames(hnew)
    
    iterpath<-iterpath[,names(iterpath)!=c("id")]
    tout<-intersect(hnew$hname,iterpath$hname)
    hpull<-merge(hnew,iterpath,by=c("hname","h.in","h.out")) # find way to merge in the logL, h.in, h.out, and beta param only
    hnew<-hnew[!(hnew$hname %in% tout),] # remove the repeated obs
    
    newdim<-length(hnew$h.in)
    
    # Fit the new models
    Cfit<-sapply(1:newdim,function(i) C1fun.2h(thalf=c(hnew$h.in[i],hnew$h.out[i]),dat=datter)$Conc)
    
    if(modtype=="cph") {
      mfit<-lapply(1:newdim,function(i) quick.cph(C.in=Cfit[,i],dat=datter,t1=t1,t2=t2,case=case,strats=s,covs=cv))
      llfit<-sapply(1:newdim,function(i) mfit[[i]]$logLik)
      betafit<-sapply(1:newdim,function(i) mfit[[i]]$beta.C)
    } else {
      mfit<-lapply(1:newdim,function(i) fit.pool(C.in=Cfit[,i],dat=datter,covs=covar))
      llfit<-sapply(1:newdim,function(i) as.numeric(logLik(mfit[[i]])))
      betafit<-sapply(1:newdim,function(i) as.numeric(mfit[[i]]$coefficients["C.in"]))
    }
    
    rm(Cfit,mfit)
    
    newfits<-as.data.frame(cbind(hnew,llgrid0=llfit,beta1.0=betafit))
    
    iterpath<-suppressWarnings(dplyr::bind_rows(hpull,newfits))
    iterpath<-iterpath[order(iterpath$id),]
    rownames(iterpath)<-NULL
    if(length(printer)>0) {
      addtxt<-ifelse(length(txtadd)>0,paste("Sim:",paste(txtadd,c(", Step:"))),c("Step:"))          
      print(paste(addtxt,numiter)) 
      print(iterpath)
    }
    iterout<-rbind(iterout,data.frame(iterpath,step=numiter))
    
    index0<-as.numeric(iterpath$id[which.max(iterpath$llgrid0)])
    if(length(index0)>1){
      index<-ifelse(any(index0==5),5,ifelse(all(index0>=5),min(index0),max(index0)))
      rm(index0)
      index0<-index
      rm(index)
    }
    
  }
  
  numiter<-numiter+1
  ll1<-iterpath$llgrid0[iterpath$id==index0]
  beta1<-iterpath$beta1.0[iterpath$id==index0]
  
  # Now that centered, look at the same distance in the upper directions
  diff.inhf<-iterpath$h.in[iterpath$id==1]
  diff.outhf<-iterpath$h.out[iterpath$id==1]
  
  centin<-iterpath$h.in[iterpath$id==5]
  centout<-iterpath$h.out[iterpath$id==5]
  cent<-paste(round(centin,2),round(centout,2),sep="|")
  
  newin<-centin+diff.inhf
  newout<-centout+diff.outhf
  
  # Create new incline vector that includes two maxes bracketing mean for fixed decline
  hnew.in<-sort(c(diff.inhf,centin,newin))
  # Create new decline vector that includes two maxes bracketing mean for fixed incline
  hnew.out<-sort(c(diff.outhf,centout,newout))
  
  # Setup a new grid with the refined incline and decline parameters
  hnew<-expand.grid(h.in=hnew.in,h.out=hnew.out)
  
  # Name the combinations to minimize calculations
  hnew$hname<-paste(hnew$h.in,hnew$h.out,sep="|")
  hnew$id<-rownames(hnew)
  
  iterpath<-iterpath[,names(iterpath)!=c("id")]
  
  tout<-intersect(hnew$hname,iterpath$hname)
  hpull<-merge(hnew,iterpath,by=c("hname","h.in","h.out")) # find way to merge in the logL, h.in, h.out, and beta param only
  hnew<-hnew[!(hnew$hname %in% tout),] # remove the repeated obs
  
  newdim<-length(hnew$h.in) 
  
  # Fit the new models
  Cfit<-sapply(1:newdim,function(i) C1fun.2h(thalf=c(hnew$h.in[i],hnew$h.out[i]),dat=datter)$Conc)
  
  if(modtype=="cph") {
    mfit<-lapply(1:newdim,function(i) quick.cph(C.in=Cfit[,i],dat=datter,t1=t1,t2=t2,case=case,strats=s,covs=cv))
    llfit<-sapply(1:newdim,function(i) mfit[[i]]$logLik)
    betafit<-sapply(1:newdim,function(i) mfit[[i]]$beta.C)
  } else {
    mfit<-lapply(1:newdim,function(i) fit.pool(C.in=Cfit[,i],dat=datter,covs=covar))
    llfit<-sapply(1:newdim,function(i) as.numeric(logLik(mfit[[i]])))
    betafit<-sapply(1:newdim,function(i) as.numeric(mfit[[i]]$coefficients["C.in"]))
  }
  
  rm(Cfit,mfit)
  
  newfits<-as.data.frame(cbind(hnew,llgrid0=llfit,beta1.0=betafit))
  # index2<-as.numeric(newfits$id[newfits$llgrid0==max(newfits$llgrid0)])
  
  iterpath<-suppressWarnings(dplyr::bind_rows(hpull,newfits))
  iterpath<-iterpath[order(iterpath$id),]
  rownames(iterpath)<-NULL
  if(length(printer)>0) {
    addtxt<-ifelse(length(txtadd)>0,paste("Sim:",paste(txtadd,c(", Step:"))),c("Step:"))          
    print(paste(addtxt,numiter)) 
    print(iterpath)
  }
  iterout<-rbind(iterout,data.frame(iterpath,step=numiter))
  
  index1<-as.numeric(iterpath$id[which.max(iterpath$llgrid0)])
  
  if(length(index1)>1){
    index<-ifelse(any(index1==5),5,ifelse(all(index1>=5),min(index1),max(index1)))
    rm(index1)
    index1<-index
    rm(index)
  }
  
  if(index1!=5){
    diff.llike<-abs(iterpath$llgrid0[iterpath$id==index1]-ll1)
  }else if(index1==5){
    iternewpath<-iterpath[iterpath$id!=5,]
    llike2<-max(iternewpath$llgrid0)
    diff.llike<-abs(llike2-ll1)
    rm(llike2,iternewpath)
  }

  diff.inhf<-abs(iterpath$h.in[iterpath$id==index1]-hin1)
  diff.outhf<-abs(iterpath$h.out[iterpath$id==index1]-hout1)
  ll1<-iterpath$llgrid0[iterpath$id==index1]
  beta1<-iterpath$beta1.0[iterpath$id==index1]
  hin1<-iterpath$h.in[iterpath$id==index1]
  hout1<-iterpath$h.out[iterpath$id==index1]
  cent<-paste(round(iterpath$h.in[iterpath$id==5],2),round(iterpath$h.out[iterpath$id==5],2),sep="|")
  
  llinm1<-which(hnew.in==hin1)
  lloutm1<-which(hnew.out==hout1)
  llinm2<-0
  lloutm2<-0
  
  while(diff.llike > tol.ll & numiter < 100 & llinm1!=llinm2 & lloutm1!=lloutm2){
    numiter<-numiter+1
    if(length(iterh)>0){
      # Output the initialized half-life values
      iter.hist<-rbind(iter.hist,data.frame(diff.inhf=round(diff.inhf,2),
                                   diff.outhf=round(diff.outhf,2),
                                   half.in=round(hin1,2),
                                   half.out=round(hout1,2),
                                   llike=round(ll1,2),
                                   diff.llike=round(diff.llike,3),
                                   beta1=round(beta1,3),
                                   Ratio=round(exp(beta1*stdose),3),
                                   center=cent))
    }
    
    # Create vector of values for fixed decline
    iter.in<-iterpath[iterpath$h.out==hout1,]
    
    # Find max and second max for incline param at fixed decline
    llinm1<-as.numeric(which.max(iter.in$llgrid0)[1])
    llinm2<-as.numeric(which(iter.in$llgrid0==max(iter.in$llgrid0[-llinm1]))[1])
    h1.in<-hin1
    h2.in<-iter.in$h.in[llinm2]
    
    # Set new incline value to the mean of the two maxed values
    h3.in<-mean(c(h1.in,h2.in))
    
    # Create new incline vector that includes two maxes bracketing mean for fixed decline
    hnew.in<-sort(c(h1.in,h3.in,h2.in))
    
    # Create vector of values for fixed incline
    iter.out<-iterpath[iterpath$h.in==hin1,]
    
    # Find max and second max for decline param at fixed incline
    lloutm1<-as.numeric(which.max(iter.out$llgrid0)[1])
    lloutm2<-as.numeric(which(iter.out$llgrid0==max(iter.out$llgrid0[-lloutm1]))[1])
    h1.out<-hout1
    h2.out<-iter.out$h.out[lloutm2]
    
    # Set new decline value to the mean of the two maxed values
    h3.out<-mean(c(h1.out,h2.out))
    
    # Create new decline vector that includes two maxes bracketing mean for fixed incline
    hnew.out<-sort(c(h1.out,h3.out,h2.out))
    
    # Setup a new grid with the refined incline and decline parameters
    hnew<-expand.grid(h.in=hnew.in,h.out=hnew.out)
    
    # Name the combinations to minimize calculations
    hnew$hname<-paste(hnew$h.in,hnew$h.out,sep="|")
    hnew$id<-rownames(hnew)
    
    iterpath<-iterpath[,names(iterpath)!=c("id")]
    
    tout<-intersect(hnew$hname,iterpath$hname)
    hpull<-merge(hnew,iterpath,by=c("hname","h.in","h.out")) # find way to merge in the logL, h.in, h.out, and beta param only
    hnew<-hnew[!(hnew$hname %in% tout),] # remove the repeated obs
    
    newdim<-length(hnew$h.in)
    
    # Fit the new models
    Cfit<-sapply(1:newdim,function(i) C1fun.2h(thalf=c(hnew$h.in[i],hnew$h.out[i]),dat=datter)$Conc)
    
    if(modtype=="cph") {
      mfit<-lapply(1:newdim,function(i) quick.cph(C.in=Cfit[,i],dat=datter,t1=t1,t2=t2,case=case,strats=s,covs=cv))
      llfit<-sapply(1:newdim,function(i) mfit[[i]]$logLik)
      betafit<-sapply(1:newdim,function(i) mfit[[i]]$beta.C)
    } else {
      mfit<-lapply(1:newdim,function(i) fit.pool(C.in=Cfit[,i],dat=datter,covs=covar))
      llfit<-sapply(1:newdim,function(i) as.numeric(logLik(mfit[[i]])))
      betafit<-sapply(1:newdim,function(i) as.numeric(mfit[[i]]$coefficients["C.in"]))
    }
    
    rm(Cfit,mfit)
    
    newfits<-as.data.frame(cbind(hnew,llgrid0=llfit,beta1.0=betafit))
    
    iterpath<-suppressWarnings(dplyr::bind_rows(hpull,newfits))
    iterpath<-iterpath[order(iterpath$id),]
    rownames(iterpath)<-NULL
    if(length(printer)>0) {
      addtxt<-ifelse(length(txtadd)>0,paste("Sim:",paste(txtadd,c(", Step:"))),c("Step:"))          
      print(paste(addtxt,numiter)) 
      print(iterpath)
    }
    iterout<-rbind(iterout,data.frame(iterpath,step=numiter))
    
    index1<-as.numeric(iterpath$id[which.max(iterpath$llgrid0)])
    
    if(length(index1)>1){
      index<-ifelse(any(index1==5),5,ifelse(all(index1>=5),min(index1),max(index1)))
      rm(index1)
      index1<-index
      rm(index)
    }
    
    adjust<-ifelse(max(iterpath$llgrid0)==ll1,1,0)
    if(adjust==0){
      diff.llike<-abs(iterpath$llgrid0[iterpath$id==index1]-ll1)
    }else if(adjust==1){
      iternewpath<-iterpath[iterpath$id!=index1,]
      llike2<-max(iternewpath$llgrid0)
      diff.llike<-abs(llike2-ll1)
      rm(llike2,iternewpath)
    }
    rm(adjust)
    
    diff.inhf<-abs(iterpath$h.in[iterpath$id==index1]-hin1)
    diff.outhf<-abs(iterpath$h.out[iterpath$id==index1]-hout1)
    ll1<-iterpath$llgrid0[iterpath$id==index1]
    beta1<-iterpath$beta1.0[iterpath$id==index1]
    hin1<-iterpath$h.in[iterpath$id==index1]
    hout1<-iterpath$h.out[iterpath$id==index1]
    cent<-paste(round(iterpath$h.in[iterpath$id==5],2),round(iterpath$h.out[iterpath$id==5],2),sep="|")
  }
  
  half.in<-iterpath$h.in[iterpath$id==index1]
  half.out<-iterpath$h.out[iterpath$id==index1]
  fin.h<-cbind(half.in,half.out)
  
  # Fit the final models
  Cfin<-C1fun.2h(thalf=c(half.in,half.out),dat=datter)$Conc
  
  if(modtype=="cph") {
    if(!is.null(stratas)) {
      stratnew<-sapply(1:length(stratas),function(t) paste0("strata(",paste0(stratas[t],")")))
      covar2<-c(covar,stratnew)
    } else {
      covar2<-covar
    }
    m.1<-fit.cph(C.in=Cfin,dat=datter,covs=covar2)
  } else {
    m.1<-fit.pool(C.in=Cfin,dat=datter,covs=covar)
  }
  
  llike<-round(as.numeric(logLik(m.1)),4)
  AIC<-2*(length(m.1$coefficients)+2)-2*llike # AIC needs additional parameters for two half-life estimates
  beta1<-as.numeric(m.1$coefficients["C.in"])
  
  beta1.se<-ifelse(modtype=="cph",
                   summary(m.1)$coefficients["C.in","se(coef)"],
                   summary(m.1)$coefficients["C.in","Std. Error"])
  
  Ratio<-round(exp(beta1*stdose),4)
  Ratio.95L<-round(exp(beta1*stdose-1.96*beta1.se*stdose),4)
  Ratio.95U<-round(exp(beta1*stdose+1.96*beta1.se*stdose),4)
  
  out <- list()
  if(length(iterh)>0){ 
    out$iter.hist<-iter.hist
    out$niter<-dim(iter.hist)[1]
  }
  
  out$final.results<-c(Beta1.Est=round(beta1,4),
                       Beta1.SE=round(beta1.se,4),
                       Ratio=Ratio,
                       Ratio.95L=Ratio.95L,
                       Ratio.95U=Ratio.95U,
                       Half.in=round(half.in,2),
                       Half.out=round(half.out,2),
                       h0=h.0,
                       logL=llike,
                       AIC=round(AIC,4),
                       numiter=numiter,
                       modtype=modtype,
                       estalgo="2param",
                       RatioDose=stdose)
  out$final.mod<-summary(m.1)
  out$extra<-iterout
  
  return(out)
}

#   SIMULATION-SPECIFIC FUNCTIONS ##########################
#   
#       Functions here are for parallel processing of sims
#
#       makeDat.cph(), pullTruth.cph(), fitTruth.cph()
#
############################################################

## Used for parallel processing in BaseCase1 simulations
makeDat.cph<-function(combo=list(base1.up,base1.down,base1.ctrl),np=5000,seed=seedset){
  fullbase1<-MultiScen(combo=combo,nperscen=np,seedno=seed) 
  fullbase1<-fullbase1[order(fullbase1$time,fullbase1$ID),]
  ts<-unique(sort(fullbase1$time[fullbase1$event==TRUE]))
  
  studyt<-max(fullbase1$time)
  if(ts[1]==0) ts<-ts[-1]
  if(ts[length(ts)]!=studyt) ts<-c(ts,studyt)
  
  survbase1<-fullbase1[fullbase1$time %in% ts,]
  rm(fullbase1)
  
  survbase1$tstop<-survbase1$time
  survbase1<-survbase1[,!(names(survbase1) %in% c("time","intlen"))]
  survbase1<-survbase1[order(survbase1$tstop,survbase1$ID),]
  
  loc<-match(ts,survbase1$tstop)
  loc1<-loc[-1]
  loc2<-c(loc[-c(1,2)]-1,length(survbase1$tstop))
  rm(loc)
  repl<-loc2-loc1+1
  tnew<-rep(ts[-length(ts)], times=repl)
  repz<-as.numeric(length(survbase1$tstop)-length(tnew))
  survbase1$time<-c(rep(0,repz),tnew)
  rm(tnew,repz,ts,loc1,loc2,repl,studyt)
  
  survbase1<-survbase1[!is.na(survbase1$tstop),]

  survbase1<-survbase1[order(survbase1$time,survbase1$ID),]
  return(survbase1)
}

# Used for parallel analysis in the BaseCase 1 simulations
# Pulls the relevant columns for analyzing CoxPH in "truth" values
pullTruth.cph<-function(datin){
  datout<-datin[,names(datin) %in% c("time","tstop","event","currC","currD","everD","scen.num","ID")]
  return(datout)
}

# For parallel processing of the BaseCase 1
# Fits CoxPH models for the "truth" parameters
fitTruth.cph<-function(datin,a,b,c,up,dn,t1,t2,case){
  
  time.s<-proc.time()
  true.res<-survival::agreg.fit(x=as.matrix(datin[,a]), y=Surv(datin[,t1],datin[,t2],datin[,case]), strata=NULL, method=1, offset=NULL, init=NULL, weights=NULL, control=coxph.control(), rownames=NULL)
  time.t<-round((proc.time()-time.s)[3],1)
  fittrue<-list()
  fittrue$logLik<-true.res$loglik[2]
  fittrue$beta.C<-as.numeric(true.res$coefficients[1])
  fittrue$beta.C.se<-sqrt(true.res$var[1,1])
  attr(fittrue,"class")[1]="cph"
  rm(true.res)
  new.true<-tryCatch({as.data.frame(cbind(getSummary(fittrue,dose=1),estalgo="trueEE",fit.time=time.t))},  error=function(e) as.data.frame(cbind(Beta1.Est=NA,Beta1.SE=NA,Ratio=NA,Ratio.95L=NA,Ratio.95U=NA,Half.in=NA,Half.out=NA,h0=NA,logL=NA,AIC=NA,numiter=NA,modtype="cph",estalgo="trueEE",RatioDose=1)))
  rm(fittrue,time.s,time.t)
  
  time.s<-proc.time()
  true.dose<-survival::agreg.fit(x=as.matrix(datin[,b]), y=Surv(datin[,t1],datin[,t2],datin[,case]), strata=NULL, method=1, offset=NULL, init=NULL, weights=NULL, control=coxph.control(), rownames=NULL)
  time.t<-round((proc.time()-time.s)[3],1)
  fitdose<-list()
  fitdose$logLik<-true.dose$loglik[2]
  fitdose$beta.C<-as.numeric(true.dose$coefficients[1])
  fitdose$beta.C.se<-sqrt(true.dose$var[1,1])
  attr(fitdose,"class")[1]="cph"
  rm(true.dose)
  new.dose<-tryCatch({as.data.frame(cbind(getSummary(fitdose,dose=1),estalgo="DoseMod",fit.time=time.t))}, error=function(e) as.data.frame(cbind(Beta1.Est=NA,Beta1.SE=NA,Ratio=NA,Ratio.95L=NA,Ratio.95U=NA,Half.in=NA,Half.out=NA,h0=NA,logL=NA,AIC=NA,numiter=NA,modtype="cph",estalgo="DoseMod",RatioDose=1)))
  rm(fitdose,time.s,time.t)
  
  time.s<-proc.time()
  true.ever<-survival::agreg.fit(x=as.matrix(datin[,c]), y=Surv(datin[,t1],datin[,t2],datin[,case]), strata=NULL, method=1, offset=NULL, init=NULL, weights=NULL, control=coxph.control(), rownames=NULL)
  time.t<-round((proc.time()-time.s)[3],1)
  fitever<-list()
  fitever$logLik<-true.ever$loglik[2]
  fitever$beta.C<-as.numeric(true.ever$coefficients[1])
  fitever$beta.C.se<-sqrt(true.ever$var[1,1])
  attr(fitever,"class")[1]="cph"
  rm(true.ever)
  new.ever<-tryCatch({as.data.frame(cbind(getSummary(fitever,dose=1),estalgo="EverMod",fit.time=time.t))}, error=function(e) as.data.frame(cbind(Beta1.Est=NA,Beta1.SE=NA,Ratio=NA,Ratio.95L=NA,Ratio.95U=NA,Half.in=NA,Half.out=NA,h0=NA,logL=NA,AIC=NA,numiter=NA,modtype="cph",estalgo="EverMod",RatioDose=1)))
  rm(fitever,time.s,time.t)

  time.s<-proc.time()
  true.cpn<-survival::agreg.fit(x=as.matrix(datin[,c(up,dn)]), y=Surv(datin[,t1],datin[,t2],datin[,case]), strata=NULL, method=1, offset=NULL, init=NULL, weights=NULL, control=coxph.control(), rownames=NULL)
  time.t<-round((proc.time()-time.s)[3],1)
  fitcpn<-list()
  fitcpn$logLik<-true.cpn$loglik[2]
  fitcpn2<-list()
  fitcpn2$logLik<-true.cpn$loglik[2]
  fitcpn$beta.C<-as.numeric(true.cpn$coefficients[1])
  fitcpn$beta.C.se<-sqrt(true.cpn$var[1,1])
  fitcpn2$beta.C<-as.numeric(true.cpn$coefficients[2])
  fitcpn2$beta.C.se<-sqrt(true.cpn$var[2,2])
  attr(fitcpn,"class")[1]="cph"
  attr(fitcpn2,"class")[1]="cph"
  rm(true.cpn)
  new.cpn1<-tryCatch({as.data.frame(cbind(getSummary(fitcpn,dose=1),estalgo="CatModUp",fit.time=time.t))}, error=function(e) as.data.frame(cbind(Beta1.Est=NA,Beta1.SE=NA,Ratio=NA,Ratio.95L=NA,Ratio.95U=NA,Half.in=NA,Half.out=NA,h0=NA,logL=NA,AIC=NA,numiter=NA,modtype="cph",estalgo="CatModUp",RatioDose=1)))
  new.cpn2<-tryCatch({as.data.frame(cbind(getSummary(fitcpn2,dose=1),estalgo="CatModDown",fit.time=time.t))}, error=function(e) as.data.frame(cbind(Beta1.Est=NA,Beta1.SE=NA,Ratio=NA,Ratio.95L=NA,Ratio.95U=NA,Half.in=NA,Half.out=NA,h0=NA,logL=NA,AIC=NA,numiter=NA,modtype="cph",estalgo="CatModDown",RatioDose=1)))
  rm(fitcpn,fitcpn2,time.s,time.t)
  
  new.cpn<-rbind(new.cpn1,new.cpn2)  
  fin<-suppressWarnings(dplyr::bind_rows(list(new.true,new.dose,new.ever,new.cpn)))
  fin
}

# For parallel processing of the BaseCase 1
# Fits Pooled Logistic models for the "truth" parameters
# Default number of lag parameters is 1
fitTruth.pl<-function(datin,a,b,c,up,dn,case,truep=1){
  
  time.s<-proc.time()
  true.res<-speedglm::speedglm(datin[,c(case)]~datin[,c(a)],family=binomial(),data=datin)
  time.t<-round((proc.time()-time.s)[3],1)
  new.true<-tryCatch({as.data.frame(cbind(getSummary(true.res,dose=1),estalgo="trueEE",fit.time=time.t))},  error=function(e) as.data.frame(cbind(Beta1.Est=NA,Beta1.SE=NA,Ratio=NA,Ratio.95L=NA,Ratio.95U=NA,logL=NA,modtype="pool",estalgo="trueEE",RatioDose=1)))
  llike<-as.numeric(as.character(new.true$logL))
  new.true$AIC<-2*(2+truep)-2*llike # Intercept, Beta and number of lag param in true model
  rm(time.s,time.t,llike)
  
  time.s<-proc.time()
  true.dose<-speedglm::speedglm(datin[,c(case)]~datin[,c(b)],family=binomial(),data=datin)
  time.t<-round((proc.time()-time.s)[3],1)
  new.dose<-tryCatch({as.data.frame(cbind(getSummary(true.dose,dose=1),estalgo="DoseMod",fit.time=time.t))}, error=function(e) as.data.frame(cbind(Beta1.Est=NA,Beta1.SE=NA,Ratio=NA,Ratio.95L=NA,Ratio.95U=NA,logL=NA,modtype="pool",estalgo="DoseMod",RatioDose=1)))
  llike<-as.numeric(as.character(new.dose$logL))
  new.dose$AIC<-4-2*llike # Intercept and Beta estimated
  rm(llike,time.s,time.t)
  
  time.s<-proc.time()
  true.ever<-speedglm::speedglm(datin[,c(case)]~datin[,c(c)],family=binomial(),data=datin)
  time.t<-round((proc.time()-time.s)[3],1)
  new.ever<-tryCatch({as.data.frame(cbind(getSummary(true.ever,dose=1),estalgo="EverMod",fit.time=time.t))}, error=function(e) as.data.frame(cbind(Beta1.Est=NA,Beta1.SE=NA,Ratio=NA,Ratio.95L=NA,Ratio.95U=NA,logL=NA,modtype="pool",estalgo="EverMod",RatioDose=1)))
  llike<-as.numeric(as.character(new.ever$logL))
  new.ever$AIC<-4-2*llike # Intercept and Beta estimated
  rm(time.s,time.t,llike)
  
  time.s<-proc.time()
  true.cpn<-speedglm::speedglm(datin[,c(case)]~datin[,c(up)]+datin[,c(dn)],family=binomial(),data=datin)
  time.t<-round((proc.time()-time.s)[3],1)
  
  llike=as.numeric(logLik(true.cpn)[1])
  AIC=6-2*llike # Two estimated parameters in the model + intercept
  b1.c=as.numeric(summary(true.cpn)$coefficients[2,"Estimate"])
  OR.c=as.numeric(exp(b1.c))
  
  b1.c.se=as.numeric(summary(true.cpn)$coefficients[2,"Std. Error"])
  
  OR.c.95L=as.numeric(exp(b1.c-1.96*b1.c.se))
  OR.c.95U=as.numeric(exp(b1.c+1.96*b1.c.se))
  
  out.c<-cbind(round(b1.c,4),round(b1.c.se,4),round(OR.c,4),round(OR.c.95L,4),
               round(OR.c.95U,4),round(llike,4),round(AIC,4))
  
  b1.p=as.numeric(summary(true.cpn)$coefficients[3,"Estimate"])
  OR.p=as.numeric(exp(b1.p))
  
  b1.p.se=as.numeric(summary(true.cpn)$coefficients[3,"Std. Error"])
  
  OR.p.95L=as.numeric(exp(b1.p-1.96*b1.p.se))
  OR.p.95U=as.numeric(exp(b1.p+1.96*b1.p.se))
  
  out.p<-cbind(round(b1.p,4),round(b1.p.se,4),round(OR.p,4),round(OR.p.95L,4),
               round(OR.p.95U,4),round(llike,4),round(AIC,4))
  
  outnames=c("Beta1.Est","Beta1.SE","Ratio","Ratio.95L","Ratio.95U","logL","AIC")
  colnames(out.c)<-outnames
  colnames(out.p)<-outnames
  
  new.cpn1<-as.data.frame(cbind(out.c,modtype="pool",estalgo="CatModUp",fit.time=time.t,RatioDose=1))
  new.cpn2<-as.data.frame(cbind(out.p,modtype="pool",estalgo="CatModDown",fit.time=time.t,RatioDose=1))
  rm(time.s,time.t)
  
  new.cpn<-rbind(new.cpn1,new.cpn2)  
  new.cpn$AIC<-as.numeric(as.character(new.cpn$AIC))
  fin<-suppressWarnings(dplyr::bind_rows(new.true,new.dose,new.ever,new.cpn))
  fin
}


#   HESSIAN DERIVATION FUNCTIONS ##########################
#   
#       Functions here are for calculating the first and second derivatives 
#           for the 1 and 2 lag parameter Effective Exposure
#           Used in the half-life finding algorithms to compute SE
#
#       C1fn.k, C1fn.h (in top portion), C1fn.k12, C1fn.h12
#       C2fn.k, C2fn.h, C2fn.k1, C2fn.h1, C2fn.k2, C2fn.h2
#       C3fn.k, C3fn.h, C3fn.k1, C3fn.h1, C3fn.k2, C3fn.h2, C3fn.k1k2, C3fn.h1h2
#       CTfun.k, CTfun.h, CTfun2.k, CTfun2.h
#       timesums1, timesums2, timesums1b, timesums2b
#
############################################################

C1fn.k=function(d,s,e,k){
  return(d*(exp(-k*e)-exp(-k*s)))
}
C1fn.k12<-function(d,s,e,k1,k2){
  return(d*(1-exp(-k1*(s-e)))*exp(-k2*e))
}
C1fn.h12<-function(d,s,e,h1,h2){
  return(d*(1-exp(-log(2)*(s-e)/h1))*exp(-log(2)*e/h2))
}
C2fn.k=function(d,s,e,k){
  return(d*(s*exp(-k*s)-e*exp(-k*e)))
}
C2fn.h=function(d,s,e,h){
  return(d*(log(2)/(h^2))*(e*exp(-log(2)*e/h)-s*exp(-log(2)*s/h)))
}
C2fn.k1<-function(d,s,e,k1,k2){
  return(d*(s-e)*exp(-k1*(s-e)-k2*e))
}
C2fn.h1<-function(d,s,e,h1,h2){
  return(d*(s-e)*(-log(2)/(h1*h1))*exp(-(log(2)*(s-e)/h1))*exp(-(log(2)*e/h2)))
}
C2fn.k2<-function(d,s,e,k1,k2){
  return(d*(-e)*(exp(-k2*e)-exp(-k1*(s-e)-k2*e)))
}
C2fn.h2<-function(d,s,e,h1,h2){
  return(d*e*log(2)/(h2*h2)*exp(-(log(2)*e/h2))*(1-exp(-(log(2)*(s-e)/h1))))
}
C3fn.k=function(d,s,e,k){
  return(d*((e^2)*exp(-k*e)-(s^2)*exp(-k*s)))
}
C3fn.h=function(d,s,e,h){
  # a<-((-2)*e*log(2)/(h^3))*d*exp(-e*log(2)/h)
  # b<-((e*log(2)/(h^2))^2)*d*exp(-e*log(2)/h)
  # c<-((-2)*s*log(2)/(h^3))*d*exp(-s*log(2)/h)
  # f<-((s*log(2)/(h^2))^2)*d*exp(-s*log(2)/h)
  # return((a+b)-(c+f))
  return(d*(log(2)/(h^3))*((-2*e*exp(-log(2)*e/h))+((e^2)*(log(2)/h)*exp(-log(2)*e/h))+(2*s*exp(-log(2)*s/h))-((s^2)*(log(2)/h)*exp(-log(2)*s/h))))
}
C3fn.k1<-function(d,s,e,k1,k2){
  return(-d*((s-e)^2)*exp(-k1*(s-e)-k2*e))
}
C3fn.h1<-function(d,s,e,h1,h2){
  return(d*(s-e)*log(2)/(h1*h1)*exp(-log(2)*(e)/h2)*exp(-log(2)*(s-e)/h1)*((2/h1)-(log(2)*(s-e))/(h1*h1)))
}
C3fn.k2<-function(d,s,e,k1,k2){
  return(d*(e^2)*(exp(-k2*e)-(exp(-k1*(s-e)-k2*e))))
}
C3fn.h2<-function(d,s,e,h1,h2){
  return(d*exp(-log(2)*e/h2)*(1-exp(-log(2)*(s-e)/h1))*e*log(2)/(h2*h2)*((2/h2)-(log(2)/(h2*h2)*e)))
}
C3fn.k1k2<-function(d,s,e,k1,k2){
  return(-d*e*(s-e)*exp(-k1*(s-e)-k2*e))
}
C3fn.h1h2<-function(d,s,e,h1,h2){
  return(-d*(s-e)*e*(log(2))*(log(2))/(h1*h1)/(h2*h2)*exp(-log(2)*e/h2)*exp(-log(2)*(s-e)/h1))
}
CTfun.k=function(thalf=NULL,k=NULL,dat){
  Ntimes=length(grep("^Dose",names(dat)))
  Snames=grep("^tStart",names(dat))
  Enames=grep("^tEnd",names(dat))
  Dnames=grep("^Dose",names(dat))
  
  if(is.null(k) & is.null(thalf)) return(print("ERROR: Specify either k or thalf"))
  
  if(is.null(k) & !is.null(thalf)) k=log(2)/thalf
  
  C1=lapply(1:Ntimes,function(q) C1fn.k(d=dat[,Dnames[q]],s=dat[,Snames[q]],e=dat[,Enames[q]],k=k))
  C1tot=Reduce("+",C1)
  c2=lapply(1:Ntimes,function(q) C2fn.k(d=dat[,Dnames[q]],s=dat[,Snames[q]],e=dat[,Enames[q]],k=k))
  C2tot=Reduce("+",c2)
  c3=lapply(1:Ntimes,function(q) C3fn.k(d=dat[,Dnames[q]],s=dat[,Snames[q]],e=dat[,Enames[q]],k=k))
  C3tot=Reduce("+",c3)
  return(cbind(Conc=C1tot,C2=C2tot,C3=C3tot))
}
CTfun.h=function(thalf=NULL,k=NULL,dat){
  Ntimes=length(grep("^Dose",names(dat)))
  Snames=grep("^tStart",names(dat))
  Enames=grep("^tEnd",names(dat))
  Dnames=grep("^Dose",names(dat))
  
  if(is.null(k) & is.null(thalf)) return(print("ERROR: Specify either k or thalf"))
  
  
  C1=lapply(1:Ntimes,function(q) C1fn.h(d=dat[,Dnames[q]],s=dat[,Snames[q]],e=dat[,Enames[q]],h=thalf))
  C1tot=Reduce("+",C1)
  c2=lapply(1:Ntimes,function(q) C2fn.h(d=dat[,Dnames[q]],s=dat[,Snames[q]],e=dat[,Enames[q]],h=thalf))
  C2tot=Reduce("+",c2)
  c3=lapply(1:Ntimes,function(q) C3fn.h(d=dat[,Dnames[q]],s=dat[,Snames[q]],e=dat[,Enames[q]],h=thalf))
  C3tot=Reduce("+",c3)
  return(cbind(Conc=C1tot,C2=C2tot,C3=C3tot))
}
CTfun2.k=function(thalf=NULL,k=NULL,dat){
  Ntimes=length(grep("^Dose",names(dat)))
  Snames=grep("^tStart",names(dat))
  Enames=grep("^tEnd",names(dat))
  Dnames=grep("^Dose",names(dat))
  
  if(is.null(k) & is.null(thalf)) return(print("ERROR: Specify either k or thalf"))
  
  if(is.null(k) & !is.null(thalf)) {
    k1=log(2)/thalf[1]
    k2=log(2)/thalf[2]
  }
  
  C1=lapply(1:Ntimes,function(q) C1fn.k12(d=dat[,Dnames[q]],s=dat[,Snames[q]],e=dat[,Enames[q]],k1=k1,k2=k2))
  C1tot=Reduce("+",C1)
  
  c2.1=lapply(1:Ntimes,function(q) C2fn.k1(d=dat[,Dnames[q]],s=dat[,Snames[q]],e=dat[,Enames[q]],k1=k1,k2=k2))
  C.k1=Reduce("+",c2.1)
  c2.2=lapply(1:Ntimes,function(q) C2fn.k2(d=dat[,Dnames[q]],s=dat[,Snames[q]],e=dat[,Enames[q]],k1=k1,k2=k2))
  C.k2=Reduce("+",c2.2)
  
  c3.1=lapply(1:Ntimes,function(q) C3fn.k1(d=dat[,Dnames[q]],s=dat[,Snames[q]],e=dat[,Enames[q]],k1=k1,k2=k2))
  C2.k1=Reduce("+",c3.1)
  c3.2=lapply(1:Ntimes,function(q) C3fn.k2(d=dat[,Dnames[q]],s=dat[,Snames[q]],e=dat[,Enames[q]],k1=k1,k2=k2))
  C2.k2=Reduce("+",c3.2)
  c3.12=lapply(1:Ntimes,function(q) C3fn.k1k2(d=dat[,Dnames[q]],s=dat[,Snames[q]],e=dat[,Enames[q]],k1=k1,k2=k2))
  C2.k1k2=Reduce("+",c3.12)
  
  return(cbind(C=C1tot,C.k1=C.k1,C.k2=C.k2,C2.k1=C2.k1,C2.k2=C2.k2,C2.k1k2=C2.k1k2))
}
CTfun2.h=function(thalf=NULL,k=NULL,dat){
  Ntimes=length(grep("^Dose",names(dat)))
  Snames=grep("^tStart",names(dat))
  Enames=grep("^tEnd",names(dat))
  Dnames=grep("^Dose",names(dat))
  
  if(is.null(k) & is.null(thalf)) return(print("ERROR: Specify either k or thalf"))
  
  h1=thalf[1]
  h2=thalf[2]
  
  C1=lapply(1:Ntimes,function(q) C1.new(d=dat[,Dnames[q]],s=dat[,Snames[q]],e=dat[,Enames[q]],h1=h1,h2=h2))
  C1tot=Reduce("+",C1)
  
  c2.1=lapply(1:Ntimes,function(q) C2fn.h1(d=dat[,Dnames[q]],s=dat[,Snames[q]],e=dat[,Enames[q]],h1=h1,h2=h2))
  C.h1=Reduce("+",c2.1)
  c2.2=lapply(1:Ntimes,function(q) C2fn.h2(d=dat[,Dnames[q]],s=dat[,Snames[q]],e=dat[,Enames[q]],h1=h1,h2=h2))
  C.h2=Reduce("+",c2.2)
  
  c3.1=lapply(1:Ntimes,function(q) C3fn.h1(d=dat[,Dnames[q]],s=dat[,Snames[q]],e=dat[,Enames[q]],h1=h1,h2=h2))
  C2.h1=Reduce("+",c3.1)
  c3.2=lapply(1:Ntimes,function(q) C3fn.h2(d=dat[,Dnames[q]],s=dat[,Snames[q]],e=dat[,Enames[q]],h1=h1,h2=h2))
  C2.h2=Reduce("+",c3.2)
  c3.12=lapply(1:Ntimes,function(q) C3fn.h1h2(d=dat[,Dnames[q]],s=dat[,Snames[q]],e=dat[,Enames[q]],h1=h1,h2=h2))
  C2.h1h2=Reduce("+",c3.12)
  
  return(cbind(C=C1tot,C.h1=C.h1,C.h2=C.h2,C2.h1=C2.h1,C2.h2=C2.h2,C2.h1h2=C2.h1h2))
}
## Calculate across risk-sets for CPH models in OPEE
timesums1<-function(b1,Ct,C2,C3,y,p){
  A.1<-sum(p*y)
  risk<-exp(p)
  A.2b<-sum(Ct*y)
  A.2l<-b1*sum(C2*y)
  A.3<-b1*sum(C3*y)
  B.1<-sum(Ct*risk)
  B.2b<-sum(Ct*Ct*risk)
  B.2l<-sum(C2*risk*(1+b1*Ct))
  C.1<-sum(risk)
  C.2<-sum(b1*C2*risk)
  C.3<-sum(b1*risk*(C3+b1*C2*C2))
  m<-sum(y)
  
  dbeta<-A.2b-m*(B.1/C.1)
  dlam<-A.2l-m*(C.2/C.1)
  ddbeta<-m*(((B.1^2)-B.2b*C.1)/(C.1^2))
  ddlam<-A.3-m*((C.3*C.1)-(C.2^2))/(C.1^2)
  ddbl<-(A.2l/b1)-m*((B.2l*C.1)-(C.2*B.1))/(C.1^2)
  
  u<-c(dbeta,dlam)
  I<-matrix(c(ddbeta,ddbl,ddbl,ddlam),nrow=2)
  llik<-A.1-m*log(C.1)
  
  return(list(u,I,llik))
}
## Calculate across risk-sets for CPH models in TPEE
timesums2<-function(b1,Ct,dC.1,dC.2,d2C.1,d2C.2,d2C.12,y,p){
  A.1<-sum(p*y)
  risk<-exp(p)
  A.2b<-sum(Ct*y)
  A.4<-b1*sum(dC.1*y)
  A.5<-b1*sum(dC.2*y)
  A.6<-b1*sum(d2C.1*y)
  A.7<-b1*sum(d2C.2*y)
  A.8<-sum(b1*d2C.12*y)
  B.1<-sum(Ct*risk)
  B.2b<-sum(Ct*Ct*risk)
  B.2.1<-sum(dC.1*risk*(1+b1*Ct))
  B.2.2<-sum(dC.2*risk*(1+b1*Ct))
  C.1<-sum(risk)
  C.4<-sum(b1*dC.1*risk)
  C.5<-sum(b1*dC.2*risk)
  C.6<-sum(b1*risk*(d2C.1+b1*dC.1*dC.1))
  C.7<-sum(b1*risk*(d2C.2+b1*dC.2*dC.2))
  C.8<-sum(b1*risk*(d2C.12+b1*dC.1*dC.2))
  m<-sum(y)
  
  dbeta<-A.2b-m*(B.1/C.1)
  dlam1<-A.4-m*(C.4/C.1)
  dlam2<-A.5-m*(C.5/C.1)
  ddbeta<-m*(((B.1*B.1)-(B.2b*C.1))/(C.1*C.1))
  ddlam1<-A.6-m*((C.6*C.1)-(C.4*C.4))/(C.1*C.1)
  ddlam2<-A.7-m*((C.7*C.1)-(C.5*C.5))/(C.1*C.1)
  ddlam12<-A.8-m*(((C.8*C.1)-(C.4*C.5))/(C.1*C.1))
  ddbl1<-(A.4/b1)-m*((B.2.1*C.1)-(C.4*B.1))/(C.1*C.1)
  ddbl2<-(A.5/b1)-m*((B.2.2*C.1)-(C.5*B.1))/(C.1*C.1)
  llik<-A.1-m*log(C.1)
  
  u<-c(dbeta,dlam1,dlam2)
  I<-matrix(c(ddbeta,ddbl1,ddbl2,ddbl1,ddlam1,ddlam12,ddbl2,ddlam12,ddlam2),nrow=3)
  return(list(u,I,llik))
}

## Calculate asymptotic variances for CPH OPEE param
BetaH.SEcph<-function(datter,t1,t2,case,cv,s,h,stdose){
  Clarge<-CTfun.h(thalf=h,dat=datter)
  
  if(!is.null(s)) {
    fitme<-survival::agreg.fit(x=as.matrix(cbind(Clarge[,1],datter[,c(cv)])), y=Surv(datter[,t1],datter[,t2],datter[,case]), strata=as.numeric(strata(datter[,c(s)],shortlabel=TRUE)), method=1, offset=NULL, init=NULL, weights=NULL, control=coxph.control(), rownames=NULL)
  } else {
    fitme<-survival::agreg.fit(x=as.matrix(cbind(Clarge[,1],datter[,c(cv)])), y=Surv(datter[,t1],datter[,t2],datter[,case]), strata=NULL, method=1, offset=NULL, init=NULL, weights=NULL, control=coxph.control(), rownames=NULL)
  }
  
  beta1<-as.numeric(fitme$coefficients[1])
  
  pred<-fitme$linear.predictors
  
  gett<-cbind(Clarge,pred=pred,case=datter[,case],tstop=datter[,t2],strat=datter[,c(s)])
  rm(Clarge,pred,fitme)
  
  yvec<-which(colnames(gett)=="case")
  pvec<-which(colnames(gett)=="pred")
  C<-which(colnames(gett)=="Conc")
  C2<-which(colnames(gett)=="C2")
  C3<-which(colnames(gett)=="C3")
  
  if(length(s)>0) {
    s2<-which(colnames(gett)=="strat")
    gett2<-split.data.frame(gett,f=list(gett[,"tstop"],gett[,c(s2)]))
  } else {
    gett2<-split.data.frame(gett,f=list(gett[,"tstop"]))
  }
  
  rm(gett)
  flo<-lapply(1:length(gett2), function(t) unlist(timesums1(b1=beta1, Ct=gett2[[t]][,c(C)], C2=gett2[[t]][,c(C2)], C3=gett2[[t]][,c(C3)],y=gett2[[t]][,c(yvec)],p=gett2[[t]][,c(pvec)]),use.names = F))
  
  fly<-do.call(rbind,flo)
  rm(flo)
  I1<-sum(fly[,3],na.rm=T)
  I2<-sum(fly[,4],na.rm=T)
  I3<-sum(fly[,5],na.rm=T)
  I4<-sum(fly[,6],na.rm=T)
  Imat<-matrix(c(I1,I2,I3,I4),nrow=2)
  
  sehb<-sqrt(abs(diag(solve(-Imat))))
  rm(fly,Imat)
  
  In.HSE<-sehb[2]
  Beta1.HSE<-sehb[1]
  In.95U<-h+1.96*sehb[2]
  In.95L<-h-1.96*sehb[2]
  Ratio.H95U<-exp(beta1*stdose+1.96*sehb[1]*stdose)
  Ratio.H95L<-exp(beta1*stdose-1.96*sehb[1]*stdose)
  
  return(c(Beta1.HSE=round(Beta1.HSE,4),Ratio.H95L=round(Ratio.H95L,4),Ratio.H95U=round(Ratio.H95U,4),In.HSE=round(In.HSE,3),In.95L=round(In.95L,2),In.95U=round(In.95U,2)))
}

## Calculate asymptotic variances for CPH TPEE param
Beta2H.SEcph<-function(datter,t1,t2,case,cv,s,hin,hout,stdose){
  Clarge<-CTfun2.h(thalf=c(hin,hout),dat=datter)
  
  if(length(s)>0) {
    fitme<-survival::agreg.fit(x=as.matrix(cbind(Clarge[,1],datter[,c(cv)])), y=Surv(datter[,t1],datter[,t2],datter[,case]), strata=as.numeric(strata(datter[,c(s)],shortlabel=TRUE)), method=1, offset=NULL, init=NULL, weights=NULL, control=coxph.control(), rownames=NULL)
  } else {
    fitme<-survival::agreg.fit(x=as.matrix(cbind(Clarge[,1],datter[,c(cv)])), y=Surv(datter[,t1],datter[,t2],datter[,case]), strata=NULL, method=1, offset=NULL, init=NULL, weights=NULL, control=coxph.control(), rownames=NULL)
  }
  
  beta1<-as.numeric(fitme$coefficients[1])
  
  pred<-fitme$linear.predictors
  
  gett<-cbind(Clarge,pred=pred,case=datter[,case],tstop=datter[,t2],strat=datter[,c(s)])
  rm(Clarge,pred,fitme)
  
  C<-which(colnames(gett)=="C")
  C.h1<-which(colnames(gett)=="C.h1")
  C.h2<-which(colnames(gett)=="C.h2")
  C2.h1<-which(colnames(gett)=="C2.h1")
  C2.h2<-which(colnames(gett)=="C2.h2")
  C2.h1h2<-which(colnames(gett)=="C2.h1h2")
  yvec<-which(colnames(gett)=="case")
  pvec<-which(colnames(gett)=="pred")
  
  if(length(s)>0) {
    s2<-which(colnames(gett)=="strat")
    gett2<-split.data.frame(gett,f=list(gett[,"tstop"],gett[,c(s2)]))
  } else {
    gett2<-split.data.frame(gett,f=list(gett[,"tstop"]))
  }
  
  rm(gett)
  
  flo<-lapply(1:length(gett2), function(t) unlist(timesums2(b1=beta1, Ct=gett2[[t]][,c(C)], dC.1=gett2[[t]][,c(C.h1)], dC.2=gett2[[t]][,c(C.h2)], d2C.1=gett2[[t]][,c(C2.h1)],d2C.2=gett2[[t]][,c(C2.h2)],d2C.12=gett2[[t]][,c(C2.h1h2)],y=gett2[[t]][,c(yvec)],p=gett2[[t]][,c(pvec)])))
  fly<-do.call(rbind,flo)
  rm(flo)
  
  I1<-sum(fly[,4],na.rm=T)
  I2<-sum(fly[,5],na.rm=T)
  I3<-sum(fly[,6],na.rm=T)
  I4<-sum(fly[,7],na.rm=T)
  I5<-sum(fly[,8],na.rm=T)
  I6<-sum(fly[,9],na.rm=T)
  I7<-sum(fly[,10],na.rm=T)
  I8<-sum(fly[,11],na.rm=T)
  I9<-sum(fly[,12],na.rm=T)
  Imat<-matrix(c(I1,I2,I3,I4,I5,I6,I7,I8,I9),nrow=3)
  
  se2hb<-sqrt(abs(diag(solve(-Imat))))
  rm(fly,Imat)
  
  Ratio.H95L<-exp(beta1*stdose-1.96*se2hb[1]*stdose)
  Ratio.H95U<-exp(beta1*stdose+1.96*se2hb[1]*stdose)
  In.95L<-hin-1.96*se2hb[2]
  In.95U<-hin+1.96*se2hb[2]
  Out.95L<-hout-1.96*se2hb[3]
  Out.95U<-hout+1.96*se2hb[3]
  Beta1.HSE<-se2hb[1]
  In.HSE<-se2hb[2]
  Out.HSE<-se2hb[3]
 
  return(c(Beta1.HSE=round(Beta1.HSE,4),Ratio.H95L=round(Ratio.H95L,4),Ratio.H95U=round(Ratio.H95U,4),In.HSE=round(In.HSE,3),In.95L=round(In.95L,2),In.95U=round(In.95U,2),Out.HSE=round(Out.HSE,3),Out.95L=round(Out.95L,2),Out.95U=round(Out.95U,2)))
}

## Calculate asymptotic variances for LOGISTIC OPEE param
BetaH.SEpl<-function(inh,datset,stdose=1){
  Clarge<-CTfun.h(thalf=inh,dat=datset)
  
  fitme<-glm(datset$event~Clarge[,1],family=binomial(),data=data.frame(cbind(datset,Clarge)))
  
  beta1<-as.numeric(fitme$coefficients[2])
  
  pred<-fitme$fitted.values
  
  C2<-Clarge[,2]
  C3<-Clarge[,3]
  C<-Clarge[,1]
  y<-datset$event
  ddbl<-C2*(y-pred-beta1*C*pred*(1-pred))
  ddlam<-C3*beta1*(y-pred)-(C2^2)*(beta1^2)*pred*(1-pred)
  ddbeta<-(-1)*(C^2)*pred*(1-pred)
  
  llike1<-y*log(pred)+(1-y)*log(1-pred)
  totllike<-sum(llike1,na.rm=T)
  
  I1<-sum(ddbeta,na.rm=T)
  I2<-sum(ddbl,na.rm=T)
  I3<-sum(ddbl,na.rm=T)
  I4<-sum(ddlam,na.rm=T)
  Imat<-matrix(c(I1,I2,I3,I4),nrow=2)
  sehb<-sqrt(abs(diag(solve(-Imat))))

  Ratio.H95L<-exp(beta1*stdose-1.96*sehb[1]*stdose)
  Ratio.H95U<-exp(beta1*stdose+1.96*sehb[1]*stdose)
  In.95L<-inh-1.96*sehb[2]
  In.95U<-inh+1.96*sehb[2]
  Beta1.HSE<-sehb[1]
  In.HSE<-sehb[2]

  return(c(Beta1.HSE=round(Beta1.HSE,4),Ratio.H95L=round(Ratio.H95L,4),Ratio.H95U=round(Ratio.H95U,4),In.HSE=round(In.HSE,3),In.95L=round(In.95L,2),In.95U=round(In.95U,2)))
}

## Calculate asymptotic variances for LOGISTIC TPEE param
Beta2H.SEpl<-function(inh,outh,datset,stdose=1){
  Clarge<-CTfun2.h(thalf=c(inh,outh),dat=datset)
  
  fitme<-glm(datset$event~Clarge[,1],family=binomial(),data=data.frame(cbind(datset,Clarge)))
  
  beta1<-as.numeric(fitme$coefficients[2])
  
  pred<-fitme$fitted.values
  
  C.h1<-Clarge[,2]
  C.h2<-Clarge[,3]
  C2.h1<-Clarge[,4]
  C2.h2<-Clarge[,5]
  C2.h1h2<-Clarge[,6]
  C<-Clarge[,1]
  y<-datset$event
  
  ddbl1<-C.h1*(y-pred-beta1*C*pred*(1-pred))
  ddbl2<-C.h2*(y-pred-beta1*C*pred*(1-pred))
  ddlam1<-C2.h1*beta1*(y-pred)-(C.h1^2)*(beta1^2)*pred*(1-pred)
  ddlam2<-C2.h2*beta1*(y-pred)-(C.h2^2)*(beta1^2)*pred*(1-pred)
  ddlam12<-C2.h1h2*beta1*(y-pred)-C.h2*C.h1*(beta1^2)*pred*(1-pred)
  ddbeta<-(-1)*(C^2)*pred*(1-pred)
  
  llike1<-y*log(pred)+(1-y)*log(1-pred)
  totllike<-sum(llike1,na.rm=T)
  
  I1<-sum(ddbeta,na.rm=T)
  I2<-sum(ddbl1,na.rm=T)
  I3<-sum(ddbl2,na.rm=T)
  I4<-sum(ddbl1,na.rm=T)
  I5<-sum(ddlam1,na.rm=T)
  I6<-sum(ddlam12,na.rm=T)
  I7<-sum(ddbl2,na.rm=T)
  I8<-sum(ddlam12,na.rm=T)
  I9<-sum(ddlam2,na.rm=T)
  Imat<-matrix(c(I1,I2,I3,I4,I5,I6,I7,I8,I9),nrow=3)
  sehb<-sqrt(abs(diag(solve(-Imat))))

  Ratio.H95L<-exp(beta1*stdose-1.96*sehb[1]*stdose)
  Ratio.H95U<-exp(beta1*stdose+1.96*sehb[1]*stdose)
  In.95L<-inh-1.96*sehb[2]
  In.95U<-inh+1.96*sehb[2]
  Out.95L<-outh-1.96*sehb[3]
  Out.95U<-outh+1.96*sehb[3]
  Beta1.HSE<-sehb[1]
  In.HSE<-sehb[2]
  Out.HSE<-sehb[3]
  
  return(c(Beta1.HSE=round(Beta1.HSE,4),Ratio.H95L=round(Ratio.H95L,4),Ratio.H95U=round(Ratio.H95U,4),In.HSE=round(In.HSE,3),In.95L=round(In.95L,2),In.95U=round(In.95U,2),Out.HSE=round(Out.HSE,3),Out.95L=round(Out.95L,2),Out.95U=round(Out.95U,2)))
}
