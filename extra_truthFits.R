library(foreach)
library(doParallel)
library(parallel)

#Call the source file that has user-defined functions
source("/projectnb/lagest/Inner_13NOV2017.R")

#foreach and doParallel packages will send the environmental variables and functions to each core/node
#Detect how many cores are available on the system
#get R arguments from the command line
#Get aruments from the command line
argv <- commandArgs(TRUE)
# Check if the command line is not empty and convert values to numerical values
if (length(argv) > 0){
  nCores <- as.numeric( argv[1] )/2
  startsim <- as.numeric( argv[2] )
  datloc <-argv[3]
  outlab<-argv[4]
}
startindex<-5*(startsim-1)+1
endindex<-startindex+4 # 5 at a time

setwd(datloc)
outFile<-paste0(outlab,paste0(startindex,".csv"))

registerDoParallel(cores=nCores)     #parallel 

#Need to load the necessary R packages onto each computing core/node
truthme <- foreach(SimNum = startindex:endindex, .packages=c("reshape","plyr","dplyr","survival","speedglm"), .combine=rbind, .errorhandling=c("remove")) %dopar% {
  outF<-paste0("sim",paste0(SimNum,".rds"))
  survbase1<-readRDS(outF)
  
  # MAKE SURE TO ORDER THE DATA BY TIME AND THEN ID
  # FOR COX-MODEL PURPOSES, PRESORT THE DATA WITH LATEST EVENT TIMES AT TOP
  survbase1<-survbase1[order(survbase1$time,survbase1$ID,decreasing=T),]
  
  # BREAK UP THE DATASET TO SIMPLIFY COMPUTATIONAL MATRICES 
  Dnames<-grep("^Dose",names(survbase1))
  Snames<-grep("^tStart",names(survbase1))
  Enames<-grep("^tEnd",names(survbase1))
  
  # - REMOVE COLUMNS NEEDED FOR EE COMPUTATION, FREE UP SPACE FOR "TRUTH COMPUTATIONS"
  tdat<-survbase1[,-c(Dnames,Snames,Enames)]
  
  # MEMORY DUMP - REMOVE INITIAL SIMULATED DATAFRAME AND USED POINTERS
  rm(survbase1,Dnames,Snames,Enames)
  
  # FIND THE "TRUTH" COLUMNS FROM THE TRIMMED DATASET
  cpn<-grep("scen.num",names(tdat)) # POINTER FOR EXPOSURE GROUPS
  tdat$upgrp<-ifelse(tdat[,cpn]==1,1,0)
  tdat$downgrp<-ifelse(tdat[,cpn]==2,1,0)
  up<-grep("upgrp",names(tdat))
  dn<-grep("downgrp",names(tdat))
  
  # FIND THE COXPH MODEL OUTCOME COLUMNS IN THE TRIMMED DATASET
  t1<-grep("time",names(tdat)) # POINTER FOR INTERVAL START TIME
  t2<-grep("tstop",names(tdat)) # POINTER FOR INTERVAL STOP TIME
  case<-grep("event",names(tdat)) # POINTER FOR INTERVAL EVENT
  
  time.s<-proc.time()
  true.cpn<-agreg.fit(x=as.matrix(tdat[,c(up,dn)]), y=Surv(tdat[,t1],tdat[,t2],tdat[,case]), strata=NULL, method=1, offset=NULL, init=NULL, weights=NULL, control=coxph.control(), rownames=NULL)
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
  outme<-cbind(new.cpn,sim=as.integer(SimNum))  
  
  outme
}

rownames(truthme)<-NULL

# Analytic outputs to save
write.csv(truthme,file=outFile,row.names=FALSE)
rm(truthme)
