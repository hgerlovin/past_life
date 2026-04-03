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
  a<-grep("currC",names(tdat)) # POINTER FOR SIMULATED EXPOSURE TRUTH
  b<-grep("currD",names(tdat)) # POINTER FOR CURRENT EXPOSURE
  c<-grep("everD",names(tdat)) # POINTER FOR HISTORY OF EXPOSURE (1=EVER VS. 0=NEVER)
  cpn<-grep("scen.num",names(tdat)) # POINTER FOR EXPOSURE GROUPS
  tdat$upgrp<-ifelse(tdat[,cpn]==1,1,0)
  tdat$downgrp<-ifelse(tdat[,cpn]==2,1,0)
  up<-grep("upgrp",names(tdat))
  dn<-grep("downgrp",names(tdat))
  
  # FIND THE COXPH MODEL OUTCOME COLUMNS IN THE TRIMMED DATASET
  t1<-grep("time",names(tdat)) # POINTER FOR INTERVAL START TIME
  t2<-grep("tstop",names(tdat)) # POINTER FOR INTERVAL STOP TIME
  case<-grep("event",names(tdat)) # POINTER FOR INTERVAL EVENT
  
  # RUN TRUTH ANALYSES USING PRE-DETERMINED POINTER INPUT
  trueRows<-fitTruth.cph(datin=tdat,a=a,b=b,c=c,up=up,dn=dn,t1=t1,t2=t2,case=case)
  outme<-cbind(trueRows,sim=as.integer(SimNum))  
  
  outme
}

rownames(truthme)<-NULL

# Analytic outputs to save
write.csv(truthme,file=outFile,row.names=FALSE)
rm(truthme)
