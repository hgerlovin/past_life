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
if (length(argv) > 0){
  nCores <- as.numeric( argv[1] )/2
  simdat <- as.numeric( argv[2] )
  datloc <-argv[3]
  outlab <-argv[4]
}

setwd(datloc)
outFile<-paste0(outlab,paste0(simdat,".csv"))

outF<-paste0("sim",paste0(simdat,".rds"))
survbase1<-readRDS(outF)

# MAKE SURE TO ORDER THE DATA BY TIME AND THEN ID
# FOR COX-MODEL PURPOSES, PRESORT THE DATA WITH LATEST EVENT TIMES AT TOP
survbase1<-survbase1[order(survbase1$time,survbase1$ID,decreasing=T),]

listid<-unique(survbase1$ID)
nID<-length(listid)
nSim<-100
seednum=sample(1:1000000,size=nSim)

registerDoParallel(cores=nCores)     #parallel 

#Need to load the necessary R packages onto each computing core/node
boot.cph <- foreach(SimNum = 1:nSim, .packages=c("reshape","dplyr","survival"), .combine=c("rbind"), .errorhandling=c("remove")) %dopar% {
  set.seed(seednum[SimNum])
  forIDs<-sort(sample(listid,nID,replace=T))
  uniIDs<-sort(unique(forIDs))
  nUniID<-sapply(1:length(uniIDs), function(x) sum(forIDs==uniIDs[x]))
  setIDs<-sapply(1:max(nUniID), function(x) uniIDs[nUniID>x-1])
  temp2<-lapply(1:max(nUniID), function(x) survbase1[survbase1$ID %in% setIDs[[x]],])
  
  temp<-do.call(rbind,temp2)
  temp<-temp[order(temp$time,temp$ID,decreasing=T),]
  
  st<-proc.time()
  opee.res<-find.1half(h0=100,datter=temp)$final.results
  opee.rest<-as.numeric(round((proc.time()-st)[3],1))
  
  # Specify the column pointers for the most-used data vectors
  t1<-grep("time",names(temp),fixed=TRUE)
  t2<-grep("tstop",names(temp),fixed=TRUE)
  case<-grep("event",names(temp),fixed=TRUE)
  cv<-NULL
  s<-NULL
  stdose<-1
  
  st<-proc.time()
  newres<-BetaH.SEcph(datter=temp,t1=t1,t2=t2,case=case,cv=cv,s=s,h=as.numeric(opee.res[6]),stdose=stdose)
  hessiant<-as.numeric(round((proc.time()-st)[3],1))
  
  full.time<-opee.rest+hessiant
  outme<-c(opee.res,newres,fit.time=full.time)
  
  res<-c(outme,bootnum=SimNum,bootseed=seednum[SimNum])
  return(res)
}

rownames(boot.cph)=NULL
# Analytic outputs to save
write.csv(boot.cph, file=outFile, row.names=FALSE)
rm(boot.cph)
