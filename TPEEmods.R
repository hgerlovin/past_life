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
  startsim <- as.numeric( argv[1] )
  datloc <-argv[2]
  outlab<-argv[3]
}
startindex<-4*(startsim-1)+1
endindex<-startindex+3 # 4 at a time

setwd(datloc)
outFile<-paste0(outlab,paste0(startindex,".csv"))

registerDoParallel(cores=2)     #parallel 

#Need to load the necessary R packages onto each computing core/node
tpeeme <- foreach(SimNum = startindex:endindex, .packages=c("reshape","plyr","dplyr","survival","speedglm"), .combine=rbind) %dopar% {
  outF<-paste0("sim",paste0(SimNum,".rds"))
  survbase1<-readRDS(outF)
  
  # MAKE SURE TO ORDER THE DATA BY TIME AND THEN ID
  # FOR COX-MODEL PURPOSES, PRESORT THE DATA WITH LATEST EVENT TIMES AT TOP
  survbase1<-survbase1[order(survbase1$time,survbase1$ID,decreasing=T),]
  
  # FIND THE "TRUTH" COLUMNS 
  a<-grep("currC",names(survbase1)) # POINTER FOR SIMULATED EXPOSURE TRUTH
  b<-grep("currD",names(survbase1)) # POINTER FOR CURRENT EXPOSURE
  c<-grep("everD",names(survbase1)) # POINTER FOR HISTORY OF EXPOSURE (1=EVER VS. 0=NEVER)
  cpn<-grep("scen.num",names(survbase1)) # POINTER FOR EXPOSURE GROUPS
  
  # - REMOVE COLUMNS NEEDED FOR EE COMPUTATION, FREE UP SPACE FOR "TRUTH COMPUTATIONS"
  tdat<-survbase1[,-c(a,b,c,cpn)]
  
  # MEMORY DUMP - REMOVE INITIAL SIMULATED DATAFRAME AND USED POINTERS
  rm(survbase1,a,b,c,cpn)
  
  st<-proc.time()
  tpee.res<-find.2half(h0=60,datter=tdat)$final.results
  tpee.rest<-as.numeric(round((proc.time()-st)[3],1))
  
  # Specify the column pointers for the most-used data vectors
  t1<-grep("time",names(tdat),fixed=TRUE)
  t2<-grep("tstop",names(tdat),fixed=TRUE)
  case<-grep("event",names(tdat),fixed=TRUE)
  cv<-NULL
  s<-NULL
  stdose<-1
  
  st<-proc.time()
  newres<-tryCatch({Beta2H.SEcph(datter=tdat,t1=t1,t2=t2,case=case,cv=cv,s=s,hin=as.numeric(tpee.res[6]),hout=as.numeric(tpee.res[7]),stdose=stdose)}, error=function(e) c(Beta1.HSE=NA,Ratio.H95L=NA,Ratio.H95U=NA,In.HSE=NA,In.95L=NA,In.95U=NA,Out.HSE=NA,Out.95L=NA,Out.95U=NA))
  hessiant<-as.numeric(round((proc.time()-st)[3],1))
  
  full.time<-tpee.rest+hessiant
  outme<-as.data.frame(t(c(tpee.res,newres,fit.time=full.time,sim=SimNum)))
  
  return(outme)
}
rownames(tpeeme)<-NULL

write.csv(tpeeme,file=outFile,row.names=FALSE)
rm(tpeeme)
