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
nullorfits <- foreach(SimNum = startindex:endindex, .packages=c("reshape","plyr","dplyr","survival","speedglm"), .combine=rbind, .errorhandling=c("remove")) %dopar% {
  outF<-paste0("sim",paste0(SimNum,".rds"))
  survbase1<-readRDS(outF)
  
  # MAKE SURE TO ORDER THE DATA BY TIME AND THEN ID
  # FOR COX-MODEL PURPOSES, PRESORT THE DATA WITH LATEST EVENT TIMES AT TOP
  survbase1<-survbase1[order(survbase1$time,survbase1$ID,decreasing=T),]
  
  # FIND THE "TRUTH" COLUMNS 
  a<-grep("currC",names(survbase1)) # POINTER FOR SIMULATED EXPOSURE TRUTH
  b<-grep("currD",names(survbase1)) # POINTER FOR CURRENT EXPOSURE
  c<-grep("everD",names(survbase1)) # POINTER FOR HISTORY OF EXPOSURE (1=EVER VS. 0=NEVER)
  cpn<-grep("scen.num",names(survbase1))

  # - REMOVE COLUMNS NEEDED FOR EE COMPUTATION, FREE UP SPACE FOR "TRUTH COMPUTATIONS"
  tdat<-survbase1[,-c(a,b,c,cpn)]
  
  # MEMORY DUMP - REMOVE INITIAL SIMULATED DATAFRAME AND USED POINTERS
  rm(survbase1,a,b,c)
    
  newh<-c(1,10,100,1000)
  # Calculate the effective exposure concentration for each half-life
  Cgrid<-sapply(1:4,function(i) C1fun.h(thalf=newh[i],dat=tdat))
  extramods<-lapply(1:4,function(a) cbind(getSummary(mod=cph.spec(C.in=Cgrid[,a],dat=tdat),dose=1),estalgo=paste0("FixHalf:",newh[a])))
  emods<-do.call(rbind,extramods)
  finres<-cbind(emods,sim=SimNum)
  finres
  
}

rownames(nullorfits)<-NULL

# Analytic outputs to save
write.csv(nullorfits,file=outFile,row.names=FALSE)
rm(nullorfits)
