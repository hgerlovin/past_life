library(foreach)
library(doParallel)
library(parallel)

#Call the source file that has user-defined functions
source("/projectnb/lagest/Inner_22JAN2018.R")

#foreach and doParallel packages will send the environmental variables and functions to each core/node
#Detect how many cores are available on the system
#get R arguments from the command line
#Get aruments from the command line
argv <- commandArgs(TRUE)
# Check if the command line is not empty and convert values to numerical values
if (length(argv) > 0){
  startsim <- as.numeric( argv[1] )
}

#Number of simulations (create dataset and analyze) per scenario
set.seed(25) # use the same seed to generate all the parallels
nSim<-1000
seednum<-sample(1:1000000,size=nSim)
startindex<-4*(startsim-1)+1
endindex<-startindex+3 # 4 at a time

# BASECASE 1 PARAMETER SCENARIOS - GENERATE THE UNDERLYING RISK CURVES TO SAMPLE FROM
base1.up<-ScenSpec(half=1,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.up<-base1.up[base1.up$time!=0,]
base1.down<-ScenSpec(half=1,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
base1.down<-base1.down[base1.down$time!=0,]
base1.ctrl<-ScenSpec(half=1,st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.ctrl<-base1.ctrl[base1.ctrl$time!=0,]

registerDoParallel(cores=2)     #parallel 

#Need to load the necessary R packages onto each computing core/node
runsets <- foreach(SimNum = startindex:endindex, .packages=c("reshape","plyr","dplyr","survival","speedglm"), .combine=rbind, .errorhandling=c("remove")) %dopar% {
  
  seed<-as.integer(seednum[SimNum])
  
  # CREATE THE SURVIVAL DATASET FOR BASECASE 1
  survbase1<-makeDat.cph(combo=list(base1.up,base1.down,base1.ctrl),np=10000,seed=seed) 

  # MAKE SURE TO ORDER THE DATA BY TIME AND THEN ID
  # FOR COX-MODEL PURPOSES, PRESORT THE DATA WITH LATEST EVENT TIMES AT TOP
  survbase1<-survbase1[order(survbase1$time,survbase1$ID,decreasing=T),]
  
  # FIND THE "TRUTH" COLUMNS FROM THE TRIMMED DATASET
  a<-grep("currC",names(survbase1)) # POINTER FOR SIMULATED EXPOSURE TRUTH
  b<-grep("currD",names(survbase1)) # POINTER FOR CURRENT EXPOSURE
  c<-grep("everD",names(survbase1)) # POINTER FOR HISTORY OF EXPOSURE (1=EVER VS. 0=NEVER)
  cpn<-grep("scen.num",names(survbase1)) # POINTER FOR EXPOSURE GROUPS
  
  # - REMOVE COLUMNS NEEDED FOR EE COMPUTATION, FREE UP SPACE FOR "TRUTH COMPUTATIONS"
  tdat<-survbase1[,-c(a,b,c,cpn)]
  
  # MEMORY DUMP - REMOVE INITIAL SIMULATED DATAFRAME AND USED POINTERS
  rm(survbase1,a,b,c,cpn)
  
  st<-proc.time()
  opee.res<-find.1half(h0=60,datter=tdat)$final.results
  opee.rest<-as.numeric(round((proc.time()-st)[3],1))
  
  # Specify the column pointers for the most-used data vectors
  t1<-grep("time",names(tdat),fixed=TRUE)
  t2<-grep("tstop",names(tdat),fixed=TRUE)
  case<-grep("event",names(tdat),fixed=TRUE)
  cv<-NULL
  s<-NULL
  stdose<-1
  
  st<-proc.time()
  newres<-tryCatch({BetaH.SEcph(datter=tdat,t1=t1,t2=t2,case=case,cv=cv,s=s,h=as.numeric(opee.res[6]),stdose=stdose)}, error=function(e) c(Beta1.HSE=NA,Ratio.H95L=NA,Ratio.H95U=NA,In.HSE=NA,In.95L=NA,In.95U=NA))
  hessiant<-as.numeric(round((proc.time()-st)[3],1))
  
  full.time<-opee.rest+hessiant
  outme<-as.data.frame(t(c(opee.res,newres,fit.time=full.time,sim=SimNum)))
  
  st<-proc.time()
  tpee.res<-find.2half(h0=60,datter=tdat)$final.results
  tpee.rest<-as.numeric(round((proc.time()-st)[3],1))
  
  st<-proc.time()
  new2res<-tryCatch({Beta2H.SEcph(datter=tdat,t1=t1,t2=t2,case=case,cv=cv,s=s,hin=as.numeric(tpee.res[6]),hout=as.numeric(tpee.res[7]),stdose=stdose)}, error=function(e) c(Beta1.HSE=NA,Ratio.H95L=NA,Ratio.H95U=NA,In.HSE=NA,In.95L=NA,In.95U=NA,Out.HSE=NA,Out.95L=NA,Out.95U=NA))
  hessian2t<-as.numeric(round((proc.time()-st)[3],1))
  
  full2.time<-tpee.rest+hessian2t
  outme2<-as.data.frame(t(c(tpee.res,new2res,fit.time=full2.time,sim=SimNum)))
  
  out2<-suppressWarnings(bind_rows(outme2,outme))
 
  return(out2)
}
rownames(runsets)<-NULL

outFile<-paste0("/project/lagest/Half1_EE/Half1_EE",paste0(startindex,".csv"))
# Analytic outputs to save
write.csv(runsets,file=outFile,row.names=FALSE)
rm(runsets)

