#Call the source file that has user-defined functions
source("/projectnb/lagest/Inner_27JAN2018.R")

#foreach and doParallel packages will send the environmental variables and functions to each core/node
#Detect how many cores are available on the system
#get R arguments from the command line
#Get aruments from the command line
argv <- commandArgs(TRUE)
# Check if the command line is not empty and convert values to numerical values
if (length(argv) > 0){
  sim <- as.numeric( argv[1] )
}

#Number of simulations (create dataset and analyze) per scenario
set.seed(25) # use the same seed to generate all the parallels
nSim<-1000
seednum<-sample(1:1000000,size=nSim)

# BASECASE 1 PARAMETER SCENARIOS - GENERATE THE UNDERLYING RISK CURVES TO SAMPLE FROM
base1.up1<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.up1<-base1.up1[base1.up1$time!=0,]
base1.up2<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=2,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.up2<-base1.up2[base1.up2$time!=0,]
base1.down1<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
base1.down1<-base1.down1[base1.down1$time!=0,]
base1.down2<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=2,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
base1.down2<-base1.down2[base1.down2$time!=0,]
base1.ctrl<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.ctrl<-base1.ctrl[base1.ctrl$time!=0,]

  
  seed<-as.integer(seednum[sim])
  
  # CREATE THE SURVIVAL DATASET FOR BASECASE 1
  ptm<-proc.time() # START TIMING FOR COMPUTATIONAL SPEED ASSESSMENT
  survbase1<-makeDat.cph(combo=list(base1.up1,base1.up2,base1.down1,base1.down2,base1.ctrl),np=c(5000,5000,5000,5000,10000),seed=seed) 
  sim.time<-as.numeric(round((proc.time()-ptm)[3],1)) # STOP TIMING - OUTPUT IN LATER FILE FOR TIME-TO-GENERATE-DATASET

  # MAKE SURE TO ORDER THE DATA BY TIME AND THEN ID
  # FOR COX-MODEL PURPOSES, PRESORT THE DATA WITH LATEST EVENT TIMES AT TOP
  survbase1<-survbase1[order(survbase1$time,survbase1$ID,decreasing=T),]
  
  t1<-grep("time",names(survbase1)) # POINTER FOR INTERVAL START TIME
  t2<-grep("tstop",names(survbase1)) # POINTER FOR INTERVAL STOP TIME
  case<-grep("event",names(survbase1)) # POINTER FOR INTERVAL EVENT
  
  # CALCULATE THE SIMULATED DATASET'S TOTAL NUMBER OF EVENTS, TOTAL NUMBER OF SUBJECTS, AND TOTAL UNIQUE EVENT TIMES
  tot.events<-as.integer(nrow(survbase1[survbase1[,case]==TRUE,])) # CALCULATE THE TOTAL NUMBER OF EVENTS
  tot.n<-as.integer(length(unique(survbase1$ID))) # CALCULATE THE TOTAL NUMBER OF SUBJECTS
  tot.times<-as.integer(length(unique(sort(survbase1[survbase1[,case]==TRUE,c(t1)])))) # CALCULATE THE TOTAL NUMBER OF UNIQUE EVENT TIMES
  
  # Save all the dataset descriptives
  descripds<-c(sim.time=sim.time,tot.events=tot.events,tot.n=tot.n,tot.times=tot.times,sim=as.integer(sim),seed=seed)
  
  rm(sim.time,tot.events,tot.n,tot.times,seed,base1.ctrl,base1.up1,base1.up2,base1.down1,base1.down2)
  
  # FIND THE "TRUTH" COLUMNS FROM THE TRIMMED DATASET
  a<-grep("currC",names(survbase1)) # POINTER FOR SIMULATED EXPOSURE TRUTH
  b<-grep("currD",names(survbase1)) # POINTER FOR CURRENT EXPOSURE
  c<-grep("everD",names(survbase1)) # POINTER FOR HISTORY OF EXPOSURE (1=EVER VS. 0=NEVER)

  cpn<-grep("scen.num",names(survbase1)) # POINTER FOR EXPOSURE GROUPS
  survbase1$upgrp<-ifelse(survbase1[,cpn] %in% c(1,2),1,0)
  survbase1$downgrp<-ifelse(survbase1[,cpn] %in% c(3,4),1,0)
  up<-grep("upgrp",names(survbase1))
  dn<-grep("downgrp",names(survbase1))
  
  # RUN TRUTH ANALYSES USING PRE-DETERMINED POINTER INPUT
  trueRows<-fitTruth.cph(datin=survbase1,a=a,b=b,c=c,t1=t1,t2=t2,up=up,dn=dn,case=case)
  
  # - REMOVE COLUMNS NEEDED FOR EE COMPUTATION, FREE UP SPACE FOR "TRUTH COMPUTATIONS"
  tdat<-survbase1[,-c(a,b,c,cpn,up,dn)]
  
  # MEMORY DUMP - REMOVE INITIAL SIMULATED DATAFRAME AND USED POINTERS
  rm(survbase1,a,b,c,up,dn,t1,t2,case,cpn)
  
  st<-proc.time()
  opee.res<-find.1half(h0=100,datter=tdat)$final.results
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
  outme<-as.data.frame(t(c(opee.res,newres,fit.time=full.time,sim=sim)))
  
  st<-proc.time()
  tpee.res<-find.2half(h0=100,datter=tdat)$final.results
  tpee.rest<-as.numeric(round((proc.time()-st)[3],1))
  
  st<-proc.time()
  new2res<-tryCatch({Beta2H.SEcph(datter=tdat,t1=t1,t2=t2,case=case,cv=cv,s=s,hin=as.numeric(tpee.res[6]),hout=as.numeric(tpee.res[7]),stdose=stdose)}, error=function(e) c(Beta1.HSE=NA,Ratio.H95L=NA,Ratio.H95U=NA,In.HSE=NA,In.95L=NA,In.95U=NA,Out.HSE=NA,Out.95L=NA,Out.95U=NA))
  hessian2t<-as.numeric(round((proc.time()-st)[3],1))
  
  full2.time<-tpee.rest+hessian2t
  outme2<-as.data.frame(t(c(tpee.res,new2res,fit.time=full2.time,sim=sim)))
  
  out2<-suppressWarnings(bind_rows(outme,outme2,trueRows))
  out3<-cbind(out2,as.data.frame(t(descripds)))
  rm(out2,outme,descripds,trueRows,tdat)
  
rownames(out3)<-NULL

outFile<-paste0("/project/lagest/Dose_full/DoseBC_full",paste0(sim,".csv"))
# Analytic outputs to save
write.csv(out3,file=outFile,row.names=FALSE)
rm(out3)
