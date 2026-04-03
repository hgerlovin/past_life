library(foreach)
library(doParallel)
library(parallel)

#Call the source file that has user-defined functions
source("/projectnb/lagest/Inner_13NOV2017.R")

#foreach and doParallel packages will send the environmental variables and functions to each core/node
inspect<-read.csv("/project/lagest/NAinvestigate.csv")
reruns<-inspect$sim[inspect$scen=="half1"]
rm(inspect)

setwd("/projectnb/lagest/Datasets/BC1_half1")
#Number of simulations (create dataset and analyze) per scenario
set.seed(25) # use the same seed to generate all the parallels
nSim<-1000
seednum<-sample(1:1000000,size=nSim)
startindex<-1
endindex<-length(reruns)

# BASECASE 1 PARAMETER SCENARIOS - GENERATE THE UNDERLYING RISK CURVES TO SAMPLE FROM
base1.up<-ScenSpec(half=1,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.up<-base1.up[base1.up$time!=0,]
base1.down<-ScenSpec(half=1,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
base1.down<-base1.down[base1.down$time!=0,]
base1.ctrl<-ScenSpec(half=1,st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.ctrl<-base1.ctrl[base1.ctrl$time!=0,]

registerDoParallel(cores=3)     #parallel 

#Need to load the necessary R packages onto each computing core/node
createdsets <- foreach(SimNum = startindex:endindex, .packages=c("reshape","plyr","dplyr"), .combine=rbind) %dopar% {
  
  sim<-reruns[SimNum]
  seed<-as.integer(seednum[sim])
  
  # CREATE THE SURVIVAL DATASET FOR BASECASE 1
  ptm<-proc.time() # START TIMING FOR COMPUTATIONAL SPEED ASSESSMENT
  survbase1<-makeDat.cph(combo=list(base1.up,base1.down,base1.ctrl),np=10000,seed=seed) 
  sim.time<-as.numeric(round((proc.time()-ptm)[3],1)) # STOP TIMING - OUTPUT IN LATER FILE FOR TIME-TO-GENERATE-DATASET
  
  outF<-paste0("sim",paste0(sim,".rds"))
  saveRDS(survbase1,outF)
  
  t1<-grep("time",names(survbase1)) # POINTER FOR INTERVAL START TIME
  t2<-grep("tstop",names(survbase1)) # POINTER FOR INTERVAL STOP TIME
  case<-grep("event",names(survbase1)) # POINTER FOR INTERVAL EVENT
  
  # CALCULATE THE SIMULATED DATASET'S TOTAL NUMBER OF EVENTS, TOTAL NUMBER OF SUBJECTS, AND TOTAL UNIQUE EVENT TIMES
  tot.events<-as.integer(nrow(survbase1[survbase1[,case]==TRUE,])) # CALCULATE THE TOTAL NUMBER OF EVENTS
  tot.n<-as.integer(length(unique(survbase1$ID))) # CALCULATE THE TOTAL NUMBER OF SUBJECTS
  tot.times<-as.integer(length(unique(sort(survbase1[survbase1[,case]==TRUE,c(t1)])))) # CALCULATE THE TOTAL NUMBER OF UNIQUE EVENT TIMES
  
  # Save all the dataset descriptives
  descripds<-c(sim.time=sim.time,tot.events=tot.events,tot.n=tot.n,tot.times=tot.times,sim=as.integer(sim),seed=seed)
  return(descripds)
}
rownames(createdsets)<-NULL

outFile<-"/project/lagest/Half1_details/Half1k_info.csv"
# Analytic outputs to save
write.csv(createdsets,file=outFile,row.names=FALSE)
rm(createdsets)
