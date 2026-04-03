##############################################

### DATA GENERATION                           #####################

#     - BASECASE ONE PARAMETER                #####################

setwd("/projectnb/lagest/Datasets/Basecase1/") # RDS SIM FILES

base1.up<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.up<-base1.up[base1.up$time!=0,]
base1.down<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
base1.down<-base1.down[base1.down$time!=0,]
base1.ctrl<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.ctrl<-base1.ctrl[base1.ctrl$time!=0,]

#         # N=30,000                          #####################

survbase1<-makeDat.cph(combo=list(base1.up,base1.down,base1.ctrl),np=10000,seed=seed) 

#         # N=10,000                          #####################

survbase1<-makeDat.cph(combo=list(base1.up,base1.down,base1.ctrl),np=c(3333,3333,3334),seed=seed) 

#         # N=100,000                         #####################

survbase1<-makeDat.cph(combo=list(base1.up,base1.down,base1.ctrl),np=c(33333,33333,33334),seed=seed) 

#     - FOUR GROUPS                           #####################

base1.up<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.up<-base1.up[base1.up$time!=0,]
base1.down<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
base1.down<-base1.down[base1.down$time!=0,]
base1.ctrl<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.ctrl<-base1.ctrl[base1.ctrl$time!=0,]
base1.on<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=900,intlen=1,studyt=900)
base1.on<-base1.on[base1.on$time!=0,]

survbase1<-makeDat.cph(combo=list(base1.up,base1.down,base1.ctrl,base1.on),np=10000,seed=seed) 

#     - NO INCLINE                            #####################

base1.down<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
base1.down<-base1.down[base1.down$time!=0,]
base1.ctrl<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.ctrl<-base1.ctrl[base1.ctrl$time!=0,]
base1.on<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=900,intlen=1,studyt=900)
base1.on<-base1.on[base1.on$time!=0,]

survbase1<-makeDat.cph(combo=list(base1.down,base1.ctrl,base1.on),np=10000,seed=seed) 

#     - HALF=1 DAY                            #####################

base1.up<-ScenSpec(half=1,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.up<-base1.up[base1.up$time!=0,]
base1.down<-ScenSpec(half=1,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
base1.down<-base1.down[base1.down$time!=0,]
base1.ctrl<-ScenSpec(half=1,st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.ctrl<-base1.ctrl[base1.ctrl$time!=0,]

survbase1<-makeDat.cph(combo=list(base1.up,base1.down,base1.ctrl),np=10000,seed=seed) 

#     - HALF=1000 DAYS                        #####################

#         # 3 GROUPS                          #####################

setwd("/projectnb/lagest/Datasets/BC1_half1k/") # RDS SIM FILES

base1.up<-ScenSpec(half=1000,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.up<-base1.up[base1.up$time!=0,]
base1.down<-ScenSpec(half=1000,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
base1.down<-base1.down[base1.down$time!=0,]
base1.ctrl<-ScenSpec(half=1000,st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.ctrl<-base1.ctrl[base1.ctrl$time!=0,]

survbase1<-makeDat.cph(combo=list(base1.up,base1.down,base1.ctrl),np=10000,seed=seed) 

#         # 4 GROUPS                          #####################

base1.up<-ScenSpec(half=1000,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.up<-base1.up[base1.up$time!=0,]
base1.down<-ScenSpec(half=1000,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
base1.down<-base1.down[base1.down$time!=0,]
base1.ctrl<-ScenSpec(half=1000,st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.ctrl<-base1.ctrl[base1.ctrl$time!=0,]
base1.on<-ScenSpec(half=1000,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=900,intlen=1,studyt=900)
base1.on<-base1.on[base1.on$time!=0,]

survbase1<-makeDat.cph(combo=list(base1.up,base1.down,base1.ctrl,base1.on),np=10000,seed=seed)

#     - NULL RISK RATIO                       #####################

base1.up<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.up<-base1.up[base1.up$time!=0,]
base1.down<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
base1.down<-base1.down[base1.down$time!=0,]
base1.ctrl<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.ctrl<-base1.ctrl[base1.ctrl$time!=0,]

survbase1<-makeDat.cph(combo=list(base1.up,base1.down,base1.ctrl),np=10000,seed=seed)

#     - RISK RATIO = 5                        #####################

base1.up<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.up<-base1.up[base1.up$time!=0,]
base1.down<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
base1.down<-base1.down[base1.down$time!=0,]
base1.ctrl<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.ctrl<-base1.ctrl[base1.ctrl$time!=0,]

survbase1<-makeDat.cph(combo=list(base1.up,base1.down,base1.ctrl),np=10000,seed=seed)

#     - TWO PARAMETERS: 90,10                 #####################

base1.up<-ScenSpec2(half=c(90,10),st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.up<-base1.up[base1.up$time!=0,]
base1.down<-ScenSpec2(half=c(90,10),st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
base1.down<-base1.down[base1.down$time!=0,]
base1.ctrl<-ScenSpec2(half=c(90,10),st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.ctrl<-base1.ctrl[base1.ctrl$time!=0,]

survbase1<-makeDat.cph(combo=list(base1.up,base1.down,base1.ctrl),np=10000,seed=seed)

#     - TWO PARAMETERS: 90,1000               #####################

#         # 3 GROUPS                          #####################

base1.up<-ScenSpec2(half=c(90,1000),st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.up<-base1.up[base1.up$time!=0,]
base1.down<-ScenSpec2(half=c(90,1000),st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
base1.down<-base1.down[base1.down$time!=0,]
base1.ctrl<-ScenSpec2(half=c(90,1000),st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.ctrl<-base1.ctrl[base1.ctrl$time!=0,]

survbase1<-makeDat.cph(combo=list(base1.up,base1.down,base1.ctrl),np=10000,seed=seed)

#         # 4 GROUPS                          #####################

base1.up<-ScenSpec2(half=c(90,1000),st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.up<-base1.up[base1.up$time!=0,]
base1.down<-ScenSpec2(half=c(90,1000),st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
base1.down<-base1.down[base1.down$time!=0,]
base1.ctrl<-ScenSpec2(half=c(90,1000),st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.ctrl<-base1.ctrl[base1.ctrl$time!=0,]
base1.on<-ScenSpec2(half=c(90,1000),st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=900,intlen=1,studyt=900)
base1.on<-base1.on[base1.on$time!=0,]

survbase1<-makeDat.cph(combo=list(base1.up,base1.down,base1.ctrl,base1.on),np=10000,seed=seed)


#     - Dosing Off Basecase1                  #####################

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

survbase1<-makeDat.cph(combo=list(base1.up1,base1.up2,base1.down1,base1.down2,base1.ctrl),np=c(5000,5000,5000,5000,10000),seed=seed)

##############################################

### GET DESCRIPTIVES OF SIMULATION            #####################

seed<-as.integer(seednum[SimNum])

ptm<-proc.time() # START TIMING FOR COMPUTATIONAL SPEED ASSESSMENT
## MAKEDAT.CPH HERE
sim.time<-as.numeric(round((proc.time()-ptm)[3],1)) # STOP TIMING - OUTPUT IN LATER FILE FOR TIME-TO-GENERATE-DATASET

outF<-paste0("sim",paste0(SimNum,".rds"))
saveRDS(survbase1,outF)

t1<-grep("time",names(survbase1)) # POINTER FOR INTERVAL START TIME
t2<-grep("tstop",names(survbase1)) # POINTER FOR INTERVAL STOP TIME
case<-grep("event",names(survbase1)) # POINTER FOR INTERVAL EVENT

# CALCULATE THE SIMULATED DATASET'S TOTAL NUMBER OF EVENTS, TOTAL NUMBER OF SUBJECTS, AND TOTAL UNIQUE EVENT TIMES
tot.events<-as.integer(nrow(survbase1[survbase1[,case]==TRUE,])) # TOT NUM EVENTS
tot.n<-as.integer(length(unique(survbase1$ID))) # TOT NUM SUBJ
tot.times<-as.integer(length(unique(sort(survbase1[survbase1[,case]==TRUE,c(t1)])))) # TOT NUM UNIQUE EVENT TIMES

# Save all the dataset descriptives
descripds<-c(sim.time=sim.time,tot.events=tot.events,tot.n=tot.n,tot.times=tot.times,sim=as.integer(SimNum),seed=seed)

### FITTING TRUTHS                            #####################

# FIND THE "TRUTH" COLUMNS FROM THE TRIMMED DATASET
a<-grep("currC",names(survbase1)) # POINTER FOR SIMULATED EXPOSURE TRUTH
b<-grep("currD",names(survbase1)) # POINTER FOR CURRENT EXPOSURE
c<-grep("everD",names(survbase1)) # POINTER FOR HISTORY OF EXPOSURE (1=EVER VS. 0=NEVER)

cpn<-grep("scen.num",names(survbase1)) # POINTER FOR EXPOSURE GROUPS

# Basecase Variation
survbase1$upgrp<-ifelse(survbase1[,cpn]==1,1,0) # UP group considered current
survbase1$downgrp<-ifelse(survbase1[,cpn]==2,1,0) # DOWN group considered past

# Four Group Variation
survbase1$upgrp<-ifelse(survbase1[,cpn] %in% c(1,4),1,0) # ON and UP group considered current
survbase1$downgrp<-ifelse(survbase1[,cpn]==2,1,0) # DOWN group considered past

# No Incline Variation
survbase1$upgrp<-ifelse(survbase1[,cpn]==3,1,0) # ON group considered current
survbase1$downgrp<-ifelse(survbase1[,cpn]==1,1,0) # DOWN group considered past

# Dosing Variation
survbase1$upgrp<-ifelse(survbase1[,cpn] %in% c(1,2),1,0) # ON and UP group considered current
survbase1$downgrp<-ifelse(survbase1[,cpn] %in% c(3,4),1,0) # DOWN group considered past

up<-grep("upgrp",names(survbase1))
dn<-grep("downgrp",names(survbase1))

# RUN TRUTH ANALYSES USING PRE-DETERMINED POINTER INPUT
trueRows<-fitTruth.cph(datin=survbase1,a=a,b=b,c=c,t1=t1,t2=t2,up=up,dn=dn,case=case)

##############################################

### PREPARE THE DATA FOR ALGOS                #####################

# - REMOVE COLUMNS NEEDED FOR EE COMPUTATION, FREE UP SPACE FOR "TRUTH COMPUTATIONS"
tdat<-survbase1[,-c(a,b,c,cpn,up,dn)]

# MEMORY DUMP - REMOVE INITIAL SIMULATED DATAFRAME AND USED POINTERS
rm(survbase1,a,b,c,up,dn,t1,t2,case,cpn)

# RESET THE POINTERS ON THE TRIMMED DATASET
t1<-grep("time",names(tdat),fixed=TRUE)
t2<-grep("tstop",names(tdat),fixed=TRUE)
case<-grep("event",names(tdat),fixed=TRUE)
cv<-NULL
s<-NULL
stdose<-1

### FITTING OPEE                              #####################

st<-proc.time()
opee.res<-find.1half(h0=60,datter=tdat)$final.results
opee.rest<-as.numeric(round((proc.time()-st)[3],1))

st<-proc.time()
newres<-tryCatch({BetaH.SEcph(datter=tdat,t1=t1,t2=t2,case=case,cv=cv,s=s,h=as.numeric(opee.res[6]),stdose=stdose)}, error=function(e) c(Beta1.HSE=NA,Ratio.H95L=NA,Ratio.H95U=NA,In.HSE=NA,In.95L=NA,In.95U=NA))
hessiant<-as.numeric(round((proc.time()-st)[3],1))

full.time<-opee.rest+hessiant
outme<-as.data.frame(t(c(opee.res,newres,fit.time=full.time,sim=SimNum)))

### FITTING TPEE                              #####################

st<-proc.time()
tpee.res<-find.2half(h0=60,datter=tdat)$final.results
tpee.rest<-as.numeric(round((proc.time()-st)[3],1))

st<-proc.time()
new2res<-tryCatch({Beta2H.SEcph(datter=tdat,t1=t1,t2=t2,case=case,cv=cv,s=s,hin=as.numeric(tpee.res[6]),hout=as.numeric(tpee.res[7]),stdose=stdose)}, error=function(e) c(Beta1.HSE=NA,Ratio.H95L=NA,Ratio.H95U=NA,In.HSE=NA,In.95L=NA,In.95U=NA,Out.HSE=NA,Out.95L=NA,Out.95U=NA))
hessian2t<-as.numeric(round((proc.time()-st)[3],1))

full2.time<-tpee.rest+hessian2t
outme2<-as.data.frame(t(c(tpee.res,new2res,fit.time=full2.time,sim=SimNum)))

##############################################

### CALLING RDS                               #####################

# Make sure to set the working directory prior to searching for the Sim

# For consecutive indices
outF<-paste0("sim",paste0(SimNum,".rds"))

# For reruns and non-consecutive indices - i.e. index vector of sims (reruns) to 
sim<-reruns[SimNum]
outF<-paste0("sim",paste0(sim,".rds"))

survbase1<-readRDS(outF)

### SETTING IN/OUT                            #####################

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

### OUTER DOPAR                               #####################

library(foreach)
library(doParallel)
library(parallel)

registerDoParallel(cores=2)     #parallel 
runsets <- foreach(SimNum = startindex:endindex, .packages=c("reshape","plyr","dplyr","survival","speedglm"), .combine=rbind, .errorhandling=c("remove")) %dopar% {
  # CODE TO DO IN PARALLEL
}

### BINDING RESULTS                           #####################

# outme2 - TPEE results
# outme - OPEE results
# trueRows - Truth fits
# descripds - Data generation info

out2<-suppressWarnings(bind_rows(outme2,outme,trueRows))
out3<-cbind(out2,as.data.frame(t(descripds)))

### OUTPUT CSV CMDS                           #####################

rownames(runsets)<-NULL

# Analytic outputs to save
write.csv(runsets,file=outFile,row.names=FALSE)
rm(runsets)

##############################################
