source("/projectnb/lagest/Inner_07FEB2018.R")

#get R arguments from the command line
#Get aruments from the command line
argv <- commandArgs(TRUE)
# Check if the command line is not empty and convert values to numerical values
if (length(argv) > 0){
  sim <- as.numeric( argv[1] )
}

outF<-paste0("/projectnb/lagest/Datasets/Basecase1/sim",paste0(sim,".rds"))
survbase1<-readRDS(outF)
survbase1<-survbase1[order(survbase1$time,survbase1$ID),]
cpn<-grep("scen.num",names(survbase1)) # POINTER FOR EXPOSURE GROUPS
survbase1$upgrp<-ifelse(survbase1[,cpn]==1,1,0)
survbase1$downgrp<-ifelse(survbase1[,cpn]==2,1,0)

ints<-c(10,50,100,300,900)
studyt=900
int.seqs<-lapply(1:length(ints),function(x) seq(from=0,to=studyt,by=ints[x]) ) # list of intervals to use
pooldats<-lapply(1:length(ints), function(q) survbase1[survbase1$tstop %in% int.seqs[[q]]|survbase1$event==1,])

# pull corresponding vectors for time, tStart1, tEnd1, Dose1 from data set by interval
timevecs<-lapply(1:length(ints), function(q) survbase1$tstop[survbase1$tstop %in% int.seqs[[q]]|survbase1$event==1]) # pull times for intervals and events
starters<-lapply(1:length(ints), function(q) survbase1$tStart1[survbase1$tstop %in% int.seqs[[q]]|survbase1$event==1]) # pull start times for dose1
enders<-lapply(1:length(ints), function(q) survbase1$tEnd1[survbase1$tstop %in% int.seqs[[q]]|survbase1$event==1]) # pull end times for dose1
dosers<-lapply(1:length(ints), function(q) survbase1$Dose1[survbase1$tstop %in% int.seqs[[q]]|survbase1$event==1]) # pull dose1 values 

# create a vector for the "adjusted" time since start regimen 
#  newtimes<-lapply(1:length(ints), function(r) round_any(timevecs[[r]],ints[[r]],f=ceiling)) # create a new time vector for adjusting events
# start2s<-lapply(1:length(ints), function(y) starters[[y]]+round_any(timevecs[[y]],ints[[y]],f=ceiling)-timevecs[[y]]) # create vector with adjustments for event times
# end2s<-lapply(1:length(ints), function(y) ifelse(enders[[y]]==0,0,enders[[y]]+round_any(timevecs[[y]],ints[[y]],f=ceiling)-timevecs[[y]])) # create vector with adjustments for event times
pool2<-lapply(1:length(ints), function(y) pooldats[[y]][,!(names(pooldats[[y]]) %in% c("tStart1","tEnd1","time","tstop"))])
pool2b<-lapply(1:length(ints), function(y) pooldats[[y]][,!(names(pooldats[[y]]) %in% c("time"))])
newstarts<-lapply(1:length(ints), function(y) pooldats[[y]]$tStart1+(round_any(pooldats[[y]]$tstop,ints[[y]],f=ceiling)-pooldats[[y]]$tstop)) #
newends<-lapply(1:length(ints), function(y) ifelse(pooldats[[y]]$tEnd1==0,0,pooldats[[y]]$tEnd1+(round_any(pooldats[[y]]$tstop,ints[[y]],f=ceiling)-pooldats[[y]]$tstop)))
newt1<-lapply(1:length(ints), function(y) round_any(pooldats[[y]]$time,ints[[y]],f=floor))
newt2<-lapply(1:length(ints), function(y) round_any(pooldats[[y]]$tstop,ints[[y]],f=ceiling))
pool3<-lapply(1:length(ints),function(u) cbind(pool2[[u]],tStart1=newstarts[[u]],tEnd1=newends[[u]],time=newt1[[u]],tstop=newt2[[u]])) # use these updated values for the EE calculations
pool3b<-lapply(1:length(ints),function(u) cbind(pool2b[[u]],time=newt1[[u]])) # use these updated values for the EE calculations

# calculate the current concentration
intConc<-lapply(1:length(ints), function(r) C1fn.h(d=dosers[[r]],s=newstarts[[r]],e=newends[[r]],h=90)) # calculate concentration at interval times (events will have different concentrations here depending on interval)
# will need to adjust this formula for multiple doses and stopping times -- 

calCmods<-lapply(1:length(ints), function(t) coxph(Surv(pool3[[t]]$time,pool3[[t]]$tstop,pool3[[t]]$event)~intConc[[t]])) # fit model on concentration based on measured intervals only
calCsumm<-lapply(1:length(ints), function(p) getSummary(calCmods[[p]])) # summarize
calCres<-data.frame(cbind(intlen=ints,estalgo="calcC",do.call(rbind,calCsumm)))

a<-grep("currC",names(survbase1)) # POINTER FOR SIMULATED EXPOSURE TRUTH
b<-grep("currD",names(survbase1)) # POINTER FOR CURRENT EXPOSURE
c<-grep("everD",names(survbase1)) # POINTER FOR HISTORY OF EXPOSURE (1=EVER VS. 0=NEVER)
case<-grep("event",names(survbase1)) # POINTER FOR INTERVAL EVENT
up<-grep("upgrp",names(survbase1))
dn<-grep("downgrp",names(survbase1))
case<-grep("event",names(survbase1)) # POINTER FOR INTERVAL EVENT
t1<-grep("time",names(survbase1)) # POINTER FOR INTERVAL EVENT
t2<-grep("tstop",names(survbase1)) # POINTER FOR INTERVAL EVENT

# Analyze the full survival dataset using CPH
try1a<-cbind(intlen=1,fitTruth.cph(t1=t1,t2=t2,case=case,datin=survbase1,a=a,b=b,c=c,up=up,dn=dn))
try1a$modtype<-"cph2"
rm(survbase1)

a<-grep("currC",names(pool3[[1]])) # POINTER FOR SIMULATED EXPOSURE TRUTH
b<-grep("currD",names(pool3[[1]])) # POINTER FOR CURRENT EXPOSURE
c<-grep("everD",names(pool3[[1]])) # POINTER FOR HISTORY OF EXPOSURE (1=EVER VS. 0=NEVER)
case<-grep("event",names(pool3[[1]])) # POINTER FOR INTERVAL EVENT
up<-grep("upgrp",names(pool3[[1]]))
dn<-grep("downgrp",names(pool3[[1]]))
case<-grep("event",names(pool3[[1]])) # POINTER FOR INTERVAL EVENT
t1<-grep("time",names(pool3[[1]])) # POINTER FOR INTERVAL EVENT
t2<-grep("tstop",names(pool3[[1]])) # POINTER FOR INTERVAL EVENT

tryfits1<-lapply(1:length(ints), function(t) cbind(intlen=ints[t],fitTruth.cph(datin=pool3[[t]],t1=t1,t2=t2,case=case,a=a,b=b,c=c,up=up,dn=dn)))
tryfits1<-suppressWarnings(bind_rows(tryfits1))
tryfits1$modtype<-"cph"

a<-grep("currC",names(pool3b[[1]])) # POINTER FOR SIMULATED EXPOSURE TRUTH
b<-grep("currD",names(pool3b[[1]])) # POINTER FOR CURRENT EXPOSURE
c<-grep("everD",names(pool3b[[1]])) # POINTER FOR HISTORY OF EXPOSURE (1=EVER VS. 0=NEVER)
case<-grep("event",names(pool3b[[1]])) # POINTER FOR INTERVAL EVENT
up<-grep("upgrp",names(pool3b[[1]]))
dn<-grep("downgrp",names(pool3b[[1]]))
case<-grep("event",names(pool3b[[1]])) # POINTER FOR INTERVAL EVENT
t1<-grep("time",names(pool3b[[1]])) # POINTER FOR INTERVAL EVENT
t2<-grep("tstop",names(pool3b[[1]])) # POINTER FOR INTERVAL EVENT

tryfits2<-lapply(1:length(ints), function(t) cbind(intlen=ints[t],fitTruth.cph(datin=pool3b[[t]],t1=t1,t2=t2,case=case,a=a,b=b,c=c,up=up,dn=dn)))
tryfits2<-suppressWarnings(bind_rows(tryfits2))
tryfits2$modtype<-"cph2"

fullTruth<-suppressWarnings(bind_rows(tryfits1,tryfits2,try1a))
rm(try1a,tryfits1,tryfits2)

fullTruth$Ratio.95L<-as.numeric(fullTruth$Ratio.95L)
fullTruth$Ratio.95U<-as.numeric(fullTruth$Ratio.95U)

datin<-split.data.frame(fullTruth,fullTruth$estalgo)
datin[["CatModDown"]]$CP.rat<-ifelse(1.5>=datin[["CatModDown"]]$Ratio.95L & 1.5<=datin[["CatModDown"]]$Ratio.95U,1,0)
datin[["CatModUp"]]$CP.rat<-ifelse(1.5>=datin[["CatModUp"]]$Ratio.95L & 1.5<=datin[["CatModUp"]]$Ratio.95U,1,0)
datin[["CatModDown"]]$AIC<-4-2*as.numeric(as.character(datin[["CatModDown"]]$logL))
datin[["CatModUp"]]$AIC<-4-2*as.numeric(as.character(datin[["CatModUp"]]$logL))
datin[["trueEE"]]$CP.rat<-ifelse(1.5>=datin[["trueEE"]]$Ratio.95L & 1.5<=datin[["trueEE"]]$Ratio.95U,1,0)
datin[["trueEE"]]$AIC<-4-2*as.numeric(as.character(datin[["trueEE"]]$logL))
datin[["DoseMod"]]$CP.rat<-ifelse(1.5>=datin[["DoseMod"]]$Ratio.95L & 1.5<=datin[["DoseMod"]]$Ratio.95U,1,0)
datin[["DoseMod"]]$AIC<-2-2*as.numeric(as.character(datin[["DoseMod"]]$logL))
datin[["EverMod"]]$CP.rat<-ifelse(1.5>=datin[["EverMod"]]$Ratio.95L & 1.5<=datin[["EverMod"]]$Ratio.95U,1,0)
datin[["EverMod"]]$AIC<-2-2*as.numeric(as.character(datin[["EverMod"]]$logL))
fullTruth<-suppressWarnings(bind_rows(datin))

calCres$intlen<-as.numeric(as.character(calCres$intlen))
calCres$Ratio.95U<-as.numeric(as.character(calCres$Ratio.95U))
calCres$Ratio.95L<-as.numeric(as.character(calCres$Ratio.95L))
calCres$CP.rat<-ifelse(1.5>=calCres$Ratio.95L & 1.5<=calCres$Ratio.95U,1,0)
calCres$AIC<-4-2*as.numeric(as.character(calCres$logL))

finfits<-suppressWarnings(bind_rows(as.data.frame(calCres),fullTruth))
out<-data.frame(finfits,sim=sim)
rownames(out)<-NULL
rm(finfits)

outFile<-paste0("/project/lagest/BC1_Pool/pooltrue_sim",paste0(sim,".csv"))
# Analytic outputs to save
write.csv(out,file=outFile,row.names=FALSE)
rm(out)
