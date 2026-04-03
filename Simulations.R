source("C:/Users/Hanna/Dropbox/BU Grad/THESIS/externfun.R")
source("C:/Users/gerlovin/Dropbox/BU Grad/THESIS/externfun.R")


#######


# EE Plots for two-parm combos - May 19, 2017 ###################################################################################
#
#     LOOK AT THE EE PLOT FOR COMBINATIONS OF HALF.IN AND HALF.OUT
#     May 19, 2017
#     Consider moving to development program source
#

# h.1<-c(10,25,50,100,200,500)
# 
# abe<-makeDVecs(Cp.vec=1,ts.vec=1,tf.vec=500,studyt=1000)
# C<-data.frame(do.call(rbind,lapply(1:6,function(q) do.call(rbind,lapply(1:6,function(t) cbind(h.out=h.1[t],h.in=h.1[q],abe,EE=C1fun.2h(thalf=c(h.1[q],h.1[t]),dat=abe)$Conc))))))
# 
# C$hcombo<-paste0("(",paste0(C$h.in,paste0(", ",paste0(C$h.out,")"))))
# trickp(dat=C,ind="time",dep="EE",bycond="hcombo")
# trickp(dat=C[C$h.in==10,],ind="time",dep="EE",bycond="h.out",xtite="time (h.in=10)")
# trickp(dat=C[C$h.in==25,],ind="time",dep="EE",bycond="h.out",xtite="time (h.in=25)")
# trickp(dat=C[C$h.in==50,],ind="time",dep="EE",bycond="h.out",xtite="time (h.in=50)")
# trickp(dat=C[C$h.in==100,],ind="time",dep="EE",bycond="h.out",xtite="time (h.in=100)")
# trickp(dat=C[C$h.in==200,],ind="time",dep="EE",bycond="h.out",xtite="time (h.in=200)")
# trickp(dat=C[C$h.in==500,],ind="time",dep="EE",bycond="h.out",xtite="time (h.in=500)")
# trickp(dat=C[C$h.out==10,],ind="time",dep="EE",bycond="h.in",xtite="time (h.out=10)")
# trickp(dat=C[C$h.out==25,],ind="time",dep="EE",bycond="h.in",xtite="time (h.out=25)")
# trickp(dat=C[C$h.out==50,],ind="time",dep="EE",bycond="h.in",xtite="time (h.out=50)")
# trickp(dat=C[C$h.out==100,],ind="time",dep="EE",bycond="h.in",xtite="time (h.out=100)")
# trickp(dat=C[C$h.out==200,],ind="time",dep="EE",bycond="h.in",xtite="time (h.out=200)")
# trickp(dat=C[C$h.out==500,],ind="time",dep="EE",bycond="h.in",xtite="time (h.out=500)")


# RATIONALE TO USE SINGLE VECTOR PER REGIMEN - May 19, 2017   ###################################################################################
#
#     RATIONALE PROOF FOR SINGLE-REGIMEN VECTORS INSTEAD OF CYCLE-REGIMENS
#     May 19, 2017
#     Consider moving to development program source
#
###

# h.1<-c(10,25,50,100,200,500)
# 
# abe<-makeDVecs(Cp.vec=1,ts.vec=1,tf.vec=500,studyt=1000)
# C<-data.frame(do.call(rbind,lapply(1:6,function(q) do.call(rbind,lapply(1:6,function(t) cbind(h.out=h.1[t],h.in=h.1[q],abe,EE=C1fun.2h(thalf=c(h.1[q],h.1[t]),dat=abe)$Conc))))))
# 
# gabe<-makeDVecs(Cp.vec=rep(1,len=499),ts.vec=seq(1,499,1),tf.vec=seq(2,500,1),studyt=1000)
# C2<-data.frame(do.call(rbind,lapply(1:6,function(q) do.call(rbind,lapply(1:6,function(t) cbind(h.out=h.1[t],h.in=h.1[q],gabe,EE=C1fun.2h(thalf=c(h.1[q],h.1[t]),dat=gabe)$Conc))))))
# 
# plot(EE~time,data=C2[C2$h.in==50 & C2$h.out==100,])
# lines(EE~time,data=C[C$h.in==50 & C$h.out==100,])
# title("Cycle-Based vs. Regimen-Based",sub="Different Half-in vs. Half-out")
# # In the event of different half-lives, the sum will not add up to continuous
# plot(EE~time,data=C2[C2$h.in==50 & C2$h.out==50,])
# lines(EE~time,data=C[C$h.in==50 & C$h.out==50,])
# title("Cycle-Based vs. Regimen-Based",sub="Same Half-in vs. Half-out")
# 
# 
# frac<-1/1000
# beta0<-log(0.1*frac)
# beta1=log(2.6)/1
# 
# C$p1<-exp(beta0+beta1*C$EE) # log-binomial probability
# C$p2<-exp(beta0+beta1*C$EE)/(1+exp(beta0+beta1*C$EE)) # logistic probability
# plot(p1~time,data=C[C$h.in==10 & C$h.out==100,],col="red")
# lines(p2~time,data=C[C$h.in==10 & C$h.out==100,],col="blue")

#######
# What is the risk reduction looking at betas and not OR/HR?
# hazard for two exponentials with two betas - cut in half
# What is the half-life for the risk as opposed to the half-life for the betas
# absolute/attributable risk instead of odds/hazard ratio
# ratio of probabilities
# exponential hazard
# 
# ## OLD August 9, 2017 - Speed Investigation #########################
# #     -- Exploring the speed issue, resolve to use agreg.fit() #         instead of coxph when iterating algorithm.
# #     -- Created new function "cph.spec()" to do this
# #     -- Added function and corrections to "Inner_09AUG2017.R"
# #     -- Following optimization in MultiScen() and full.surv() looked at speed for generating survbase1
# #
# 
# base1.up<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
# base1.down<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
# base1.ctrl<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
# 
# fullbase1<-MultiScen(combo=list(base1.up,base1.down,base1.ctrl),nperscen=3333) # default seed is 25
# survbase1<-full.surv(datin=fullbase1)
# rm(fullbase1,base1.ctrl,base1.down,base1.up)
# survbase1<-survbase1[order(survbase1$time,survbase1$ID),]
# 
# fit1<-coxph(Surv(time,tstop,event)~currC,data=survbase1,ties="breslow")
# 
# fit1$coefficients # beta
# fit1$loglik #loglikelihood
# summary(fit1)$coefficients[1,"se(coef)"] #std error
# 
# fit2<-agreg.fit(x=as.matrix(survbase1$currC), y=Surv(survbase1$time,survbase1$tstop,survbase1$event),
#                 strata=NULL,offset=NULL,init=NULL,control=coxph.control(),weights=NULL,method='breslow',rownames=NULL)
# 
# fit2$coefficients # beta -- in MV use names(fit2$coefficients) to identify the location in the covariance matrix
# fit2$loglik # loglikelihood
# sqrt(fit2$var[1,1]) # std error
# 
# system.time(agreg.fit(x=as.matrix(survbase1$currC), y=Surv(survbase1$time,survbase1$tstop,survbase1$event),strata=NULL,offset=NULL,init=NULL,control=coxph.control(),weights=NULL,method='breslow',rownames=NULL))
# 
# system.time(coxph(Surv(time,tstop,event)~currC,data=survbase1,ties="breslow"))
# 
# system.time(agreg.fit(x=as.matrix(survbase1$currC), y=Surv(survbase1$time,survbase1$tstop,survbase1$event),strata=NULL,offset=NULL,init=NULL,control=coxph.control(),weights=NULL,method='exact',rownames=NULL)) 
# 
# system.time(agreg.fit(x=as.matrix(survbase1$currC), y=Surv(survbase1$time,survbase1$tstop,survbase1$event),strata=NULL,offset=NULL,init=NULL,control=coxph.control(),weights=NULL,method='efron',rownames=NULL)) 
# 
# system.time(agreg.fit(x=as.matrix(survbase1$currC), y=Surv(survbase1$time,survbase1$tstop,survbase1$event), strata=NULL,offset=NULL,init=NULL,control=coxph.control(),weights=NULL,method='breslow',rownames=NULL)) 
# 
# # August 25th
# system.time(survbase1<-makeDat.cph(combo=list(base1.up,base1.down,base1.ctrl),np=5000,seed=25) )
# # 1k subjects processing time
# # user  system elapsed 
# # 16.05    0.81   16.86 
# 
# # 5k subjects processing time
# # user  system elapsed 
# # 92.20    6.69  100.12 
# 
# ## OLD August 10, 2017 - Code for Round 1 ######################
# #
# 
# base1.up<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
# base1.down<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
# base1.ctrl<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
# base1.up<-base1.up[base1.up$time!=0,]
# base1.down<-base1.down[base1.down$time!=0,]
# base1.ctrl<-base1.ctrl[base1.ctrl$time!=0,]
# 
# survbase1<-makeDat.cph(combo=list(base1.up,base1.down,base1.ctrl),np=5000,seed=236280)
# # user  system elapsed 
# # 93.00    6.06  100.12 
# 
# onep<-find.1half(h0=10,datter=survbase1)
# # user  system elapsed 
# # 629.14   34.93  666.75 
# 
# twop<-find.2half(h0=10,datter=survbase1)
# # user  system elapsed 
# # 1628.75  113.31 1744.94 
# 
# true.res<- fitTruth.cph(datin=survbase1)
# # user  system elapsed 
# # 63.71    6.74   70.88 
# 
# 
# loop.sim<-function(seed){
#   fullbase1<-MultiScen(combo=list(base1.up,base1.down,base1.ctrl),nperscen=c(3333,3333,3334),seedno=seed) 
#   
#   survbase1<-full.surv(datin=fullbase1)
#   rm(fullbase1)
#   survbase1<-survbase1[order(survbase1$time,survbase1$ID),]
#   tot.events<-as.numeric(nrow(survbase1[survbase1$event==TRUE,]))
#   tot.n<-as.numeric(length(unique(survbase1$ID)))
#   
#   true.res<-fit.cph(C.in=survbase1$currC,dat=survbase1)
#   new.true<-as.data.frame(cbind(getSummary(true.res,dose=1),estalgo="trueEE"))
#   rm(true.res)
#   
#   dose.res<-fit.cph(C.in=survbase1$currD,dat=survbase1)
#   new.dose<-as.data.frame(cbind(getSummary(dose.res,dose=1),estalgo="DoseMod"))
#   rm(dose.res)
#   
#   one.param<-as.data.frame(find.1half(h0=10,datter=survbase1)$final.results)
#   two.param<-as.data.frame(find.2half(h0=10,datter=survbase1)$final.results)
#   
#   fin1<-suppressWarnings(bind_rows(list(new.true,new.dose,one.param,two.param)))
#   fin.res<-as.data.frame(cbind(fin1,seed=seed,trueHF=90,trueParam=1,trueRatio=1.5,tot.n,tot.events))
#   fin.res
# }
# 
# system.time(loop.sim(seed=1))
# system.time(loop10<-loop.sim(seed=10))
# 
# ## OLD August 17, 2017 - Results for Round 1 ##################
# 
# base1.res<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/BaseCase1/basecase1_results.csv",header=T)
# 
# mean(base1.res$Half.in[base1.res$estalgo=="1param"])
# # [1] 94.22198
# 
# mean(base1.res$Half.out[base1.res$estalgo=="2param"],na.rm=T)
# # [1] 105.7697
# 
# mean(base1.res$Half.in[base1.res$estalgo=="2param"],na.rm=T)
# # [1] 941447779
# 
# mean(base1.res$Half.in[base1.res$estalgo=="2param" & base1.res$Ratio!="Inf"],na.rm=T)
# # [1] 188.2639
# 
# mean(base1.res$Half.out[base1.res$estalgo=="2param" & base1.res$Ratio!="Inf"],na.rm=T)
# # [1] 108.4353
# 
# mean((base1.res$Half.in[base1.res$estalgo=="1param"]-90),na.rm=T)
# # [1] 4.221981
# 
# mean(base1.res$Ratio[base1.res$estalgo=="1param"])
# # [1] 1.522433
# 
# mean(base1.res$Ratio[base1.res$estalgo=="2param" & base1.res$Ratio!="Inf"])
# # [1] 3.689077
# 
# nrow(base1.res[base1.res$estalgo=="2param" & base1.res$Ratio!="Inf",])
# # [1] 905
# 
# simslist<-unique(base1.res$sim)
# sims2<-unique(base1.res$sim[base1.res$estalgo=="2param" & base1.res$Ratio!="Inf"])
# 
# Est1p.vs.truth<-sapply(1:943, function(i) base1.res$Ratio[base1.res$sim==simslist[i] & base1.res$estalgo=="1param"] - 
#          base1.res$Ratio[base1.res$sim==simslist[i] & base1.res$estalgo=="trueEE"])
# mean(Est1p.vs.truth)
# # [1] 0.01767975
# 
# Est2p.vs.truth<-sapply(1:905, function(i) base1.res$Ratio[base1.res$sim==sims2[i] & base1.res$estalgo=="2param"] - 
#                          base1.res$Ratio[base1.res$sim==sims2[i] & base1.res$estalgo=="trueEE"])
# mean(Est2p.vs.truth)
# # [1] 2.181583
# 
# mean(base1.res$Ratio[base1.res$estalgo=="trueEE"])
# # [1] 1.504753
# 
# mean(base1.res$Ratio[base1.res$estalgo=="DoseMod"])
# # [1] 1.370736
# 
# 
# ## OLD August 17, 2017 - Results for Round 2 ######################
# 
# ### ROUND 2
# #reader<-list.files("C:/Users/gerlovin/Dropbox/BU Grad/THESIS/SimulationResults/BaseCase1/round2")
# reader<-list.files("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/BaseCase1/round2")
# 
# # alldat<-lapply(1:length(reader), function(x) cbind(read.csv(paste0("C:/Users/gerlovin/Dropbox/BU Grad/THESIS/SimulationResults/BaseCase1/round2/",reader[x]),header=T),filename=reader[x]))
# alldat<-lapply(1:length(reader), function(x) cbind(read.csv(paste0("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/BaseCase1/round2/",reader[x]),header=T),filename=reader[x]))
# alldat<-do.call(rbind,alldat)
# 
# alldat$Half.in<-round(alldat$Half.in,2)
# alldat$Half.out<-round(alldat$Half.out,2)
# 
# BC1.mu1.half<-mean(alldat$Half.in[alldat$estalgo=="1param"])
# #[1] 91.98599
# BC1.mu1.Ratio<-mean(alldat$Ratio[alldat$estalgo=="1param"])
# #[1] 1.521244
# 
# mean(alldat$Ratio[alldat$estalgo=="trueEE"])
# # 1.505286
# mean(alldat$Ratio[alldat$estalgo=="DoseMod"])
# # 1.374871
# mean(alldat$Ratio[alldat$estalgo=="EverMod"])
# 
# overflow<-alldat[alldat$estalgo=="2param" & is.infinite(alldat$Ratio), names(alldat) %in% c("sim","seed")]
# overdat<-alldat[alldat$seed %in% overflow$seed,]
# # sort(unique(overdat$seed))
# 
# errors<-alldat[alldat$estalgo=="2param" & is.na(alldat$Ratio), names(alldat) %in% c("sim","seed")]
# errors<-errors[order(errors$sim),]
# errorseeds<-alldat$seed[alldat$estalgo=="2param" & is.na(alldat$Ratio)]
# errordat<-alldat[alldat$seed %in% errorseeds,]
# # sort(unique(errorseeds))
# 
# # Initialized the error seeds to rerun - issue discovered in determining the index of the maximum logL
# 
# ## OLD August 21, 2017 - Round 2 - N=905 worked, investigate fails ##########################
# 
# # LOOKING AT THE 905 SIMULATIONS THAT DID NOT PRODUCE ERRORS 
# #   OR OVERFLOW IN THE 2 PARAMETER ESTIMATION
# #     August 21, 2017
# 
# gooddat<-alldat[!(alldat$seed %in% errorseeds) & !(alldat$seed %in% overdat$seed),]
# 
# mean(gooddat$Ratio[gooddat$estalgo=="trueEE"])
# # 1.510026
# mean(gooddat$Ratio[gooddat$estalgo=="DoseMod"])
# # 1.376188
# mean(gooddat$Ratio[gooddat$estalgo=="EverMod"])
# 
# 
# nrow(gooddat[gooddat$estalgo=="1param",])
# # 905
# mean(gooddat$Half.in[gooddat$estalgo=="1param"])
# # 93.21657
# mean(gooddat$Ratio[gooddat$estalgo=="1param"])
# # 1.527075
# 
# mean(gooddat$Half.in[gooddat$estalgo=="2param"])
# # 23729353
# mean(gooddat$Half.out[gooddat$estalgo=="2param"])
# # 105.9194
# mean(gooddat$Ratio[gooddat$estalgo=="2param"])
# # 54888249637
# nrow(gooddat[gooddat$estalgo=="2param",])
# # 905
# 
# mean(gooddat$Half.in[gooddat$estalgo=="2param" & gooddat$Half.in<=500])
# # 110.6416
# mean(gooddat$Half.out[gooddat$estalgo=="2param" & gooddat$Half.in<=500])
# # 109.7897
# mean(gooddat$Ratio[gooddat$estalgo=="2param" & gooddat$Half.in<=500])
# # 1.5762
# nrow(gooddat[gooddat$Half.in>500 & gooddat$estalgo=="2param",])
# # 58
# 
# mean(gooddat$Half.in[gooddat$estalgo=="2param" & gooddat$Half.in<=900])
# # 126.5406
# mean(gooddat$Half.out[gooddat$estalgo=="2param" & gooddat$Half.in<=900])
# # 108.0648
# mean(gooddat$Ratio[gooddat$estalgo=="2param" & gooddat$Half.in<=900])
# # 1.608093
# nrow(gooddat[gooddat$Half.in>900 & gooddat$estalgo=="2param",])
# # 33
# 
# #alpha*beta=mean
# #start the 2 param search by looking for a single param and use as the prior
# 
# 
# # Failures weekend of August 27
# rfail<-c(188,170,87,62,116,38,108,181,143,96,175,113,103,99,127,68,55,144,180,131,111,19)
# rfail<-sort(rfail)
# rfail<-rfail*5+1
# rerun.seeds<-sort(c(rfail,rfail+1,rfail+2,rfail+3,rfail+4))
# 
# ## OLD August 21, 2017 - Round 2 - N=95 errors, with PLL contour plots ################### 
# ##  ERRORS IN 2 PARAMETER ESTIMATION ALGORITHM FOR BASECASE 1
# 
# ## LOOK AT PROFILE LOG LIKELIHOODS FOR SEEDS WITH 2-PARAMETER ALGORITHM OVERFLOW OR FAILURE
# seed.contour<-function(seednum,issue){
#   dat<-read.csv(paste0(getwd(),paste0("/SimulationResults/BaseCase1/failures/PLLv2_seed",paste0(seednum,".csv"))))
#   dat$hout<-as.numeric(dat$hout)
#   dat$hin<-as.numeric(dat$hin)
#   rownames(dat)<-NULL
#   dat<-dat[order(dat$hout,dat$hin),]
#   
#   g<-expand.grid(hin=seq(0,900,5), hout=seq(0,900,5))
#   g$z<-dat$logLik[dat$hin==g$hin & dat$hout==g$hout]
#   z.matrix<-matrix(g$z, nrow=length(seq(0,900,5)))
#   
#   #limits for marginal profile likelihood CI
#   lower.limit1a <- max(dat$logLik)-(qchisq(.90,1)/2)
#   lower.limit1b <- max(dat$logLik)-(qchisq(.95,1)/2)
#   lower.limit1c <- max(dat$logLik)-(qchisq(.99,1)/2)
#   
#   contour(seq(0,900,5),seq(0,900,5),z.matrix, xlab="half.in", ylab="half.out", levels=c(lower.limit1c,lower.limit1b,lower.limit1a), lty=c(3,2,1), col=c("grey80",1,"grey50"), lwd=c(2,2,2))
#   
#   onep<-dat[dat$hin==dat$hout,]
#   max1p<-onep$hin[onep$logLik==max(onep$logLik)]
# 
#   points(90,90, pch=16, col="blue", cex=1.5)
#   lines(seq(0,500,1)~seq(0,500,1),col="blue")
#   points(dat$hin[dat$logLik==max(dat$logLik)],dat$hout[dat$logLik==max(dat$logLik)], pch=16, col=2, cex=1.5)
#   legend('topright', c('99% marginal CI contour','95% marginal CI contour','90% marginal CI contour','Half Estimate: 1-param Algo','Half Estimates: 2-param PLL','True 1-param Half'), lty=c(3,2,1,NA,NA,NA), col=c("grey80",1,"grey50",3,2,"blue"), lwd=c(2,2,2,NA,NA,NA), pch=c(NA,NA,NA,16,16,16), bty='n', cex=.8,bg='white')
#   abline(v=dat$hin[dat$logLik==max(dat$logLik)], col=2, lty=2)
#   abline(h=dat$hout[dat$logLik==max(dat$logLik)], col=2, lty=2)
#   points(max1p,max1p, pch=16, col=3, cex=1.5)  
#   title(paste0("PLL Contours BaseCase1 Simulation Seed: ",seednum))
#   mtext(issue,side=3)
# }
# 
# seed.contour(seednum=628608,issue="no issues")
# 
# seed.contour(seednum=4467,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=72642,issue="overflow in 2 parameter estimation") # small
# seed.contour(seednum=125407,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=126590,issue="overflow in 2 parameter estimation") # large
# seed.contour(seednum=136292,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=142995,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=151406,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=219760,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=233691,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=249958,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=273765,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=383227,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=416155,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=458175,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=514429,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=521706,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=527206,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=530473,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=549722,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=556817,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=571120,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=617200,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=636611,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=694763,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=698128,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=714360,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=745270,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=766400,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=791848,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=832048,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=841182,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=876034,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=877153,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=907765,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=915734,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=927153,issue="overflow in 2 parameter estimation")
# seed.contour(seednum=328608,issue="overflow in 2 parameter estimation")
# 
# seed.contour(seednum=67566,issue="failed 2 parameter estimation")
# seed.contour(seednum=98142,issue="failed 2 parameter estimation")
# seed.contour(seednum=135183,issue="failed 2 parameter estimation")
# seed.contour(seednum=154685,issue="failed 2 parameter estimation")
# seed.contour(seednum=174038,issue="failed 2 parameter estimation")
# seed.contour(seednum=175231,issue="failed 2 parameter estimation")
# seed.contour(seednum=208279,issue="failed 2 parameter estimation")
# seed.contour(seednum=208992,issue="failed 2 parameter estimation")
# seed.contour(seednum=220134,issue="failed 2 parameter estimation")
# seed.contour(seednum=230627,issue="failed 2 parameter estimation")
# seed.contour(seednum=250556,issue="failed 2 parameter estimation") # check
# seed.contour(seednum=254039,issue="failed 2 parameter estimation")
# seed.contour(seednum=256073,issue="failed 2 parameter estimation")
# seed.contour(seednum=256220,issue="failed 2 parameter estimation")
# seed.contour(seednum=300303,issue="failed 2 parameter estimation") # check
# seed.contour(seednum=324391,issue="failed 2 parameter estimation")
# seed.contour(seednum=329706,issue="failed 2 parameter estimation")
# seed.contour(seednum=334638,issue="failed 2 parameter estimation")
# seed.contour(seednum=336408,issue="failed 2 parameter estimation")
# seed.contour(seednum=339310,issue="failed 2 parameter estimation")
# seed.contour(seednum=342157,issue="failed 2 parameter estimation")
# seed.contour(seednum=355158,issue="failed 2 parameter estimation")
# seed.contour(seednum=362805,issue="failed 2 parameter estimation")
# seed.contour(seednum=391510,issue="failed 2 parameter estimation")
# seed.contour(seednum=403399,issue="failed 2 parameter estimation")
# seed.contour(seednum=410886,issue="failed 2 parameter estimation")
# seed.contour(seednum=450896,issue="failed 2 parameter estimation")
# seed.contour(seednum=509614,issue="failed 2 parameter estimation")
# seed.contour(seednum=510747,issue="failed 2 parameter estimation")
# seed.contour(seednum=526121,issue="failed 2 parameter estimation")
# seed.contour(seednum=556786,issue="failed 2 parameter estimation")
# seed.contour(seednum=561124,issue="failed 2 parameter estimation")
# seed.contour(seednum=574071,issue="failed 2 parameter estimation")
# seed.contour(seednum=577933,issue="failed 2 parameter estimation")
# seed.contour(seednum=592913,issue="failed 2 parameter estimation")
# seed.contour(seednum=607188,issue="failed 2 parameter estimation")
# seed.contour(seednum=616767,issue="failed 2 parameter estimation")
# seed.contour(seednum=626093,issue="failed 2 parameter estimation")
# seed.contour(seednum=652313,issue="failed 2 parameter estimation")
# seed.contour(seednum=658088,issue="failed 2 parameter estimation")
# seed.contour(seednum=736514,issue="failed 2 parameter estimation")
# seed.contour(seednum=778409,issue="failed 2 parameter estimation")
# seed.contour(seednum=793264,issue="failed 2 parameter estimation")
# seed.contour(seednum=803384,issue="failed 2 parameter estimation")
# seed.contour(seednum=806930,issue="failed 2 parameter estimation")
# seed.contour(seednum=807499,issue="failed 2 parameter estimation")
# seed.contour(seednum=814412,issue="failed 2 parameter estimation")
# seed.contour(seednum=821257,issue="failed 2 parameter estimation")
# seed.contour(seednum=825688,issue="failed 2 parameter estimation")
# seed.contour(seednum=832580,issue="failed 2 parameter estimation")
# seed.contour(seednum=842388,issue="failed 2 parameter estimation")
# seed.contour(seednum=849842,issue="failed 2 parameter estimation")
# seed.contour(seednum=875661,issue="failed 2 parameter estimation")
# seed.contour(seednum=927290,issue="failed 2 parameter estimation")
# seed.contour(seednum=929620,issue="failed 2 parameter estimation")
# seed.contour(seednum=947501,issue="failed 2 parameter estimation")
# seed.contour(seednum=966747,issue="failed 2 parameter estimation")
# seed.contour(seednum=990919,issue="failed 2 parameter estimation")
# 
# ## OLD August 27, 2017 - Round 3 - Increased sample size, Combined results #########
# 
# # INITIALIZED SIMULATIONS ON AUGUST 25 
# #  These simulations increased the sample size of subjects
# #    from 3,333 per scenario with 10,000 total to
# #    10,000 per scenario making 30,000 total
# #    Analyses were run using the Inner_26AUG2017.R scripts
# #    Re-runs for failed sims were run using Inner_29AUG2017.R
# #
# #       Lookup: Plasmode simulation
# 
# 
# reader<-list.files("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/BaseCase1/round3/27AUG2017")
# alldat<-lapply(1:length(reader), function(x) cbind(read.csv(paste0("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/BaseCase1/round3/27AUG2017/",reader[x]),header=T,fill=T),filename=reader[x]))
# alldat<-do.call(rbind,alldat)
# alldat<-alldat[order(alldat$sim),]
# alldat$Half.in<-round(alldat$Half.in,2)
# alldat$Half.out<-round(alldat$Half.out,2)
# 
# worked<-unique(sort(alldat$sim))
# full<-seq(1:1000)
# 
# failed<-full[!(full %in% worked)]
# set.seed(25)
# vals<-sample(1:1000000,size=1000)
# failseeds<-vals[failed]
# 
# write.csv(alldat,file="C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/BaseCase1/working.csv",row.names = FALSE)
# 
# overflow<-alldat[alldat$estalgo=="2param" & is.infinite(alldat$Ratio), names(alldat) %in% c("sim","seed")]
# overdat<-alldat[alldat$seed %in% overflow$seed,]
# # sort(unique(overdat$seed))
# 
# errors<-alldat[alldat$estalgo=="2param" & is.na(alldat$Ratio), names(alldat) %in% c("sim","seed")]
# errors<-errors[order(errors$sim),]
# errorseeds<-alldat$seed[alldat$estalgo=="2param" & is.na(alldat$Ratio)]
# errorsims<-alldat$sim[alldat$estalgo=="2param" & is.na(alldat$Ratio)]
# errordat<-alldat[alldat$seed %in% errorseeds,]
# # sort(unique(errorseeds))
# 
# failed<-sort(c(failed,errorsims))
# 
# gooddat<-alldat[!(alldat$sim %in% failed),]
# 
# mean(gooddat$Ratio[gooddat$estalgo=="trueEE"])
# # 1.500406
# mean(gooddat$Ratio[gooddat$estalgo=="DoseMod"])
# # 1.371308
# mean(gooddat$Ratio[gooddat$estalgo=="EverMod"])
# # 1.241791
# 
# nrow(gooddat[gooddat$estalgo=="1param",])
# # 989
# mean(gooddat$Half.in[gooddat$estalgo=="1param"])
# # 91.8435
# sd(gooddat$Half.in[gooddat$estalgo=="1param"])
# # 28.23615
# 
# meanRatio<-mean(gooddat$Ratio[gooddat$estalgo=="1param"])
# # 1.506693
# 
# # Coverage probability of the mean Ratio across the simulations for 1-param estimation algo
# mean(meanRatio >= gooddat$Ratio.95L[gooddat$estalgo=="1param"] & meanRatio <= gooddat$Ratio.95U[gooddat$estalgo=="1param"])
# # 0.9302326
# 
# # Coverage probability of the mean Ratio across the simulations for 2-param estimation algo
# mean(meanRatio >= gooddat$Ratio.95L[gooddat$estalgo=="2param"] & meanRatio <= gooddat$Ratio.95U[gooddat$estalgo=="2param"])
# # 0.8038423
# 
# mean(gooddat$Half.in[gooddat$estalgo=="2param"])
# # 145.6068
# max(gooddat$Half.in[gooddat$estalgo=="2param"])
# # 3840
# min(gooddat$Half.in[gooddat$estalgo=="2param"])
# # 0.01
# 
# mean(gooddat$Half.out[gooddat$estalgo=="2param"])
# # 87.26761
# max(gooddat$Half.out[gooddat$estalgo=="2param"])
# # 320
# min(gooddat$Half.out[gooddat$estalgo=="2param"])
# # 0.01
# 
# mean(gooddat$Ratio[gooddat$estalgo=="2param"])
# # 1.709529
# nrow(gooddat[gooddat$estalgo=="2param",])
# # 989
# 
# # AIC - penalty for two parameters
# mean(gooddat$logL[gooddat$estalgo=="1param"]>gooddat$logL[gooddat$estalgo=="2param"]) # 0.3033367
# mean(gooddat$logL[gooddat$estalgo=="1param"]>gooddat$logL[gooddat$estalgo=="trueEE"]) # 0.908999
# mean(gooddat$logL[gooddat$estalgo=="1param"]>gooddat$logL[gooddat$estalgo=="DoseMod"]) # 0.9979778
# mean(gooddat$logL[gooddat$estalgo=="1param"]>gooddat$logL[gooddat$estalgo=="EverMod"]) # 1
# 
# mean(gooddat$logL[gooddat$estalgo=="2param"]>gooddat$logL[gooddat$estalgo=="trueEE"]) # 0.8968655
# mean(gooddat$logL[gooddat$estalgo=="2param"]>gooddat$logL[gooddat$estalgo=="DoseMod"]) # 1
# mean(gooddat$logL[gooddat$estalgo=="2param"]>gooddat$logL[gooddat$estalgo=="EverMod"]) # 1
# 
# ## OLD August 27, 2017 - Round 3 - Investigating errors in 2 paramter estimation algo ######################################################
# 
# ## LOOK AT PROFILE LOG LIKELIHOODS FOR FAILED SIMS DURING 30,000 SUBJECTS RUNS 
# sim.contour<-function(simnum,issue){
#   dat<-read.csv(paste0("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/BaseCase1/failures/PLLround3_resim",paste0(simnum,".csv")))
#   dat$hout<-as.numeric(dat$hout)
#   dat$hin<-as.numeric(dat$hin)
#   rownames(dat)<-NULL
#   dat<-dat[order(dat$hout,dat$hin),]
#   
#   g<-expand.grid(hin=c(1,seq(5,900,5)), hout=c(1,seq(5,900,5)))
#   g$z<-dat$logLik[dat$hin==g$hin & dat$hout==g$hout]
#   z.matrix<-matrix(g$z, nrow=length(c(1,seq(5,900,5))))
#   
#   #limits for marginal profile likelihood CI
#   lower.limit1a <- max(dat$logLik)-(qchisq(.90,1)/2)
#   lower.limit1b <- max(dat$logLik)-(qchisq(.95,1)/2)
#   lower.limit1c <- max(dat$logLik)-(qchisq(.99,1)/2)
#   
#   contour(c(1,seq(5,900,5)),c(1,seq(5,900,5)),z.matrix, xlab="half.in", ylab="half.out", levels=c(lower.limit1c,lower.limit1b,lower.limit1a), lty=c(3,2,1), col=c("grey80",1,"grey50"), lwd=c(2,2,2))
#   
#   onep<-dat[dat$hin==dat$hout,]
#   max1p<-onep$hin[onep$logLik==max(onep$logLik)]
#   
#   xes<-sort(unique(dat$hin))
#   check1<-split.data.frame(dat,dat$hin)
#   checkin<-do.call(rbind,lapply(1:length(xes), function(t) check1[[t]][which.max(check1[[t]]$logLik),]))
#   check2<-split.data.frame(dat,dat$hout)
#   checkout<-do.call(rbind,lapply(1:length(xes), function(t) check2[[t]][which.max(check2[[t]]$logLik),]))
#   rm(check1,check2)
#   
#   points(90,90, pch=16, col="darkgoldenrod", cex=1.5)
#   points(dat$hin[dat$logLik==max(dat$logLik)],dat$hout[dat$logLik==max(dat$logLik)], pch=16, col=2, cex=1.5)
#   legend('topright', c('99% marginal CI contour','95% marginal CI contour','90% marginal CI contour','Half Estimate: 1-param Algo','Half Estimates: 2-param PLL','True 1-param Half','Profile Likelihood for incline','Profile Likelihood for decline'), lty=c(3,2,1,NA,NA,NA,1,1), col=c("grey80",1,"grey50",3,2,"darkgoldenrod","deeppink","blue"), lwd=c(2,2,2,NA,NA,NA,1,1), pch=c(NA,NA,NA,16,16,16,NA,NA), bty='n', cex=.8,bg='white')
#   lines(checkin$hout~checkin$hin,col="deeppink")
#   lines(checkout$hout~checkout$hin,col="blue")
#   points(max1p,max1p, pch=16, col=3, cex=1.5)  
#   title(paste0("PLL Contours BaseCase1 Simulation: ",simnum))
#   mtext(issue,side=3)
# }
# 
# sim.contour(simnum=159,issue="failed 2-param estimation")
# sim.contour(simnum=195,issue="failed 2-param estimation")
# 
# sim.contour(simnum=200,issue="failed 2-param estimation")
# 
# sim.contour(simnum=247,issue="failed 2-param estimation")
# sim.contour(simnum=297,issue="failed 2-param estimation")
# sim.contour(simnum=378,issue="failed 2-param estimation")
# 
# sim.contour(simnum=499,issue="failed 2-param estimation") 
# # Single-param maxlogLik=55, PLL 95% CI 30-90
# # Half-in parameter maxlogLik = 55, PLL 95% CI 20-135
# # Half-out parameter maxlogLik = 50, PLL 95% CI 15-145
# 
# sim.contour(simnum=540,issue="failed 2-param estimation")
# sim.contour(simnum=687,issue="failed 2-param estimation")
# sim.contour(simnum=848,issue="failed 2-param estimation")
# 
# sim.contour(simnum=858,issue="failed 2-param estimation")
# # Single-param maxlogLik=55, PLL 95% CI 20-95
# # Half-in parameter maxlogLik = 55, PLL 95% CI 1-130
# # Half-out parameter maxlogLik = 50, PLL 95% CI 1-145
# 
# 
# resim200<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/BaseCase1/failures/PLLround3_resim200.csv",header=T)
# curve95CI<-resim200[resim200$logLik>=max(resim200$logLik)-(qchisq(0.95,1)/2),]
# resim200$hin[resim200$logLik==max(resim200$logLik[resim200$pvar==2]) & resim200$pvar==2]
# resim200$hout[resim200$logLik==max(resim200$logLik[resim200$pvar==2]) & resim200$pvar==2]
# range(curve95CI$hin[curve95CI$hout==75])
# range(curve95CI$hout[curve95CI$hin==1])
# # Half-in parameter maxlogLik = 1, PLL 95% CI 1-10
# # Half-out parameter maxlogLik = 75, PLL 95% CI 15-200
# 
# resim200$hin[resim200$logLik==max(resim200$logLik[resim200$pvar==1]) & resim200$pvar==1]
# resim200.1<-resim200[resim200$pvar==1,]
# curve95CI<-resim200.1[resim200.1$logLik>=max(resim200.1$logLik)-(qchisq(0.95,1)/2),]
# range(curve95CI$hin)
# # Single-param maxlogLik=1, PLL 95% CI 1-50
# 
# 
# ## OLD November 10, 2017 ###################################################
# alldat2<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Basecase1_OPEEres.csv")
# info<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Basecase1_SimDetails.csv")
# truth<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Basecase1_TrueMods.csv")
# # newdat<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/BaseCase1/BC1_OPEE_resims.csv")
# # write.csv(alldat,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Basecase1_FullRes.csv")
# 
# # worked<-alldat$sim
# # full<-seq(1:1000)
# # failed<-full[!(full %in% worked)]
# # toolow<-sort(alldat$sim[alldat$Half.in<10 | alldat$In.95L<0])
# # alldat<-alldat[!(alldat$sim %in% toolow),-1]
# # alldat2<-rbind(alldat,newdat)
# # names(alldat2)
# 
# meanHalf<-mean(alldat2$Half.in); meanHalf
# # [1] 91.94101
# mean(alldat2$Half.in-90)
# 
# # Coverage probability of the mean Half-life across the simulations for 1-param estimation algo
# mean(meanHalf >= alldat2$In.95L & meanHalf <= alldat2$In.95U)
# # [1] 0.905
# mean(90 >= alldat2$In.95L & 90 <= alldat2$In.95U)
# 
# meanRatio<-mean(alldat2$Ratio)
# # Coverage probability of the mean Ratio across the simulations for 1-param estimation algo
# mean(meanRatio >= alldat2$Ratio.95L & meanRatio <= alldat2$Ratio.95U)
# # [1] 0.931
# 
# meantime<-mean(alldat2$solve.time)
# mean(alldat2$numiter)
# 
# mTrueRatio<-mean(truth$Ratio[truth$estalgo=="trueEE"])
# mean(mTrueRatio>=truth$Ratio.95L[truth$estalgo=="trueEE"] & mTrueRatio<=truth$Ratio.95U[truth$estalgo=="trueEE"])
# # [1] 0.947
# 
# mEverRatio<-mean(truth$Ratio[truth$estalgo=="EverMod"])
# mean(mEverRatio>=truth$Ratio.95L[truth$estalgo=="EverMod"] & mEverRatio<=truth$Ratio.95U[truth$estalgo=="EverMod"])
# # [1] 0.959
# mean(1.5>=truth$Ratio.95L[truth$estalgo=="EverMod"] & 1.5<=truth$Ratio.95U[truth$estalgo=="EverMod"])
# 
# mDoseRatio<-mean(truth$Ratio[truth$estalgo=="DoseMod"])
# mean(mDoseRatio>=truth$Ratio.95L[truth$estalgo=="DoseMod"] & mDoseRatio<=truth$Ratio.95U[truth$estalgo=="DoseMod"])
# # [1] 0.943
# mean(1.5>=truth$Ratio.95L[truth$estalgo=="DoseMod"] & 1.5<=truth$Ratio.95U[truth$estalgo=="DoseMod"])
# # [1] 0.299
# 
# ## COMBINE FILES FOR SEPARATED OUTPUT
# alldat2<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Basecase1_OPEEres.csv")
# info<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Basecase1_SimDetails.csv")
# truth<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Basecase1_TrueMods.csv")
# alldat2<-alldat2[,-1]
# names(alldat2)[21]<-"fit.time"
# truth<-truth[,-1]
# truth<-truth[,-12]
# info<-info[,-1]
# info<-info[,-7]
# names(info)[1]<-"sim.time"
# names(info)[5]<-"sim"
# alldat<-bind_rows(alldat2,truth)
# alldat<-merge(alldat,info)
# write.csv(alldat,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Basecase1_FullRes.csv",row.names = F)
# 
# ## OLD November 12, 2017 (Results using Inner_13NOV2017.R) ###################################################
# BC1<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Nov2017_FullRes/Basecase1_FullRes.csv",header=T)
# half1<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Nov2017_FullRes/Half1_FullRes.csv")
# half1k<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Nov2017_FullRes/Half1k_FullRes.csv")
# HR1<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Nov2017_FullRes/NullOR_FullRes.csv")
# HR5<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Nov2017_FullRes/OR5_FullRes.csv")
# n10k<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Nov2017_FullRes/N10k_FullRes.csv")
# n100k<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Nov2017_FullRes/N100k_FullRes.csv")
# out1k<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Nov2017_FullRes/Out1k_FullRes.csv")
# out10<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Nov2017_FullRes/Out10_FullRes.csv")
# fourg<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Nov2017_FullRes/FourScen_FullRes.csv")
# out1k4g<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Nov2017_FullRes/Out1k4G_FullRes.csv")
# hf1k4g<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Nov2017_FullRes/Half1k4G_FullRes.csv")
# noup<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Nov2017_FullRes/NoIncline_FullRes.csv")
# 
## FINAL RESULTS COMPILING ###################################################
## Basecase Scenario ########################################################
# - Manipulations required on November 2017 set, not January 2018 set #####
# BC1.est<-split.data.frame(BC1,BC1$estalgo)
#
# BC1.2p<-BC1.est[["2param"]]
# checksim<-BC1.2p$sim[duplicated(BC1.2p$sim)]
# check1<-BC1.2p[BC1.2p$sim %in% checksim,]
# failre<-sort(check1$sim[(is.na(check1$In.HSE) | is.na(check1$Out.HSE) | is.na(check1$Beta1.HSE)) & check1$h0==30])
# betterre<-sort(unique(check1$sim[!(check1$sim %in% failre)]))
# check2<-BC1.2p[!(BC1.2p$sim %in% checksim),]
# check1<-check1[!(check1$sim %in% failre & check1$h0==30),]
# check1<-check1[!(check1$sim %in% betterre & check1$h0==100),]
# BC1.2p<-bind_rows(check1,check2)
#
# BC1.est[["2param"]]<-BC1.2p
# BC1<-bind_rows(BC1.est)
# rm(BC1.est,BC1.2p,betterre,failre,check1,check2,checksim)
######
BC1<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Basecase1_FullRes.csv",header=T)
BC1$scen<-c("BC1")
BC1.2<-manidat(datst=BC1,h1=90,h2=90,rat=1.5)
BC1.2$nsize<-30000
BC1.2$ntraj<-3

## Basecase by Initialized Search Values ##################
BCinit<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/BC1_byInit_FullRes.csv",header=T)
table(BCinit$h0)
BCinit40<-BCinit[BCinit$h0==40,]
BCinit40$scen<-c("init40")
BCinit50<-BCinit[BCinit$h0==50,]
BCinit50$scen<-c("init50")
BCinit60<-BCinit[BCinit$h0==60,]
BCinit60$scen<-c("init60")
BCinit70<-BCinit[BCinit$h0==70,]
BCinit70$scen<-c("init70")
BCinit80<-BCinit[BCinit$h0==80,]
BCinit80$scen<-c("init80")
BCinit90<-BCinit[BCinit$h0==90,]
BCinit90$scen<-c("init90")
BCinit100<-BCinit[BCinit$h0==100,]
BCinit100$scen<-c("init100")
BCinit110<-BCinit[BCinit$h0==110,]
BCinit110$scen<-c("init110")
BCinit120<-BCinit[BCinit$h0==120,]
BCinit120$scen<-c("init120")
BCinit130<-BCinit[BCinit$h0==130,]
BCinit130$scen<-c("init130")
BCinit180<-BCinit[BCinit$h0==180,]
BCinit180$scen<-c("init180")
BCinit200<-BCinit[BCinit$h0==200,]
BCinit200$scen<-c("init200")
BCinit40.2<-manidat(datst=BCinit40,h1=90,h2=90,rat=1.5)
BCinit50.2<-manidat(datst=BCinit50,h1=90,h2=90,rat=1.5)
BCinit60.2<-manidat(datst=BCinit60,h1=90,h2=90,rat=1.5)
BCinit70.2<-manidat(datst=BCinit70,h1=90,h2=90,rat=1.5)
BCinit80.2<-manidat(datst=BCinit80,h1=90,h2=90,rat=1.5)
BCinit90.2<-manidat(datst=BCinit90,h1=90,h2=90,rat=1.5)
BCinit100.2<-manidat(datst=BCinit100,h1=90,h2=90,rat=1.5)
BCinit110.2<-manidat(datst=BCinit110,h1=90,h2=90,rat=1.5)
BCinit120.2<-manidat(datst=BCinit120,h1=90,h2=90,rat=1.5)
BCinit130.2<-manidat(datst=BCinit130,h1=90,h2=90,rat=1.5)
BCinit180.2<-manidat(datst=BCinit180,h1=90,h2=90,rat=1.5)
BCinit200.2<-manidat(datst=BCinit200,h1=90,h2=90,rat=1.5)
BCinit.all<-rbind(BCinit40.2,BCinit50.2,BCinit60.2,BCinit70.2,BCinit80.2,BCinit90.2,BCinit100.2,BCinit110.2,BCinit120.2,BCinit130.2,BCinit180.2,BCinit200.2)
BCinit.all$nsize<-30000
BCinit.all$ntraj<-3
write.csv(BCinit.all,"C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/InitResults_27MAR2018.csv",row.names = F)

## Basecase with N=1,000 ###################################################
# # Clean the initialization fails ##########
# n1ka<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/N1k_FullRes.csv")
# n1kb<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/N1k_FullRes_FEB2018.csv")
# 
# n1k<-n1ka[!(n1ka$estalgo %in% c("1param","2param")),]
# n1kopee1<-n1ka[n1ka$estalgo=="1param",]
# n1kopee2<-n1kb[n1kb$estalgo=="1param",]
# n1ktpee1<-n1ka[n1ka$estalgo=="2param",]
# n1ktpee2<-n1kb[n1kb$estalgo=="2param",]
# 
# fopee1<-sort(n1kopee1$sim[is.na(n1kopee1$In.HSE) | is.na(n1kopee1$Beta1.HSE) | is.infinite(n1kopee1$Ratio)])
# fopee2<-sort(n1kopee2$sim[is.na(n1kopee2$In.HSE) | is.na(n1kopee2$Beta1.HSE) | is.infinite(n1kopee2$Ratio)])
# use1<-fopee1[fopee1 %in% fopee2]
# use2<-fopee1[!(fopee1 %in% fopee2)]
# use3<-n1kopee1$sim[!(n1kopee1$sim %in% fopee1)]
# n1kopee1<-n1kopee1[n1kopee1$sim %in% use1 | n1kopee1$sim %in% use3,]
# n1kopee2<-n1kopee2[n1kopee2$sim %in% use2,]
# n1k<-rbind(n1k,n1kopee1,n1kopee2)
# 
# ftpee1<-sort(n1ktpee1$sim[is.na(n1ktpee1$In.HSE) | is.na(n1ktpee1$Out.HSE) | is.na(n1ktpee1$Beta1.HSE) | is.infinite(n1ktpee1$Ratio)])
# ftpee2<-sort(n1ktpee2$sim[is.na(n1ktpee2$In.HSE) | is.na(n1ktpee2$Out.HSE) | is.na(n1ktpee2$Beta1.HSE) | is.infinite(n1ktpee2$Ratio)])
# tuse1<-ftpee1[ftpee1 %in% ftpee2]
# tuse2<-ftpee1[!(ftpee1 %in% ftpee2)]
# tuse3<-n1ktpee1$sim[!(n1ktpee1$sim %in% ftpee1)]
# n1ktpee1<-n1ktpee1[n1ktpee1$sim %in% tuse1 | n1ktpee1$sim %in% tuse3,]
# n1ktpee2<-n1ktpee2[n1ktpee2$sim %in% tuse2,]
# n1k<-rbind(n1k,n1ktpee1,n1ktpee2)
# write.csv(n1k,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/N1k_UseRes.csv",row.names = F)
########
n1k<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/N1k_UseRes.csv")
n1k$scen<-c("N1k")
n1k.2<-manidat(datst=n1k,h1=90,h2=90,rat=1.5)
n1k.2$nsize<-1000
n1k.2$ntraj<-3

# ## Four Risk Profiles with N=1,000 ###################################################
# n1k4G<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/N1k4G_FullRes.csv")
# n1k4G$scen<-c("N1k.4G")
# n1k4G.2<-manidat(datst=n1k4G,h1=90,h2=90,rat=1.5)
# 
## Basecase with N=10,000 ###################################################
# - Manipulations required on November 2017 set, not January 2018 set #####
# n10k.est<-split.data.frame(n10k,n10k$estalgo)
#
# n10k.2p<-n10k.est[["2param"]]
# checksim<-n10k.2p$sim[duplicated(n10k.2p$sim)]
# check1<-n10k.2p[n10k.2p$sim %in% checksim,]
# failre<-sort(check1$sim[(is.na(check1$In.HSE) | is.na(check1$Out.HSE) | is.na(check1$Beta1.HSE)) & check1$h0==30])
# betterre<-sort(unique(check1$sim[!(check1$sim %in% failre)]))
# check2<-n10k.2p[!(n10k.2p$sim %in% checksim),]
# check1<-check1[!(check1$sim %in% failre & check1$h0==30),]
# check1<-check1[!(check1$sim %in% betterre & check1$h0==100),]
# n10k.2p<-bind_rows(check1,check2)
#
# n10k.est[["2param"]]<-n10k.2p
#
# n10k<-bind_rows(n10k.est)
# rm(n10k.est,n10k.2p,betterre,failre,check1,check2,checksim)

#####
n10k<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/N10k_FullRes.csv")
n10k$scen<-c("N10k")
n10k.2<-manidat(datst=n10k,h1=90,h2=90,rat=1.5)
n10k.2$nsize<-10000
n10k.2$ntraj<-3

## Basecase with N=100,000 ###################################################
n100k<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/N100k_FullRes.csv")
n100k$scen<-c("N100k")
n100k.2<-manidat(datst=n100k,h1=90,h2=90,rat=1.5)
n100k.2$nsize<-100000
n100k.2$ntraj<-3

## Half = 1 day ########################################################
half1<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Half1_FullRes.csv")
half1$scen<-c("Half1")
half1.2<-manidat(datst=half1,h1=1,h2=1,rat=1.5)
half1.2$nsize<-30000
half1.2$ntraj<-3

## Half = 10 days 3 risk profiles ########################################################
half10<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Half10_FullRes.csv")
half10$scen<-c("Half10")
half10.2<-manidat(datst=half10,h1=10,h2=10,rat=1.5)
half10.2$nsize<-30000
half10.2$ntraj<-3

## Half = 10 days 4 risk profiles ########################################################
half10.4g<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Half10_4G_FullRes.csv")
half10.4g$scen<-c("Half10.4G")
half10.4g.2<-manidat(datst=half10.4g,h1=10,h2=10,rat=1.5)
## 2 failed OPEE - investigate sims # 659, 880
half10.4g.2$nsize<-40000
half10.4g.2$ntraj<-4

## Half = 30 days 4 risk profiles ########################################################
half30.4g<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Half30_4G_FullRes.csv")
half30.4g$scen<-c("Half30.4G")
half30.4g.2<-manidat(datst=half30.4g,h1=30,h2=30,rat=1.5)
half30.4g.2$nsize<-40000
half30.4g.2$ntraj<-4

## Half = 450 days with 4 risk profiles #######################################
half450<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Half450_4G_FullRes.csv")
half450$scen<-c("Half450.4G")
half450.2<-manidat(datst=half450,h1=450,h2=450,rat=1.5)
half450.2$nsize<-40000
half450.2$ntraj<-4

## Half = 1000 days ########################################################
half1k<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Half1k_FullRes.csv")
half1k$scen<-c("Half1k")
half1k.2<-manidat(datst=half1k,h1=1000,h2=1000,rat=1.5)
half1k.2$nsize<-30000
half1k.2$ntraj<-3

## Four Groups Half-Life=1000 days Scenario #####################################
hf1k4g<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Half1k4G_FullRes.csv")
hf1k4g$scen<-c("Half1k4G")
hf1k4g.2<-manidat(datst=hf1k4g,h1=1000,h2=1000,rat=1.5)
hf1k4g.2$nsize<-40000
hf1k4g.2$ntraj<-4

## Null Odds Ratio ############################################################
HR1<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/NullOR_FullRes.csv")
HR1$scen<-c("HR1")
HR1.2<-manidat(datst=HR1,h1=90,h2=90,rat=1)
HR1.2$nsize<-30000
HR1.2$ntraj<-3

## Odds Ratio 1.1 (10 percent excess) ###########################################
HR10p<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/OR10percent_FullRes.csv")
HR10p$scen<-c("HR10p")
HR10p.2<-manidat(datst=HR10p,h1=90,h2=90,rat=1.1)
HR10p.2$nsize<-30000
HR10p.2$ntraj<-3

## Odds Ratio 1.1 (10 percent excess) ###########################################
HR20p<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/OR20percent_FullRes.csv")
HR20p$scen<-c("HR20p")
HR20p.2<-manidat(datst=HR20p,h1=90,h2=90,rat=1.2)
HR20p.2$nsize<-30000
HR20p.2$ntraj<-3

## Odds Ratio 5 #################################################################
HR5<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/OR5_FullRes.csv")
HR5$scen<-c("HR5")
HR5.2<-manidat(datst=HR5,h1=90,h2=90,rat=5)
HR5.2$nsize<-30000
HR5.2$ntraj<-3

## Two-Half-Life-Parameters Scenario: 90,10 ###################################
out10<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Out10_FullRes.csv")
out10$scen<-c("Out10")
out10.2<-manidat(datst=out10,h1=90,h2=10,rat=1.5)
out10.2$nsize<-30000
out10.2$ntraj<-3

## Two-Half-Life-Parameters Scenario with Four Groups: 90,10 ###################################
out10.4g<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Out10_4G_FullRes.csv")
out10.4g$scen<-c("Out10.4G")
out10.4g.2<-manidat(datst=out10.4g,h1=90,h2=10,rat=1.5)
out10.4g.2$nsize<-40000
out10.4g.2$ntraj<-4

## Two-Half-Life-Parameters Scenario with Four Groups: 90,30 ###################################
out30.4g<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Out30_4G_FullRes.csv")
out30.4g$scen<-c("Out30.4G")
out30.4g.2<-manidat(datst=out30.4g,h1=90,h2=30,rat=1.5)
out30.4g.2$nsize<-40000
out30.4g.2$ntraj<-4

## Two-Half-Life-Parameters Scenario with Four Groups: 90,450 ###################################
out450.4g<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Out450_4G_FullRes.csv")
out450.4g$scen<-c("Out450.4G")
out450.4g.2<-manidat(datst=out450.4g,h1=90,h2=450,rat=1.5)
out450.4g.2$nsize<-40000
out450.4g.2$ntraj<-4

## Two-Half-Life-Parameters Scenario with Four Groups: 450,90 ###################################
in450.4g<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/In450_4G_FullRes.csv")
in450.4g$scen<-c("In450.4G")
in450.4g.2<-manidat(datst=in450.4g,h1=450,h2=90,rat=1.5)
in450.4g.2$nsize<-40000
in450.4g.2$ntraj<-4

## Two-Half-Life-Parameters Scenario: 90,1000 ###################################
# - Manipulations required on November 2017 set, not January 2018 set #####
# out1k.est<-split.data.frame(out1k,out1k$estalgo)
#
# out1k.2p<-out1k.est[["2param"]]
# checksim<-out1k.2p$sim[duplicated(out1k.2p$sim)]
# check1<-out1k.2p[out1k.2p$sim %in% checksim,]
# failre<-sort(check1$sim[(is.na(check1$In.HSE) | is.na(check1$Out.HSE) | is.na(check1$Beta1.HSE)) & check1$h0==30])
# betterre<-sort(unique(check1$sim[!(check1$sim %in% failre)]))
# check2<-out1k.2p[!(out1k.2p$sim %in% checksim),]
# check1<-check1[!(check1$sim %in% failre & check1$h0==30),]
# check1<-check1[!(check1$sim %in% betterre & check1$h0==100),]
# out1k.2p<-bind_rows(check1,check2)
# out1k.est[["2param"]]<-out1k.2p
#
# out1k<-bind_rows(out1k.est)
# rm(check1,check2,betterre,failre,out1k.2p,out1k.est,checksim)

######
out1k<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Out1k_FullRes.csv")
out1k$scen<-c("Out1k")
out1k.2<-manidat(datst=out1k,h1=90,h2=1000,rat=1.5)
out1k.2$nsize<-30000
out1k.2$ntraj<-3

## Four Groups Two-Half-Lives 90,1000 days ######################################
out1k4g<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Out1k4G_FullRes.csv")
out1k4g$scen<-c("Out1k4G")
out1k4g.2<-manidat(datst=out1k4g,h1=90,h2=1000,rat=1.5)
out1k4g.2$nsize<-40000
out1k4g.2$ntraj<-4

## Four Groups Basecase Scenario ###############################################
# - Manipulations required on November 2017 set, not January 2018 set #####
# fourg.est<-split.data.frame(fourg,fourg$estalgo)
#
# fourg.2p<-fourg.est[["2param"]]
# checksim<-fourg.2p$sim[duplicated(fourg.2p$sim)]
# check1<-fourg.2p[fourg.2p$sim %in% checksim,]
# failre<-sort(check1$sim[(is.na(check1$In.HSE) | is.na(check1$Out.HSE) | is.na(check1$Beta1.HSE)) & check1$h0==30])
# betterre<-sort(unique(check1$sim[!(check1$sim %in% failre)]))
# check2<-fourg.2p[!(fourg.2p$sim %in% checksim),]
# check1<-check1[!(check1$sim %in% failre & check1$h0==30),]
# check1<-check1[!(check1$sim %in% betterre & check1$h0==100),]
# fourg.2p<-bind_rows(check1,check2)
# fourg.est[["2param"]]<-fourg.2p
#
# fourg<-bind_rows(fourg.est)
# rm(fourg.est,fourg.2p,betterre,failre,check1,check2,checksim)

######
fourg<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/FourScen_FullRes.csv")
fourg$scen<-c("FourG")
fourg.2<-manidat(datst=fourg,h1=90,h2=90,rat=1.5)
fourg.2$nsize<-40000
fourg.2$ntraj<-4

## No Incline Group Basecase Scenario ###########################################
noup<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/NoIncline_FullRes.csv")
noup$scen<-c("NoUp")
noup.2<-manidat(datst=noup,h1=90,h2=90,rat=1.5)
noup.2$nsize<-30000
noup.2$ntraj<-3

## Dosing Variation Models - Up/Down split in 1/2 Cp=(1,2) ######################
dosesims<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Dosing_FullRes.csv")
dosesims$scen<-c("DoseMods")
dosesims.2<-manidat(datst=dosesims,h1=90,h2=90,rat=1.5)
dosesims.2$nsize<-30000
dosesims.2$ntraj<-5


## MULTIVARIATE MODEL DEVELOPMENT ##############

# ## - Create dataset from BWHS sample  February 2018 #####
# inme<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/smoking and cvd for sims_19FEB2018.csv", header=T)
# names(inme)
#
#
# inme2<-inme[,c("LithoCod","tstart1","tstart2","tstart3","tstart4","tstart5","tstart6","tstart7","tstart8","tstart9","tstart10","tend1","tend2","tend3","tend4","tend5","tend6","tend7","tend8","tend9","tend10","dose1","dose2","dose3","dose4","dose5","dose6","dose7","dose8","dose9","dose10","cdose1","cdose2","cdose3","cdose4","cdose5","cdose6","cdose7","cdose8","cdose9","cdose10","casetype","period","casex","time1","time2","age","bmi","smoker","currD","unkflag","cholmed","vigexcat2","vigex34","highchol","famhxcvd","alccurr","alcpast","smoked","smokever","switch","menostat1","menostat2","menostatm","agemenlt45","agemen45t49","agemenge50","agemenmiss","notoyes","yestono","fullnon","fullsmoke","yearcase","diabetes","cumyrs","cumdose","currP","hypertension","packyrs","summiss","subset")]
# # summary(inme2)
# names(inme2)
# names(inme2)[1:41]<-c("ID","tStart1","tStart2","tStart3","tStart4","tStart5","tStart6","tStart7","tStart8","tStart9","tStart10","tEnd1","tEnd2","tEnd3","tEnd4","tEnd5","tEnd6","tEnd7","tEnd8","tEnd9","tEnd10","Dose1","Dose2","Dose3","Dose4","Dose5","Dose6","Dose7","Dose8","Dose9","Dose10","Packs1","Packs2","Packs3","Packs4","Packs5","Packs6","Packs7","Packs8","Packs9","Packs10")
# names(inme2)[44:46]<-c("event","time","tstop")
# rm(inme)
#
# inme2$currD[is.na(inme2$currD)]<-0
# inme2$unkflag[is.na(inme2$unkflag)]<-0
#
# # summary(inme2)
#
# inme3<-inme2[inme2$unkflag != 1,] # excluding missing smoking status
# write.csv(inme3,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/BWHS_ForSims.csv",row.names=F)
#
# ## - Fit the data on the real Cox/Pooled 1-year intervals dataset #######
#
# cox.covs1<-c("bmi","cholmed","highchol","vigexcat2","vigex34","famhxcvd","menostat1","menostatm","agemenlt45","agemen45t49","agemenmiss","alccurr","alcpast","diabetes","hypertension")
# coxdat<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/BWHS_COX.csv", header=T)
# coxdat<-coxdat[order(-coxdat$time,-coxdat$ID),]
#
# finmod<-speedglm(as.formula(paste("event ~ smoker + smoked + age +",paste(cox.covs1,collapse="+"))),family=binomial(),data=coxdat)
#
# ## PRINT THE VALUES USED FOR SIMULATION PARAMETERS #####
# betas<-finmod$coefficients[-(2:3)]
# names(betas)[1]<-"Int"
#
# ## - Output the Betas #####
# saveRDS(betas,file="C:/Users/Hanna/Dropbox/BU Grad/THESIS/Betas_ForSims.rds")

## Multivariate multi-trajectory BWHS sims #######################
mvh3<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/BWHS_MVSims_FullRes.csv")
mvh3$scen<-c("MVmulti")
mvh3.2<-manidat(datst=mvh3,h1=3,h2=3,rat=3)
mvh3.2$nsize<-51303
mvh3.2$ntraj<-51303

## Multivariate multi-trajectory BWHS sims on simplified dataset ###############
mv2h3<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/BWHS2_MVSims_FullRes.csv")
mv2h3$scen<-c("MVmono") ## restricted set of never smokers, and quitters and smokers throughout with at least 10 years exposure at baseline
mv2h3.2<-manidat(datst=mv2h3,h1=3,h2=3,rat=3)
mv2h3.2$nsize<-44537
mv2h3.2$ntraj<-3

## BWHS Sims - Half-life=3 months, HR=1.5, Full sample ## AUGUST 2018 ##########
hf3m.hr50p<-read.csv("C:/Users/gerlovin/Dropbox/BU Grad/THESIS/SimulationResults/FullBWHS_Half3m_HR50p_31JUL2018.csv")
hf3m.hr50p$scen<-c("Hf3m.HR50p")
hf3m.hr50p.2<-manidat(datst=hf3m.hr50p,h1=0.25,h2=0.25,rat=1.5)
hf3m.hr50p.2$nsize<-51302
hf3m.hr50p.2$ntraj<-51302

## BWHS Sims - Half-life=3 months, HR=3, Full sample ## AUGUST 2018 ##########
hf3m.hr3<-read.csv("C:/Users/gerlovin/Dropbox/BU Grad/THESIS/SimulationResults/FullBWHS_Half3m_HR3_01AUG2018.csv")
hf3m.hr3$scen<-c("Hf3m.HR3")
hf3m.hr3.2<-manidat(datst=hf3m.hr3,h1=0.25,h2=0.25,rat=3)
hf3m.hr3.2$nsize<-51302
hf3m.hr3.2$ntraj<-51302

## BWHS Sims - Half-life=3 years, HR=1.5, Full sample ## AUGUST 2018 ##########
hf3y.hr50p<-read.csv("C:/Users/gerlovin/Dropbox/BU Grad/THESIS/SimulationResults/FullBWHS_Half3y_HR50p_31JUL2018.csv")
hf3y.hr50p$scen<-c("Hf3y.HR50p")
hf3y.hr50p.2<-manidat(datst=hf3y.hr50p,h1=3,h2=3,rat=1.5)
hf3y.hr50p.2$nsize<-51302
hf3y.hr50p.2$ntraj<-51302

## BWHS Sims - Half-life=3 years, HR=3, Full sample ## AUGUST 2018 ##########
hf3y.hr3<-read.csv("C:/Users/gerlovin/Dropbox/BU Grad/THESIS/SimulationResults/FullBWHS_Half3y_HR3_01AUG2018.csv")
hf3y.hr3$scen<-c("Hf3y.HR3")
hf3y.hr3.2<-manidat(datst=hf3y.hr3,h1=3,h2=3,rat=3)
hf3y.hr3.2$nsize<-51302
hf3y.hr3.2$ntraj<-51302

## BWHS Sims - Half-life=10 years, HR=1.5, Full sample ## AUGUST 2018 ##########
hf10y.hr50p<-read.csv("C:/Users/gerlovin/Dropbox/BU Grad/THESIS/SimulationResults/FullBWHS_Half10y_HR50p_31JUL2018.csv")
hf10y.hr50p$scen<-c("Hf10y.HR50p")
hf10y.hr50p.2<-manidat(datst=hf10y.hr50p,h1=10,h2=10,rat=1.5)
hf10y.hr50p.2$nsize<-51302
hf10y.hr50p.2$ntraj<-51302

## BWHS Sims - Half-life=10 years, HR=3, Full sample ## AUGUST 2018 ##########
hf10y.hr3<-read.csv("C:/Users/gerlovin/Dropbox/BU Grad/THESIS/SimulationResults/FullBWHS_Half10y_HR3_01AUG2018.csv")
hf10y.hr3$scen<-c("Hf10y.HR3")
hf10y.hr3.2<-manidat(datst=hf10y.hr3,h1=10,h2=10,rat=3)
hf10y.hr3.2$nsize<-51302
hf10y.hr3.2$ntraj<-51302

## BWHS Sims - Half-life=20 years, HR=1.5, Full sample ## AUGUST 2018 ##########
hf20y.hr50p<-read.csv("C:/Users/gerlovin/Dropbox/BU Grad/THESIS/SimulationResults/FullBWHS_Half20y_HR50p_01AUG2018.csv")
hf20y.hr50p$scen<-c("Hf20y.HR50p")
hf20y.hr50p.2<-manidat(datst=hf20y.hr50p,h1=20,h2=20,rat=1.5)
hf20y.hr50p.2$nsize<-51302
hf20y.hr50p.2$ntraj<-51302

## BWHS Sims - Half-life=20 years, HR=3, Full sample ## AUGUST 2018 ##########
hf20y.hr3<-read.csv("C:/Users/gerlovin/Dropbox/BU Grad/THESIS/SimulationResults/FullBWHS_Half20y_HR3_01AUG2018.csv")
hf20y.hr3$scen<-c("Hf20y.HR3")
hf20y.hr3.2<-manidat(datst=hf20y.hr3,h1=20,h2=20,rat=3)
hf20y.hr3.2$nsize<-51302
hf20y.hr3.2$ntraj<-51302

#############################################################################

## OUTPUT FULL RESULTS INTO ONE FILE #######################
fullres<-bind_rows(BC1.2,half1.2,half10.4g.2,half10.2,half30.4g.2,half450.2,half1k.2,hf1k4g.2,n1k.2,n10k.2,n100k.2,HR1.2,HR10p.2,HR20p.2,HR5.2,out10.2,out10.4g.2,out30.4g.2,in450.4g.2,out450.4g.2,out1k.2,out1k4g.2,fourg.2,noup.2,dosesims.2,mvh3.2,mv2h3.2)
# write.csv(fullres,"C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/AllSimResults_27MAR2018.csv",row.names = F)

fullres<-bind_rows(hf3m.hr50p.2,hf3m.hr3.2,hf3y.hr50p.2,hf3y.hr3.2,hf10y.hr50p.2,hf10y.hr3.2,hf20y.hr50p.2,hf20y.hr3.2)
# write.csv(fullres,"C:/Users/gerlovin/Dropbox/BU Grad/Thesis/SimulationResults/FullBWHS_SimResults_02AUG2018.csv",row.names = F)

# ## FULL RESULTS READ FILE ##############################################
# fullres<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/AllSimResults_27MAR2018.csv")
fullres$scen<-factor(fullres$scen)

nopee<-fmtconvert(tapply(fullres$excl[fullres$estalgo=="1param"],fullres$scen[fullres$estalgo=="1param"],sum),0)
ntpee<-fmtconvert(tapply(fullres$excl[fullres$estalgo=="2param"],fullres$scen[fullres$estalgo=="2param"],sum),0)
InputRatio<-tapply(fullres$rat,fullres$scen,mean)
TrueIn<-tapply(fullres$h1,fullres$scen,mean)
TrueOut<-tapply(fullres$h2,fullres$scen,mean)
TrueN<-tapply(fullres$nsize,fullres$scen,mean)
TrueTraj<-tapply(fullres$ntraj,fullres$scen,mean)
TrueHalf<-ifelse(TrueIn==TrueOut,TrueIn,paste0("(",paste0(TrueIn,paste0(",",paste0(TrueOut,")")))))
# useorder<-c("BC1","N1k","N10k","N100k","FourG","NoUp","DoseMods","HR1","HR10p","HR20p","HR5","Half1","Half10","Half10.4G","Half30.4G","Half450.4G","Half1k","Half1k4G","MVmono","MVmulti","Out10","Out10.4G","Out30.4G","In450.4G","Out450.4G","Out1k","Out1k4G")
useorder<-c("Hf3m.HR50p","Hf3y.HR50p","Hf10y.HR50p","Hf20y.HR50p","Hf3m.HR3","Hf3y.HR3","Hf10y.HR3","Hf20y.HR3")

## Calculating Percent Bias ##############
fullres$diff1a<-(fullres$Half.in-fullres$h1)/fullres$h1
fullres$diff1b<-(fullres$Half.in-fullres$h1)
fullres$diff2a<-(fullres$Half.out-fullres$h2)/fullres$h2
fullres$diff2b<-(fullres$Half.out-fullres$h2)
fullres$diff3a<-(fullres$Ratio-fullres$rat)/fullres$rat
fullres$diff3b<-(fullres$Ratio-fullres$rat)

# playres<-fullres[fullres$scen %in% c("BC1","FourG","n100k","MVmono","MVmulti") & fullres$estalgo %in% c("1param","2param"),]
playres<-fullres[fullres$estalgo %in% c("1param","2param","CatModUp","DoseMod","EverMod"),]

playres$scen<-factor(playres$scen)
playres$estalgo<-factor(playres$estalgo)

percbias<-tapply(playres$diff3a*100,list(playres$estalgo,playres$scen),mean)
bias.mu<-tapply(playres$diff3b,list(playres$estalgo,playres$scen),mean)
bias.sd<-tapply(playres$diff3b,list(playres$estalgo,playres$scen),sd)
nfpercbias1<-tapply(playres$diff3a[playres$estalgo=="1param" & playres$excl!=1]*100,list(playres$scen[playres$estalgo=="1param" & playres$excl!=1]),mean)
nfpercbias.2param.rat<-tapply(playres$diff3a[playres$estalgo=="2param" & playres$excl!=1]*100,list(playres$scen[playres$estalgo=="2param" & playres$excl!=1]),mean)

percbias.opee<-tapply(playres$diff1a[playres$estalgo=="1param"]*100,list(playres$scen[playres$estalgo=="1param"]),mean)
bias.mu.opee<-tapply(playres$diff1b[playres$estalgo=="1param"],list(playres$scen[playres$estalgo=="1param"]),mean)
bias.sd.opee<-tapply(playres$diff1b[playres$estalgo=="1param"],list(playres$scen[playres$estalgo=="1param"]),sd)
percbias.opee2<-tapply(playres$diff2a[playres$estalgo=="1param"]*100,list(playres$scen[playres$estalgo=="1param"]),mean)
bias.mu.opee2<-tapply(playres$diff2b[playres$estalgo=="1param"],list(playres$scen[playres$estalgo=="1param"]),mean)
bias.sd.opee2<-tapply(playres$diff2b[playres$estalgo=="1param"],list(playres$scen[playres$estalgo=="1param"]),sd)

percbias.tpee1<-tapply(playres$diff1a[playres$estalgo=="2param"]*100,list(playres$scen[playres$estalgo=="2param"]),mean)
bias.mu.tpee1<-tapply(playres$diff1b[playres$estalgo=="2param"],list(playres$scen[playres$estalgo=="2param"]),mean)
bias.sd.tpee1<-tapply(playres$diff1b[playres$estalgo=="2param"],list(playres$scen[playres$estalgo=="2param"]),sd)
percbias.tpee2<-tapply(playres$diff2a[playres$estalgo=="2param"]*100,list(playres$scen[playres$estalgo=="2param"]),mean)
bias.mu.tpee2<-tapply(playres$diff2b[playres$estalgo=="2param"],list(playres$scen[playres$estalgo=="2param"]),mean)
bias.sd.tpee2<-tapply(playres$diff2b[playres$estalgo=="2param"],list(playres$scen[playres$estalgo=="2param"]),sd)

nfpercbias.opee<-tapply(playres$diff1a[playres$estalgo=="1param" & playres$excl!=1]*100,list(playres$scen[playres$estalgo=="1param" & playres$excl!=1]),mean)
nfbias.mu.opee<-tapply(playres$diff1b[playres$estalgo=="1param" & playres$excl!=1],list(playres$scen[playres$estalgo=="1param" & playres$excl!=1]),mean)
nfbias.sd.opee<-tapply(playres$diff1b[playres$estalgo=="1param" & playres$excl!=1],list(playres$scen[playres$estalgo=="1param" & playres$excl!=1]),sd)
nfpercbias.opee2<-tapply(playres$diff2a[playres$estalgo=="1param" & playres$excl!=1]*100,list(playres$scen[playres$estalgo=="1param" & playres$excl!=1]),mean)
nfbias.mu.opee2<-tapply(playres$diff2b[playres$estalgo=="1param" & playres$excl!=1],list(playres$scen[playres$estalgo=="1param" & playres$excl!=1]),mean)
nfbias.sd.opee2<-tapply(playres$diff2b[playres$estalgo=="1param" & playres$excl!=1],list(playres$scen[playres$estalgo=="1param" & playres$excl!=1]),sd)

nfpercbias.tpee1<-tapply(playres$diff1a[playres$estalgo=="2param" & playres$excl!=1]*100,list(playres$scen[playres$estalgo=="2param" & playres$excl!=1]),mean)
nfbias.mu.tpee1<-tapply(playres$diff1b[playres$estalgo=="2param" & playres$excl!=1],list(playres$scen[playres$estalgo=="2param" & playres$excl!=1]),mean)
nfbias.sd.tpee1<-tapply(playres$diff1b[playres$estalgo=="2param" & playres$excl!=1],list(playres$scen[playres$estalgo=="2param" & playres$excl!=1]),sd)
nfpercbias.tpee2<-tapply(playres$diff2a[playres$estalgo=="2param" & playres$excl!=1]*100,list(playres$scen[playres$estalgo=="2param" & playres$excl!=1]),mean)
nfbias.mu.tpee2<-tapply(playres$diff2b[playres$estalgo=="2param" & playres$excl!=1],list(playres$scen[playres$estalgo=="2param" & playres$excl!=1]),mean)
nfbias.sd.tpee2<-tapply(playres$diff2b[playres$estalgo=="2param" & playres$excl!=1],list(playres$scen[playres$estalgo=="2param" & playres$excl!=1]),sd)

rownames(percbias)<-c("percbias.1param.rat","percbias.2param.rat","percbias.CvsN.rat","percbias.Current.rat","percbias.Ever.rat")
rownames(bias.mu)<-c("bias.mu.1param.rat","bias.mu.2param.rat","bias.mu.CvsN.rat","bias.mu.Current.rat","bias.mu.Ever.rat")
rownames(bias.sd)<-c("bias.sd.1param.rat","bias.sd.2param.rat","bias.sd.CvsN.rat","bias.sd.Current.rat","bias.sd.Ever.rat")

percbias.all<-rbind(percbias,percbias.opee,nfpercbias.opee,percbias.opee2,nfpercbias.opee2,percbias.tpee1,nfpercbias.tpee1,percbias.tpee2,nfpercbias.tpee2,nfpercbias1,nfpercbias.2param.rat)
percbias.save<-percbias.all
top<-colnames(percbias.all)
side<-rownames(percbias.all)
percbias.all2<-lapply(1:length(percbias.all[1,]), function(q) sapply(1:length(percbias.all[,q]), function(c) fmtconvert(percbias.all[c,q],2)))
percbias.all<-do.call(cbind,percbias.all2)
colnames(percbias.all)<-top
rownames(percbias.all)<-side

percbias.1p<-percbias.all[1,]
percbias.2p<-percbias.all[2,]
percbias.cvn<-percbias.all[3,]
percbias.curr<-percbias.all[4,]
percbias.ever<-percbias.all[5,]
percbias2.opee<-percbias.all[6,]
nfpercbias2.opee<-percbias.all[7,]
percbias2.opee2<-percbias.all[8,] # only for decline in tpee sims
nfpercbias2.opee2<-percbias.all[9,] # only for decline in tpee sims
percbias2.tpee1<-percbias.all[10,]
percbias2.tpee2<-percbias.all[11,]
nfpercbias2.tpee1<-percbias.all[12,]
nfpercbias2.tpee2<-percbias.all[13,]
nfpercbias.1p<-percbias.all[14,]
nfpercbias.2p<-percbias.all[15,]

# rbind(bias.mu,bias.sd,bias.mu.opee,bias.sd.opee,bias.mu.opee2,bias.sd.opee2,bias.mu.tpee1,bias.sd.tpee1,bias.mu.tpee2,bias.sd.tpee2)
# rbind(nfbias.mu.opee,nfbias.sd.opee,nfbias.mu.opee2,nfbias.sd.opee2,nfbias.mu.tpee1,nfbias.sd.tpee1,nfbias.mu.tpee2,nfbias.sd.tpee2)

# Summaries of the Estimated Half-Life Parameter Using the OPEE Algo All Simulations #####
HalfEst<-do.call(rbind,tapply(fullres$Half.in[fullres$estalgo=="1param"],fullres$scen[fullres$estalgo=="1param"],summary))
top<-colnames(HalfEst)
side<-rownames(HalfEst)
HalfEst2<-lapply(1:length(HalfEst[1,]), function(q) sapply(1:length(HalfEst[,q]), function(c) fmtconvert(HalfEst[c,q],2)))
HalfEst<-do.call(cbind,HalfEst2)
colnames(HalfEst)<-top
rownames(HalfEst)<-side
OPEE.hf.mu<-HalfEst[,4]
OPEE.hf.med<-HalfEst[,3]
HalfEst<-cbind(HalfEst,Percent.Bias=percbias2.opee)
HalfEst2<-HalfEst[,c(3)]
HalfEst3<-HalfEst[,c(4,7)]
HalfEst4<-cbind(TrueHalf,HalfEst3,Median=HalfEst2)
HalfEst5<-HalfEst4[useorder,]
colnames(HalfEst5)
rm(HalfEst,HalfEst2,HalfEst3,HalfEst4,side,top)

# Summaries of the Estimated Half-Life Parameter Using the OPEE Algo - Restricted to Non-failed simulations #####
HalfEstb<-do.call(rbind,tapply(fullres$Half.in[fullres$estalgo=="1param" & fullres$excl!=1],fullres$scen[fullres$estalgo=="1param" & fullres$excl!=1],summary))
top<-colnames(HalfEstb)
side<-rownames(HalfEstb)
HalfEstb2<-lapply(1:length(HalfEstb[1,]), function(q) sapply(1:length(HalfEstb[,q]), function(c) fmtconvert(HalfEstb[c,q],2)))
HalfEstb<-do.call(cbind,HalfEstb2)
colnames(HalfEstb)<-top
rownames(HalfEstb)<-side
OPEE.hf.nfmu<-HalfEstb[,4]
OPEE.hf.nfmed<-HalfEstb[,3]
HalfEstb<-cbind(HalfEstb,Percent.Bias=nfpercbias2.opee)
HalfEst2b<-HalfEstb[,c(3)]
HalfEst3b<-HalfEstb[,c(4,7)]
HalfEst4b<-cbind(TrueHalf,failed=nopee,HalfEst3b,Median=HalfEst2b)
HalfEst5b<-HalfEst4b[useorder,-1]
colnames(HalfEst5b)<-c("\\# Failed","NF Mean","NF \\% Bias","NF Median")
rm(HalfEstb,HalfEstb2,HalfEst3b,HalfEst2b,HalfEst4b,side,top)

# Pull together OPEE Half-Life Results into one table for All and Non-Failed Sims #####
HalfEst6<-cbind(HalfEst5,HalfEst5b)

# Summaries of the Estimated Half-Life Incline Parameter Using the TPEE Algo #####
Half.in.Est<-do.call(rbind,tapply(fullres$Half.in[fullres$estalgo=="2param"],fullres$scen[fullres$estalgo=="2param"],summary))
top<-colnames(Half.in.Est)
side<-rownames(Half.in.Est)
Half.in.Est2<-lapply(1:length(Half.in.Est[1,]), function(q) sapply(1:length(Half.in.Est[,q]), function(c) fmtconvert(Half.in.Est[c,q],2)))
Half.in.Est<-do.call(cbind,Half.in.Est2)
colnames(Half.in.Est)<-top
rownames(Half.in.Est)<-side
TPEE.hf1.mu<-Half.in.Est[,4]
TPEE.hf1.med<-Half.in.Est[,3]
Half.in.Est<-cbind(Half.in.Est,Percent.Bias=percbias2.tpee1)
Half.in.Est2<-Half.in.Est[,3]
Half.in.Est3<-Half.in.Est[,c(4,7)]
Half.in.Est4<-cbind(TrueHalf,Half.in.Est3,Median=Half.in.Est2)
TPEE.EstHF<-Half.in.Est4[useorder,]
colnames(TPEE.EstHF)<-c("TrueHalf","Incline.mu","Incline \\% Bias","Incline.med")
rm(Half.in.Est,Half.in.Est2,Half.in.Est3,side,top)

# Summaries of the Estimated Half-Life Decline Parameter Using the TPEE Algo #####
Half.out.Est<-do.call(rbind,tapply(fullres$Half.out[fullres$estalgo=="2param"],fullres$scen[fullres$estalgo=="2param"],summary))
top<-colnames(Half.out.Est)
side<-rownames(Half.out.Est)
Half.out.Est2<-lapply(1:length(Half.out.Est[1,]), function(q) sapply(1:length(Half.out.Est[,q]), function(c) fmtconvert(Half.out.Est[c,q],2)))
Half.out.Est<-do.call(cbind,Half.out.Est2)
colnames(Half.out.Est)<-top
rownames(Half.out.Est)<-side
TPEE.hf2.mu<-Half.out.Est[,4]
TPEE.hf2.med<-Half.out.Est[,3]
Half.out.Est<-cbind(Half.out.Est,Percent.Bias=percbias2.tpee2)
Half.out.Est2<-Half.out.Est[,3]
Half.out.Est3<-Half.out.Est[,c(4,7)]
Half.out.Est4<-cbind(Half.out.Est3,Median=Half.out.Est2)
TPEE.EstHF2<-Half.out.Est4[useorder,]
colnames(TPEE.EstHF2)<-c("Decline.mu","Decline \\% Bias","Decline.med")
TPEE.EstHF<-cbind(TPEE.EstHF,TPEE.EstHF2)
rm(Half.out.Est,Half.out.Est2,Half.out.Est3,side,top)

# Summaries of the Estimated Half-Life Incline Parameter Using the TPEE Algo Restricted to Non-failed Sims ######
Half.in.Estb<-do.call(rbind,tapply(fullres$Half.in[fullres$estalgo=="2param" & fullres$excl!=1],fullres$scen[fullres$estalgo=="2param" & fullres$excl!=1],summary))
top<-colnames(Half.in.Estb)
side<-rownames(Half.in.Estb)
Half.in.Estb2<-lapply(1:length(Half.in.Estb[1,]), function(q) sapply(1:length(Half.in.Estb[,q]), function(c) fmtconvert(Half.in.Estb[c,q],2)))
Half.in.Estb<-do.call(cbind,Half.in.Estb2)
colnames(Half.in.Estb)<-top
rownames(Half.in.Estb)<-side
TPEE.hf1.nfmu<-Half.in.Estb[,4]
TPEE.hf1.nfmed<-Half.in.Estb[,3]
Half.in.Estb<-cbind(Half.in.Estb,Percent.Bias=nfpercbias2.tpee1)
Half.in.Est2b<-Half.in.Estb[,3]
Half.in.Est3b<-Half.in.Estb[,c(4,7)]
Half.in.Est4b<-cbind(TrueHalf,failed=ntpee,Half.in.Est3b,Median=Half.in.Est2b)
TPEE.EstHFb<-Half.in.Est4b[useorder,]
colnames(TPEE.EstHFb)<-c("TrueHalf","N.failed","NF Incline.mu","NF Incline \\% Bias","NF Incline.med")
rm(Half.in.Estb,Half.in.Estb2,Half.in.Est2b,Half.in.Est3b,side,top)

# Summaries of the Estimated Half-Life Decline Parameter Using the TPEE Algo Restricted to Non-failed Sims #####
Half.out.Estb<-do.call(rbind,tapply(fullres$Half.out[fullres$estalgo=="2param" & fullres$excl!=1],fullres$scen[fullres$estalgo=="2param" & fullres$excl!=1],summary))
top<-colnames(Half.out.Estb)
side<-rownames(Half.out.Estb)
Half.out.Estb2<-lapply(1:length(Half.out.Estb[1,]), function(q) sapply(1:length(Half.out.Estb[,q]), function(c) fmtconvert(Half.out.Estb[c,q],2)))
Half.out.Estb<-do.call(cbind,Half.out.Estb2)
colnames(Half.out.Estb)<-top
rownames(Half.out.Estb)<-side
TPEE.hf2.nfmu<-Half.out.Estb[,4]
TPEE.hf2.nfmed<-Half.out.Estb[,3]
Half.out.Estb<-cbind(Half.out.Estb,Percent.Bias=nfpercbias2.tpee2)
Half.out.Est2b<-Half.out.Estb[,3]
Half.out.Est3b<-Half.out.Estb[,c(4,7)]
Half.out.Est4b<-cbind(Half.out.Est3b,Median=Half.out.Est2b)
TPEE.EstHF2b<-Half.out.Est4b[useorder,]
colnames(TPEE.EstHF2b)<-c("NF Decline.mu","NF Decline \\% Bias","NF Decline.med")
TPEE.EstHFb<-cbind(TPEE.EstHFb,TPEE.EstHF2b)
rm(Half.out.Estb2,Half.out.Est2b,Half.out.Est3b,Half.out.Estb,side,top)

TPEE.EstHFb2<-TPEE.EstHFb[,c(2:4,6:7)]
TPEE.EstHF2<-TPEE.EstHF[,c(1:3,5:6)]
TPEE.tab2<-cbind(TPEE.EstHF,TPEE.EstHFb2)

# Estimated Risk Ratios by EE Algorithm and Standard Metric types ####

AllRat<-tapply(fullres$Ratio,list(fullres$scen,fullres$estalgo),mean)
AllRat<-round(AllRat[,!(colnames(AllRat) %in% c("1paramBin","2paramBin","FixHalf:1","FixHalf:10","FixHalf:100","FixHalf:1000"))],4)
top<-colnames(AllRat)
side<-rownames(AllRat)
AllRat2<-lapply(1:length(AllRat[1,]), function(q) sapply(1:length(AllRat[,q]), function(c) fmtconvert(AllRat[c,q],2)))
AllRat<-do.call(cbind,AllRat2)
colnames(AllRat)<-c("OPEE.HR.mu","TPEE.HR.mu","PvsN.HR.mu","CvsN.HR.mu","Curr.HR.mu","Ever.HR.mu","trueEE.HR.mu")
rownames(AllRat)<-side
MedOPEE<-round(tapply(fullres$Ratio[fullres$estalgo=="1param"],fullres$scen[fullres$estalgo=="1param"],median),4)
MedTPEE<-round(tapply(fullres$Ratio[fullres$estalgo=="2param"],fullres$scen[fullres$estalgo=="2param"],median),4)
MedOPEE<-sapply(1:length(MedOPEE), function(q) fmtconvert(MedOPEE[q],2))
MedTPEE<-sapply(1:length(MedTPEE), function(q) fmtconvert(MedTPEE[q],2))

MedRat<-tapply(fullres$Ratio,list(fullres$scen,fullres$estalgo),median)
MedRat<-round(MedRat[,!(colnames(MedRat) %in% c("1paramBin","2paramBin","FixHalf:1","FixHalf:10","FixHalf:100","FixHalf:1000"))],4)
top<-colnames(MedRat)
side<-rownames(MedRat)
MedRat2<-lapply(1:length(MedRat[1,]), function(q) sapply(1:length(MedRat[,q]), function(c) fmtconvert(MedRat[c,q],2)))
MedRat<-do.call(cbind,MedRat2)
colnames(MedRat)<-c("OPEE.HR.med","TPEE.HR.med","PvsN.HR.med","CvsN.HR.med","Curr.HR.med","Ever.HR.med","trueEE.HR.med")
rownames(MedRat)<-side

RatEst<-cbind(InputRatio,AllRat,MedOPEE,MedTPEE,CvsN.pbias=percbias.cvn,Curr.pbias=percbias.curr,Ever.pbias=percbias.ever,OPEE.pbias=percbias.1p,TPEE.pbias=percbias.2p)
colnames(RatEst)
RatEst<-RatEst[,c(1:2,14,9,3,15,10,4:5,11,6,12,7,13,8)]
colnames(RatEst)
RatEst2<-RatEst[,c(1:7)]
RatEst1<-RatEst[,c(1,8:15)]
colnames(RatEst1)<-c("Input","PvsN.mu","CvsN.mu","CvsN \\% Bias","Current.mu","Current \\% Bias","Ever.mu","Ever \\% Bias","Truth.mu")
colnames(RatEst2)<-c("Input","OPEE.rat.mu","OPEE.rat \\% Bias","OPEE.rat.med","TPEE.rat.mu","TPEE.rat \\% Bias","TPEE.rat.med")
RatEst1<-RatEst1[useorder,]
RatEst2<-RatEst2[useorder,]
rm(RatEst,AllRat2,MedOPEE,MedTPEE,side,top)

# Estimated Risk Ratios by EE Algorithm and Standard Metric types - Restricted to Non-Failed Simulations ######
AllRatb<-tapply(fullres$Ratio[fullres$excl!=1],list(fullres$scen[fullres$excl!=1],fullres$estalgo[fullres$excl!=1]),mean)
AllRatb<-round(AllRatb[,!(colnames(AllRatb) %in% c("1paramBin","2paramBin","FixHalf:1","FixHalf:10","FixHalf:100","FixHalf:1000"))],4)
top<-colnames(AllRatb)
side<-rownames(AllRatb)
AllRat2b<-lapply(1:length(AllRatb[1,]), function(q) sapply(1:length(AllRatb[,q]), function(c) fmtconvert(AllRatb[c,q],2)))
AllRatb<-do.call(cbind,AllRat2b)
colnames(AllRatb)<-c("OPEE.HR.nfmu","TPEE.HR.nfmu","PvsN.HR.nfmu","CvsN.HR.nfmu","Curr.HR.nfmu","Ever.HR.nfmu","trueEE.HR.nfmu")
rownames(AllRatb)<-side
AllRatbnew<-AllRatb[,c(1,2)]
MedOPEEb<-round(tapply(fullres$Ratio[fullres$estalgo=="1param" & fullres$excl!=1],fullres$scen[fullres$estalgo=="1param" & fullres$excl!=1],median),4)
MedOPEEb<-sapply(1:length(MedOPEEb), function(q) fmtconvert(MedOPEEb[q],2))
MedTPEEb<-round(tapply(fullres$Ratio[fullres$estalgo=="2param" & fullres$excl!=1],fullres$scen[fullres$estalgo=="2param" & fullres$excl!=1],median),4)
MedTPEEb<-sapply(1:length(MedTPEEb), function(q) fmtconvert(MedTPEEb[q],2))

MedRatb<-tapply(fullres$Ratio[fullres$excl!=1],list(fullres$scen[fullres$excl!=1],fullres$estalgo[fullres$excl!=1]),median)
MedRatb<-round(MedRatb[,!(colnames(MedRatb) %in% c("1paramBin","2paramBin","FixHalf:1","FixHalf:10","FixHalf:100","FixHalf:1000"))],4)
top<-colnames(MedRatb)
side<-rownames(MedRatb)
MedRatb2<-lapply(1:length(MedRatb[1,]), function(q) sapply(1:length(MedRatb[,q]), function(c) fmtconvert(MedRatb[c,q],2)))
MedRatb<-do.call(cbind,MedRatb2)
colnames(MedRatb)<-c("OPEE.HR.nfmed","TPEE.HR.nfmed","PvsN.HR.nfmed","CvsN.HR.nfmed","Curr.HR.nfmed","Ever.HR.nfmed","trueEE.HR.nfmed")
rownames(MedRatb)<-side
RatEstb<-cbind(InputRatio,AllRatb,MedOPEEb,MedTPEEb,Fail.OPEE=nopee,Fail.TPEE=ntpee,OPEE.pbias=percbias.1p,TPEE.pbias=percbias.2p)
colnames(RatEstb)
RatEstb<-RatEstb[,c(1,11,2,13,9,12,3,14,10,4:8)]
RatEstb2<-RatEstb[,c(1:9)]
# RatEstb1<-RatEstb[,c(1,6:10)]
# colnames(RatEstb1)<-c("Input","PvsN.mu","CvsN.mu","Current.mu","Ever.mu","Truth.mu")
colnames(RatEstb2)
colnames(RatEstb2)<-c("Input","Failed.OPEE","NF.OPEE.rat.mu","NF.OPEE.rat \\% Bias","NF.OPEE.rat.med","Failed.TPEE","NF.TPEE.rat.mu","NF.TPEE.rat \\% Bias","NF.TPEE.rat.med")
RatEstb2<-RatEstb2[useorder,]
rm(AllRatb,RatEstb,AllRat2b,MedOPEEb,MedTPEEb,side,top)


# OUTPUT: Risk Ratio Estimates from EE Models (All and NF) into sideways table ####

RatEst3<-data.frame(RatEst2,RatEstb2[,-c(1)])
RatEst3<-RatEst3[,c(1:3,8:10,5:6,12:14)]
print(xtable(RatEst3,label="tab:SimsRatioEEside",caption=c("Comparing Mean and Median Estimates of the Risk Ratio across scenarios and Effective Exposure Algorithms. Based on 1,000 simulated samples for each scenario. (tab:SimsRatioEEside)","Risk Ratio Estimates from Effective Exposure Algorithms Across All Simulations"),type="latex"),file="C:/Users/gerlovin/Dropbox/BU Grad/Thesis/SimulationResults/SimsRatioEEside_02AUG2018.tex",caption.placement="top",floating=TRUE,floating.environment="sidewaystable")
# print(xtable(RatEst3,label="tab:SimsRatioEEside",caption=c("Comparing Mean and Median Estimates of the Risk Ratio across scenarios and Effective Exposure Algorithms. Based on 1,000 simulated samples for each scenario. (tab:SimsRatioEEside)","Risk Ratio Estimates from Effective Exposure Algorithms Across All Simulations"),type="latex"),file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsRatioEEside.tex",caption.placement="top",floating=TRUE,floating.environment="sidewaystable")

# OUTPUT: Risk Ratio Estimates from Standard Models ####

print(xtable(RatEst1,label="tab:SimsRatioStandard",caption=c("Comparing Mean and Median Estimates of the Risk Ratio across scenarios and standard metrics of exposure. Based on 1,000 simulated samples for each scenario. (tab:SimsRatioStandard)","Risk Ratio Estimates for Traditional Metrics Across All Simulations and Scenarios"),type="latex"),file="C:/Users/gerlovin/Dropbox/BU Grad/Thesis/SimulationResults/SimsRatioStandard_02AUG2018.tex",caption.placement="top")
# print(xtable(RatEst1,label="tab:SimsRatioStandard",caption=c("Comparing Mean and Median Estimates of the Risk Ratio across scenarios and standard metrics of exposure. Based on 1,000 simulated samples for each scenario. (tab:SimsRatioStandard)","Risk Ratio Estimates for Traditional Metrics Across All Simulations and Scenarios"),type="latex"),file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsRatioStandard.tex",caption.placement="top")

# # OUTPUT: Risk Ratio Estimates from EE Models #####
# 
# print(xtable(RatEst2,label="tab:SimsRatioEE",caption=c("Comparing Mean and Median Estimates of the Risk Ratio across scenarios and Effective Exposure Algorithms. Based on 1,000 simulated samples for each scenario. (file=tab:SimsRatioEE)","Risk Ratio Estimates from Effective Exposure Algorithms Across All Simulations"),type="latex"),file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsRatioEE.tex",caption.placement="top")

# # OUTPUT: Risk Ratio Estimates Standard Models - Restricted to non-failed (not needed since exclusions are algo-specific) #####
# print(xtable(RatEstb1,label="tab:SimsRatioStandard2",caption=c("SimsRatioStandard","Comparing Mean and Median Estimates of the Risk Ratio across scenarios and standard metrics of exposure. Based on 1,000 simulated samples for each scenario."),type="latex"),file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsRatioStandard2.tex")

# # OUTPUT: Risk Ratio Estimates EE Models - Restricted to non-failed #####
# 
# print(xtable(RatEstb2,label="tab:SimsRatioEE2",caption=c("Comparing Mean and Median Estimates of the Risk Ratio across scenarios and Effective Exposure Algorithms. Based on Non-failed Algorithms from the 1,000 simulated samples for each scenario. (file=tab:SimsRatioEE2)","Risk Ratio Estimates from Non-Failed Effective Exposure Algorithms"),type="latex"),file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsRatioEE2.tex",caption.placement="top",math.style.exponents=TRUE)


# # OUTPUT: Summaries of Est Half-Life OPEE  #####
# 
# print(xtable(HalfEst4,label="tab:SimsHfopee",type="latex",caption=c("Summaries of Estimated Half-Life Using OPEE Algorithm Across Scenarios (file=tab:SimsHfopee)"," Half-Life Estimates from OPEE for All Simulations")),file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsHfopee.tex",caption.placement="top")
# 
# # OUTPUT: Summaries of Est Half-Life OPEE Restricted to Non-Failed Sims #####
# 
# print(xtable(HalfEst4b,label="tab:SimsHfopee2",type="latex",caption=c("Summaries of Estimated Half-Life Using OPEE Algorithm Across Scenarios, Restricted To Non-Failed OPEE Algos (file=tab:SimsHfopee2)","Non-Failed Half-Life Estimates from OPEE")),file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsHfopee2.tex",caption.placement="top")

# OUTPUT: Summaries of Est Half OPEE Compare All and NF Sims #####

print(xtable(HalfEst6,label="tab:SimsHalfOPEE",type="latex",caption=c("Summaries of Estimated Half-Life Parameter Using OPEE Algorithm Across Scenarios (tab:SimsHalfOPEE)","Half-Life Estimates from OPEE for All Simulations")),file="C:/Users/gerlovin/Dropbox/BU Grad/Thesis/SimulationResults/SimsHalfOPEE_02AUG2018.tex",caption.placement="top",math.style.exponents=TRUE)
# print(xtable(HalfEst6,label="tab:SimsHalfOPEE",type="latex",caption=c("Summaries of Estimated Half-Life Parameter Using OPEE Algorithm Across Scenarios (tab:SimsHalfOPEE)","Half-Life Estimates from OPEE for All Simulations")),file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsHalfOPEE.tex",caption.placement="top",math.style.exponents=TRUE)

# # OUTPUT: Summaries of Est Half-In TPEE  #####
#
# print(xtable(Half.in.Est4,label="tab:SimsH1tpee",type="latex",caption=c("Summaries of Estimated Incline Half-Life Using TPEE Algorithm Across Scenarios (file=tab:SimsH1tpee)","Incline Estimates from TPEE for All Simulations")),file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsH1tpee.tex",caption.placement="top")
#
# # OUTPUT: Summaries of Est Half-Out TPEE  #####
#
# print(xtable(Half.out.Est4,label="tab:SimsH2tpee",type="latex",caption=c("Summaries of Estimated Decline Half-Life Using TPEE Algorithm Across Scenarios (file=tab:SimsH2tpee)","Decline Estimates from TPEE for All Simulations")),file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsH2tpee.tex",caption.placement="top")
#
#
# OUTPUT: Summaries of Est Half-In and Half-Out TPEE For All Sims #####

print(xtable(TPEE.tab2,label="tab:SimsHalfTPEE",type="latex",caption=c("Summaries of Estimated Incline and Decline Half-Lives Using TPEE Algorithm Across Scenarios (tab:SimsHalfTPEE)","Incline and Decline Estimates from TPEE for All Simulations")),file="C:/Users/gerlovin/Dropbox/BU Grad/Thesis/SimulationResults/SimsHalfTPEE_02AUG2018.tex",caption.placement="top",math.style.exponents=TRUE,floating=TRUE,floating.environment="sidewaystable")
# print(xtable(TPEE.tab2,label="tab:SimsHalfTPEE",type="latex",caption=c("Summaries of Estimated Incline and Decline Half-Lives Using TPEE Algorithm Across Scenarios (tab:SimsHalfTPEE)","Incline and Decline Estimates from TPEE for All Simulations")),file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsHalfTPEE.tex",caption.placement="top",math.style.exponents=TRUE,floating=TRUE,floating.environment="sidewaystable")

# # OUTPUT: Summaries of Est Half-In TPEE Restricted to Non-Failed Sims #####
#
# print(xtable(Half.in.Est4b,label="tab:SimsH1tpee2",type="latex",caption=c("Summaries of Estimated Incline Half-Life Using TPEE Algorithm Across Scenarios, Restricted to Non-Failed TPEE Algos (file=tab:SimsH1tpee2)","Non-Failed Incline Estimates from TPEE")),file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsH1tpee2.tex",caption.placement="top")
#
# # OUTPUT: Summaries of Est Half-Out TPEE Restricted to Non-Failed Sims #####
#
# print(xtable(Half.out.Est4b,label="tab:SimsH2tpee2",type="latex",caption=c("Summaries of Estimated Decline Half-Life Using TPEE Algorithm Across Scenarios, Restricted to Non-Failed TPEE Algos (file=tab:SimsH2tpee2)","Non-Failed Decline Estimates from TPEE")),file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsH2tpee2.tex",caption.placement="top")
#
# # OUTPUT: Summaries of Est Half-In and Half-Out TPEE Restricted to Non-Failed Sims #####
# 
# print(xtable(TPEE.EstHFb,label="tab:SimsHalfTPEE2",type="latex",caption=c("Summaries of Estimated Incline and Decline Half-Lives Using TPEE Algorithm Across Scenarios, Restricted to Non-Failed TPEE Algos (tab:SimsHalfTPEE2)","Incline and Decline Estimates from TPEE for Non-Failed Simulations")),file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsHalfTPEE2.tex",caption.placement="top",math.style.exponents=TRUE)
# 
##### TIMING COMPARISONS #####
tapply(fullres$fit.time,list(fullres$scen,fullres$estalgo),mean)
tapply(fullres$sim.time[fullres$estalgo=="trueEE"],list(fullres$scen[fullres$estalgo=="trueEE"]),mean,na.rm=T)

## Coverage Probabilities ################

## - Ratio Across 1000 sims ####
rat.cp<-100*round(tapply(fullres$CP.rat,list(fullres$scen,fullres$estalgo),mean),3)
rat1.cp<-100*round(tapply(fullres$CP.rat[fullres$estalgo=="1param"],fullres$scen[fullres$estalgo=="1param"],mean),3)
nof1.rat1.cp<-100*round(tapply(fullres$CP.rat[fullres$estalgo=="1param" & fullres$excl!=1],fullres$scen[fullres$estalgo=="1param" & fullres$excl!=1],mean),3)
rat2.cp<-100*round(tapply(fullres$CP.rat[fullres$estalgo=="2param"],fullres$scen[fullres$estalgo=="2param"],mean),3)
nof2.rat2.cp<-100*round(tapply(fullres$CP.rat[fullres$estalgo=="2param" & fullres$excl!=1],fullres$scen[fullres$estalgo=="2param" & fullres$excl!=1],mean),3)

## - Incline OPEE Across 1000 sims vs. Non-failed ####
in1.cp<-100*round(tapply(fullres$CP.inh[fullres$estalgo=="1param"],fullres$scen[fullres$estalgo=="1param"],mean),3)
nof1.in1.cp<-100*round(tapply(fullres$CP.inh[fullres$estalgo=="1param" & fullres$excl!=1],fullres$scen[fullres$estalgo=="1param" & fullres$excl!=1],mean),3)

## - Decline OPEE Across 1000 sims vs. Non-failed ####
out1.cp<-100*round(tapply(fullres$CP.outh[fullres$estalgo=="1param"],fullres$scen[fullres$estalgo=="1param"],mean),3)
nof1.out1.cp<-100*round(tapply(fullres$CP.outh[fullres$estalgo=="1param" & fullres$excl!=1],fullres$scen[fullres$estalgo=="1param" & fullres$excl!=1],mean),3)

## FINALIZE COVERAGE PROBABILITY TABLES - OPEE ###########

OPEE.CPtab<-cbind(in1.cp,out1.cp,rat1.cp,nopee,nof1.in1.cp,nof1.out1.cp,nof1.rat1.cp)
colnames(OPEE.CPtab)<-c("Incline","Decline","Risk Ratio","\\# Failed","NF Incline","NF Decline","NF Risk Ratio")
OPEE.CPtab<-OPEE.CPtab[useorder,]

## OUTPUT COVERAGE PROBABILITY TABLES - OPEE ###########

print(xtable(OPEE.CPtab,label="tab:SimsCovOPEE",caption=c("Coverage Probabilities of the Incline, Decline, and Risk Ratio by Scenario. Amongst full set of 1,000 simulations and Non-failed Algorithm Estimation Procedures (tab:SimsCovOPEE)","OPEE Coverage Probabilities Across Scenarios"),type="latex"),file="C:/Users/gerlovin/Dropbox/BU Grad/Thesis/SimulationResults/SimsCovOPEE_02AUG2018.tex",caption.placement="top")
# print(xtable(OPEE.CPtab,label="tab:SimsCovOPEE",caption=c("Coverage Probabilities of the Incline, Decline, and Risk Ratio by Scenario. Amongst full set of 1,000 simulations and Non-failed Algorithm Estimation Procedures (tab:SimsCovOPEE)","OPEE Coverage Probabilities Across Scenarios"),type="latex"),file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsCovOPEE.tex",caption.placement="top")

## - Incline TPEE Across 1000 sims vs. Non-failed ####
in2.cp<-100*round(tapply(fullres$CP.inh[fullres$estalgo=="2param"],fullres$scen[fullres$estalgo=="2param"],mean),3)
nof2.in2.cp<-100*round(tapply(fullres$CP.inh[fullres$estalgo=="2param" & fullres$excl!=1],fullres$scen[fullres$estalgo=="2param" & fullres$excl!=1],mean),3)

## - Decline TPEE Across 1000 sims vs. Non-failed ####
out2.cp<-100*round(tapply(fullres$CP.outh[fullres$estalgo=="2param"],fullres$scen[fullres$estalgo=="2param"],mean),3)
nof2.out2.cp<-100*round(tapply(fullres$CP.outh[fullres$estalgo=="2param" & fullres$excl!=1],fullres$scen[fullres$estalgo=="2param" & fullres$excl!=1],mean),3)


## FINALIZE COVERAGE PROBABILITY TABLES - TPEE ###########

TPEE.CPtab<-cbind(in2.cp,out2.cp,rat2.cp,ntpee,nof2.in2.cp,nof2.out2.cp,nof2.rat2.cp)
colnames(TPEE.CPtab)<-c("Incline","Decline","Risk Ratio","\\# Failed","NF Incline","NF Decline","NF Risk Ratio")
TPEE.CPtab<-TPEE.CPtab[useorder,]

## OUTPUT COVERAGE PROBABILITY TABLES - TPEE ###########
print(xtable(TPEE.CPtab,label="tab:SimsCovTPEE",caption=c("Coverage Probabilities of the Incline, Decline, and Risk Ratio by Scenario. Amongst full set of 1,000 simulations and Non-failed Algorithm Estimation Procedures (tab:SimsCovTPEE)","TPEE Coverage Probabilities Across Scenarios"),type="latex"),file="C:/Users/gerlovin/Dropbox/BU Grad/Thesis/SimulationResults/SimsCovTPEE_02AUG2018.tex",caption.placement="top")
# print(xtable(TPEE.CPtab,label="tab:SimsCovTPEE",caption=c("Coverage Probabilities of the Incline, Decline, and Risk Ratio by Scenario. Amongst full set of 1,000 simulations and Non-failed Algorithm Estimation Procedures (tab:SimsCovTPEE)","TPEE Coverage Probabilities Across Scenarios"),type="latex"),file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsCovTPEE.tex",caption.placement="top")

## MINIMUM AIC FOR EXPOSURE METRICS ESTIMATED ####################

# ## - Amongst All procedures (Fixed - Only use for the Null OR scenario) #####################
# 
# splits3<-split.data.frame(fullres,list(fullres$scen))
# scen.order<-names(splits3)
# 
# splits4<-lapply(1:length(scen.order), function(x) split.data.frame(splits3[[x]],splits3[[x]]$sim))
# 
# minAIC<-lapply(1:length(scen.order), function(x) sapply(1:length(names(splits4[[x]])), function(q) splits4[[x]][[q]][which.min(splits4[[x]][[q]][,c("AIC")]),c("estalgo")]))
# AIC.tab<-lapply(1:length(scen.order), function(a) table(factor(minAIC[[a]],levels=c("1param","2param","CatModDown","DoseMod","EverMod","FixHalf:1","FixHalf:10","FixHalf:100","FixHalf:1000","trueEE"))))
# AIC.tab<-as.data.frame(do.call(rbind,AIC.tab),row.names=scen.order)
# AIC.tab



## - Performance of truth vs. 1param and 2param ###########################

splits3b<-split.data.frame(fullres[fullres$estalgo %in% c("1param","2param","trueEE"),],list(fullres$scen[fullres$estalgo %in% c("1param","2param","trueEE")]))
scen.order<-names(splits3b)

splits4b<-lapply(1:length(scen.order), function(x) split.data.frame(splits3b[[x]],splits3b[[x]]$sim))

minAIC2<-lapply(1:length(scen.order), function(x) sapply(1:length(names(splits4b[[x]])), function(q) splits4b[[x]][[q]][which.min(splits4b[[x]][[q]][,c("AIC")]),c("estalgo")]))
AIC.tab2<-lapply(1:length(scen.order), function(a) table(factor(minAIC2[[a]],levels=c("1param","2param","trueEE"))))
AIC.tab2<-as.data.frame(do.call(rbind,AIC.tab2),row.names=scen.order)
AIC.tab2

### - Amongst All 1,000 sims: 1param, 2param, CatMod, DoseMod, EverMod ##################

splits3c<-split.data.frame(fullres[fullres$estalgo %in% c("1param","2param","CatModDown","DoseMod","EverMod"),],list(fullres$scen[fullres$estalgo %in% c("1param","2param","CatModDown","DoseMod","EverMod")]))
scen.order<-names(splits3c)

splits4c<-lapply(1:length(scen.order), function(x) split.data.frame(splits3c[[x]],splits3c[[x]]$sim))

minAIC3<-lapply(1:length(scen.order), function(x) sapply(1:length(names(splits4c[[x]])), function(q) splits4c[[x]][[q]][which.min(splits4c[[x]][[q]][,c("AIC")]),c("estalgo")]))
AIC.tab3<-lapply(1:length(scen.order), function(a) table(factor(minAIC3[[a]],levels=c("1param","2param","CatModDown"))))
AIC.tab3<-as.data.frame(do.call(rbind,AIC.tab3),row.names=scen.order)
AIC.tab3<-AIC.tab3[useorder,]

# OUTPUT - Min AIC For All Sims #####
# print(xtable(AIC.tab3,caption=c("Frequency of Minimum AIC across 1,000 Simulations per Scenario by Estimation Method (tab:SimsMinAIC)","MinAIC Selection Across Scenarios and Estimation Procedures"),label=c("tab:SimsMinAIC"),type="latex"), file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsMinAIC.tex",caption.placement="top")

### - Amongst non-failed: 1param, 2param, CatMod, DoseMod, EverMod ##################

fullres.aic2<-fullres[fullres$estalgo %in% c("1param","2param","CatModDown","DoseMod","EverMod") & fullres$anyex!=1,]
splits3d<-split.data.frame(fullres.aic2,list(fullres.aic2$scen))
scen.order<-names(splits3d)
splits4d<-lapply(1:length(scen.order), function(x) split.data.frame(splits3d[[x]],splits3d[[x]]$sim))

minAIC4<-lapply(1:length(scen.order), function(x) sapply(1:length(names(splits4d[[x]])), function(q) splits4d[[x]][[q]][which.min(splits4d[[x]][[q]][,c("AIC")]),c("estalgo")]))
nslim<-1000-sapply(1:length(scen.order), function(x) length(names(splits4d[[x]])))
AIC.tab4<-lapply(1:length(scen.order), function(a) table(factor(minAIC4[[a]],levels=c("1param","2param","CatModDown"))))
AIC.tab4<-as.data.frame(cbind(fail=nslim,do.call(rbind,AIC.tab4)),row.names=scen.order)
AIC.tab4<-AIC.tab4[useorder,]

newAIC<-cbind(AIC.tab3,AIC.tab4)
top<-colnames(newAIC)
side<-rownames(newAIC)
newAIC2<-lapply(1:length(newAIC[1,]), function(q) sapply(1:length(newAIC[,q]), function(c) fmtconvert(newAIC[c,q],0)))
newAIC<-do.call(cbind,newAIC2)
colnames(newAIC)<-top
rownames(newAIC)<-side


# # OUTPUT - Min AIC for Non-Failed Simulations #####
# print(xtable(AIC.tab4,caption=c("Frequency of Minimum AIC across Non-Failed Simulations per Scenario by Estimation Method (tab:SimsMinAIC2)","MinAIC Selection Across Scenarios and Estimation Procedures"),label=c("tab:SimsMinAIC2"),type="latex"), file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsMinAIC2.tex",caption.placement="top")

# OUTPUT - Min AIC FINAL #####
print(xtable(newAIC,caption=c("Frequency of Minimum AIC across Simulations per Scenario by Estimation Method (tab:SimsMinAIC)","MinAIC Selection Across Scenarios and Estimation Procedures"),label=c("tab:SimsMinAIC"),type="latex"), file="C:/Users/gerlovin/Dropbox/BU Grad/Thesis/SimulationResults/SimsMinAIC_02AUG2018.tex",caption.placement="top")
# print(xtable(newAIC,caption=c("Frequency of Minimum AIC across Simulations per Scenario by Estimation Method (tab:SimsMinAIC)","MinAIC Selection Across Scenarios and Estimation Procedures"),label=c("tab:SimsMinAIC"),type="latex"), file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsMinAIC.tex",caption.placement="top")

## OLD:   HISTOGRAM OF TRUE EE MODEL RISK RATIO FOR STEADY STATE ################
# 
# # tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/BC1_trueEE_ratio.tex")
# hist(fullres$Ratio[fullres$estalgo=="trueEE" & fullres$scen=="BC1"],xlab="Estimated Hazard Ratio for Risk at Steady State",main="Risk Ratio for Truth Across 1,000 Simulations \n Basecase Scenario",breaks=15,xlim=c(1.3,1.7))
# # dev.off()
# 
# # hist(fullres$Ratio[fullres$estalgo=="trueEE" & fullres$scen=="FourG"],xlab="Estimated Hazard Ratio for Risk at Steady State",main="Risk Ratio for Truth Across 1,000 Simulations \n Four Profiles Scenario",breaks=15,xlim=c(1.3,1.7))
# # 
# # hist(fullres$Ratio[fullres$estalgo=="trueEE" & fullres$scen=="n10k"],xlab="Estimated Hazard Ratio for Risk at Steady State",main="Risk Ratio for Truth Across 1,000 Simulations \n N=10,000 Scenario",breaks=15,xlim=c(1.1,1.9))
# # 
# # hist(fullres$Ratio[fullres$estalgo=="trueEE" & fullres$scen=="n100k"],xlab="Estimated Hazard Ratio for Risk at Steady State",main="Risk Ratio for Truth Across 1,000 Simulations \n N=100,000 Scenario",breaks=15,xlim=c(1.3,1.7))
# # 
# # hist(fullres$Ratio[fullres$estalgo=="trueEE" & fullres$scen=="half1"],xlab="Estimated Hazard Ratio for Risk at Steady State",main="Risk Ratio for Truth Across 1,000 Simulations \n Half-Life=1 day Scenario",breaks=15,xlim=c(1.3,1.7))

## HISTOGRAM to compare TrueEE HR estimates by 3 vs 4 group scenarios ################
df<-fullres[fullres$estalgo=="trueEE" & fullres$scen %in% c("BC1","FourG"),c("Ratio","scen")]
rownames(df)<-NULL
colnames(df)[2]<-"Groups"
df$Groups<-as.character(df$Groups)
df$Groups[df$Groups=="BC1"]<-c("BC1 (3-Group)")
df$Groups[df$Groups=="FourG"]<-c("FourG (4-Group)")
ggplot(df) + geom_histogram(aes(x=Ratio, fill=Groups),colour="grey30",alpha=0.5,bins=25,position="identity") + labs(title="Histograms of Steady State Risk \nFor Base Case Scenarios",x="Hazard Ratio",y="Frequency")

df<-fullres[fullres$estalgo=="trueEE" & fullres$scen %in% c("NoUp","FourG"),c("Ratio","scen")]
rownames(df)<-NULL
colnames(df)[2]<-"Groups"
df$Groups<-as.character(df$Groups)
df$Groups[df$Groups=="NoUp"]<-c("NoUp (3-Group)")
df$Groups[df$Groups=="FourG"]<-c("FourG (4-Group)")
ggplot(df) + geom_histogram(aes(x=Ratio, fill=Groups),colour="grey30",alpha=0.5,bins=25,position="identity") + labs(title="Histograms of Steady State Risk \nFor Base Case Scenarios",x="Hazard Ratio",y="Frequency")

df<-fullres[fullres$estalgo=="trueEE" & fullres$scen %in% c("Half1k","Half1k4G"),c("Ratio","scen")]
rownames(df)<-NULL
colnames(df)[2]<-"Groups"
df$Groups<-as.character(df$Groups)
df$Groups[df$Groups=="Half1k"]<-c("3-Group")
df$Groups[df$Groups=="Half1k4G"]<-c("4-Group")
A<-ggplot(df) + geom_histogram(aes(x=Ratio, fill=Groups),colour="grey30",alpha=0.5,bins=25,position="identity") + labs(title="Histograms of Steady State Risk \nFor Half-Life=1,000 days Scenarios",x="Risk Ratio",y="Frequency")
tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/half1k_ratiohists.tex")
A
dev.off()

df<-fullres[fullres$estalgo=="trueEE" & fullres$scen %in% c("Half10","Half10.4G"),c("Ratio","scen")]
rownames(df)<-NULL
colnames(df)[2]<-"Groups"
df$Groups<-as.character(df$Groups)
df$Groups[df$Groups=="Half10"]<-c("3-Group")
df$Groups[df$Groups=="Half10.4G"]<-c("4-Group")
ggplot(df) + geom_histogram(aes(x=Ratio, fill=Groups),colour="grey30",alpha=0.5,bins=25,position="identity") + labs(title="Histograms of Steady State Risk \nFor Half-Life=10 days Scenarios",x="Hazard Ratio",y="Frequency")

df<-fullres[fullres$estalgo=="trueEE" & fullres$scen %in% c("Out10","Out10.4G"),c("Ratio","scen")]
rownames(df)<-NULL
colnames(df)[2]<-"Groups"
df$Groups<-as.character(df$Groups)
df$Groups[df$Groups=="Out10"]<-c("3-Group")
df$Groups[df$Groups=="Out10.4G"]<-c("4-Group")
ggplot(df) + geom_histogram(aes(x=Ratio, fill=Groups),colour="grey30",alpha=0.5,bins=25,position="identity") + labs(title="Histograms of Steady State Risk \nFor Half-Life=(90,10) days Scenarios",x="Hazard Ratio",y="Frequency")

df<-fullres[fullres$estalgo=="trueEE" & fullres$scen %in% c("Out1k","Out1k4G"),c("Ratio","scen")]
rownames(df)<-NULL
colnames(df)[2]<-"Groups"
df$Groups<-as.character(df$Groups)
df$Groups[df$Groups=="Out1k"]<-c("3-Group")
df$Groups[df$Groups=="Out1k4G"]<-c("4-Group")
ggplot(df) + geom_histogram(aes(x=Ratio, fill=Groups),colour="grey30",alpha=0.5,bins=25,position="identity") + labs(title="Histograms of Steady State Risk \nFor Half-Life=(90,1000) days Scenarios",x="Hazard Ratio",y="Frequency")


## Scenario Evaluation Tables ########
tbias<-t(percbias.all)
ratbias<-tbias[,c(1:5)]
nfratbias<-tbias[,c(14:15)]

infHR<-tapply(is.infinite(fullres$Ratio),list(fullres$scen,fullres$estalgo),sum)
infHR<-infHR[,c(1,3)]

failHR<-tapply(is.na(fullres$Beta1.HSE[fullres$estalgo %in% c("1param","1paramBin","2param","2paramBin")]),list(fullres$scen[fullres$estalgo %in% c("1param","1paramBin","2param","2paramBin")],fullres$estalgo[fullres$estalgo %in% c("1param","1paramBin","2param","2paramBin")]),sum)
failHR<-failHR[,c(1,3)]

failHR2<-tapply(is.infinite(fullres$Ratio) | is.na(fullres$Beta1.HSE),list(fullres$scen,fullres$estalgo),sum)
failHR2<-failHR2[,c(1,3)]

failIn<-tapply(is.na(fullres$In.HSE[fullres$estalgo %in% c("1param","1paramBin","2param","2paramBin")]),list(fullres$scen[fullres$estalgo %in% c("1param","1paramBin","2param","2paramBin")],fullres$estalgo[fullres$estalgo %in% c("1param","1paramBin","2param","2paramBin")]),sum)
failIn<-failIn[,c(1,3)]

failOut<-tapply(is.na(fullres$Out.HSE[fullres$estalgo %in% c("1param","1paramBin","2param","2paramBin")]),list(fullres$scen[fullres$estalgo %in% c("1param","1paramBin","2param","2paramBin")],fullres$estalgo[fullres$estalgo %in% c("1param","1paramBin","2param","2paramBin")]),sum)
failOut<-failOut[,c(1,3)]

curr.CP<-100*tapply(fullres$CP.rat[fullres$estalgo=="DoseMod"],fullres$scen[fullres$estalgo=="DoseMod"],mean)
CvN.CP<-100*tapply(fullres$CP.rat[fullres$estalgo=="CatModUp"],fullres$scen[fullres$estalgo=="CatModUp"],mean)
PvN.CP<-100*tapply(fullres$CP.rat[fullres$estalgo=="CatModDown"],fullres$scen[fullres$estalgo=="CatModDown"],mean)
ever.CP<-100*tapply(fullres$CP.rat[fullres$estalgo=="EverMod"],fullres$scen[fullres$estalgo=="EverMod"],mean)

InRes<-cbind(OPEE.hf.mu,OPEE.hf.med,in1.cp,OPEE.bias=tbias[,6],OPEE.nfail=failIn[,1],OPEE.hf.nfmu,OPEE.hf.nfmed,nof1.in1.cp,OPEE.nf.bias=tbias[,7],TPEE.hf1.mu,TPEE.hf1.med,in2.cp,TPEE.bias=tbias[,10],TPEE.nfail=failIn[,2],TPEE.hf1.nfmu,TPEE.hf1.nfmed,nof2.in2.cp,TPEE.nf.bias=tbias[,11],TrueIn,TrueOut,TrueN,TrueTraj,InputRatio,TrueHalf)
OutRes<-cbind(OPEE.mu=NA,OPEE.med=NA,out1.cp,OPEE.bias=tbias[,8],OPEE.nfail=failOut[,1],OPEE.nfmu=NA,OPEE.nfmed=NA,nof1.out1.cp,OPEE.nf.bias=tbias[,9],TPEE.hf2.mu,TPEE.hf2.med,out2.cp,TPEE.bias=tbias[,12],TPEE.nfail=failOut[,2],TPEE.hf2.nfmu,TPEE.hf2.nfmed,nof2.out2.cp,TPEE.nf.bias=tbias[,13],TrueIn,TrueOut,TrueN,TrueTraj,InputRatio,TrueHalf)
HRres<-cbind(AllRat,MedRat,ratbias,rat1.cp,rat2.cp,PvN.CP,CvN.CP,curr.CP,ever.CP,failHR2,AllRatbnew,MedRatb,nfratbias,nof1.rat1.cp,nof2.rat2.cp,TrueIn,TrueOut,TrueN,TrueTraj,InputRatio,TrueHalf)

colnames(HRres)
cnames<-c("OPEE.HR.mu","OPEE.HR.med","rat1.cp","percbias.1param.rat","1param","OPEE.HR.nfmu","OPEE.HR.nfmed","nof1.rat1.cp","nfpercbias1","TPEE.HR.mu","TPEE.HR.med","rat2.cp","percbias.2param.rat","2param","TPEE.HR.nfmu","TPEE.HR.nfmed","nof2.rat2.cp","nfpercbias.2param.rat","TrueIn","TrueOut","TrueN","TrueTraj","InputRatio","TrueHalf")
cnames2<-c("PvsN.HR.mu","PvsN.HR.med","PvN.CP","CvsN.HR.mu","CvsN.HR.med","CvN.CP","percbias.CvsN.rat","Curr.HR.mu","Curr.HR.med","curr.CP","percbias.Current.rat","Ever.HR.mu","Ever.HR.med","ever.CP","percbias.Ever.rat","TrueIn","TrueOut","TrueN","TrueTraj","InputRatio","TrueHalf")

HRres1<-HRres[,cnames2]
HRres2<-HRres[,cnames]

mnames<-c("OPEE.mu","OPEE.med","OPEE.CP","OPEE.bias","OPEE.nfail","OPEE.nfmu","OPEE.nfmed","OPEE.nfCP","OPEE.nfbias","TPEE.mu","TPEE.med","TPEE.CP","TPEE.bias","TPEE.nfail","TPEE.nfmu","TPEE.nfmed","TPEE.nfCP","TPEE.nfbias","TrueIn","TrueOut","TrueN","TrueTraj","InputRatio","TrueHalf")
unames<-c("Param","Scen","OPEE.nfmu","OPEE.nfmed","OPEE.nfCP","OPEE.nfbias","OPEE.nfail","TPEE.nfmu","TPEE.nfmed","TPEE.nfCP","TPEE.nfbias","TPEE.nfail")
colnames(HRres2)<-mnames
colnames(InRes)<-mnames
colnames(OutRes)<-mnames

simtab<-rbind(cbind(Param="HR",HRres2),cbind(Param="Incline",InRes),cbind(Param="Decline",OutRes))
simtab<-cbind(Scen=rownames(simtab),simtab)
rownames(simtab)<-NULL
write.csv(simtab,"C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SumSimResults_27MAR2018.csv",row.names = F)

# - by Sample Size #############
usescen<-c("N1k","N10k","BC1","N100k")
simtab1<-rbind(cbind(Param="HR",HRres2[usescen,]),cbind(Param="Incline",InRes[usescen,]),cbind(Param="Decline",OutRes[usescen,]))
simtab1<-cbind(Scen=rownames(simtab1),simtab1)
rownames(simtab1)<-NULL
simtab1<-data.frame(simtab1)

unames1<-c("Param","TrueN","OPEE.nfmu","OPEE.nfmed","OPEE.nfCP","OPEE.nfbias","OPEE.nfail")
simtab1a<-simtab1[simtab1$Param %in% c("HR","Incline"),unames1]
simtab1a$Param<-ifelse(simtab1a$TrueN!="1000","",ifelse(simtab1a$Param=="Incline","Half-Life",as.character(simtab1a$Param)))
colnames(simtab1a)<-c("Parameter","Sample Size","Mean","Median","Coverage","\\%  Bias","\\# Fail")
simtab1a
print(xtable(simtab1a,label="tab:OPEEByN",caption=c("OPEE Performance by Sample Size (tab:OPEEByN)","OPEE Performance by Sample Size"),type="latex"),include.rownames=F,file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/OPEEByN.tex",caption.placement="top",floating=TRUE,floating.environment="table")


# - by 1-parameter Half-Life ##############
usescen2<-c("Half1","Half10","BC1","Half1k")
simtab2<-rbind(cbind(Param="HR",HRres2[usescen2,]),cbind(Param="Incline",InRes[usescen2,]),cbind(Param="Decline",OutRes[usescen2,]))
simtab2<-cbind(Scen=rownames(simtab2),simtab2)
rownames(simtab2)<-NULL
simtab2<-data.frame(simtab2)

unames22<-c("Param","TrueHalf","OPEE.nfmu","OPEE.nfCP","OPEE.nfbias","OPEE.nfail","TPEE.nfmu","TPEE.nfCP","TPEE.nfbias","TPEE.nfail")
simtab22<-simtab2[,unames22]
simtab22$Param<-ifelse(simtab22$TrueHalf!="1","",ifelse(simtab22$Param=="Incline","Half-Life",as.character(simtab22$Param)))
colnames(simtab22)<-c("Parameter","True Half-Life","Mean","Coverage","\\%  Bias","\\# Fail","Mean","Coverage","\\%  Bias","\\# Fail")
simtab22
print(xtable(simtab22,label="tab:SimsBy1pHalf",caption=c("Simulation Results by One-Parameter Half-Life in Three Profile Simulations (tab:SimsBy1pHalf)","Simulation Results by One-Parameter Half-Life in Three Profile Simulations"),type="latex"),include.rownames=F,file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsBy1pHalf.tex",caption.placement="top",floating=TRUE,floating.environment="table")

# - by 1-parameter Half-Life with Four Groups ##############
usescen2b<-c("Half10.4G","Half30.4G","FourG","Half450.4G","Half1k4G")
simtab4<-rbind(cbind(Param="HR",HRres2[usescen2b,]),cbind(Param="Incline",InRes[usescen2b,]),cbind(Param="Decline",OutRes[usescen2b,]))
simtab4<-cbind(Scen=rownames(simtab4),simtab4)
rownames(simtab4)<-NULL
simtab4<-data.frame(simtab4)

unames1<-c("Param","TrueHalf","OPEE.nfmu","OPEE.nfmed","OPEE.nfCP","OPEE.nfbias","OPEE.nfail")
simtab4a<-simtab4[simtab4$Param %in% c("HR","Incline"),unames1]
simtab4a$Param<-ifelse(simtab4a$TrueHalf!="10","",ifelse(simtab4a$Param=="Incline","Half-Life",as.character(simtab4a$Param)))
colnames(simtab4a)<-c("Parameter","True Half-Life","Mean","Median","Coverage","\\%  Bias","\\# Fail")
simtab4a
print(xtable(simtab4a,label="tab:OPEEBy1pHalf4G",caption=c("OPEE Performance by One-Parameter Half-Life in Four Profile Simulations (tab:OPEEBy1pHalf4G)","OPEE Performance by One-Parameter Half-Life in Four Profile Simulations"),type="latex"),include.rownames=FALSE,file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/OPEEBy1pHalf4G.tex",caption.placement="top",floating=TRUE,floating.environment="table")


# - by 2-parameter Half-Life in Four Risk Profiles ##############
usescen3b<-c("Out10.4G","Out30.4G","FourG","Out450.4G","Out1k4G")
simtab3b<-rbind(cbind(Param="HR",HRres2[usescen3b,]),cbind(Param="Incline",InRes[usescen3b,]),cbind(Param="Decline",OutRes[usescen3b,]))
simtab3b<-cbind(Scen=rownames(simtab3b),simtab3b)
rownames(simtab3b)<-NULL
simtab3b<-data.frame(simtab3b)

unames1<-c("Param","TrueOut","OPEE.nfmu","OPEE.nfmed","OPEE.nfCP","OPEE.nfbias","OPEE.nfail")
simtab3b2<-simtab3b[,unames1]
simtab3b2$Param<-ifelse(simtab3b2$TrueOut!="10","",ifelse(simtab3b2$Param=="Incline","Half-Life",as.character(simtab3b2$Param)))
colnames(simtab3b2)<-c("Parameter","True Decline","Mean","Median","Coverage","\\%  Bias","\\# Fail")
simtab3b2
print(xtable(simtab3b2,label="tab:OPEEBy2pHalf4G",caption=c("OPEE Performance by Two-Parameter Effective Exposure Four Group Simulations (tab:OPEEBy2pHalf4G)","OPEE Performance by Two-Parameter Effective Exposure Four Group Simulations"),type="latex"),include.rownames=FALSE,file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/OPEEBy2pHalf4G.tex",caption.placement="top",floating=TRUE,floating.environment="table")

unames1<-c("Param","TrueOut","TPEE.nfmu","TPEE.nfmed","TPEE.nfCP","TPEE.nfbias","TPEE.nfail")
simtab3b3<-simtab3b[,unames1]
simtab3b3$Param<-ifelse(simtab3b3$TrueOut!="10","",as.character(simtab3b3$Param))
colnames(simtab3b3)<-c("Parameter","True Decline","Mean","Median","Coverage","\\%  Bias","\\# Fail")
simtab3b3
print(xtable(simtab3b3,label="tab:TPEEBy2pHalf4G",caption=c("TPEE Performance by Two-Parameter Effective Exposure Four Group Simulations (tab:TPEEBy2pHalf4G)","TPEE Performance by Two-Parameter Effective Exposure Four Group Simulations"),type="latex"),include.rownames=FALSE,file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/TPEEBy2pHalf4G.tex",caption.placement="top",floating=TRUE,floating.environment="table")


## 3- vs 4-group simulations for OPEE Models ############################
usescen2<-c("Half10","Half10.4G","BC1","FourG","Half1k","Half1k4G")
simtab2<-rbind(cbind(Param="HR",HRres2[usescen2,]),cbind(Param="Incline",InRes[usescen2,]),cbind(Param="Decline",OutRes[usescen2,]))
simtab2<-cbind(Scen=rownames(simtab2),simtab2)
rownames(simtab2)<-NULL
simtab2<-data.frame(simtab2)

unames1<-c("Param","TrueHalf","TrueTraj","OPEE.nfmu","OPEE.nfmed","OPEE.nfCP","OPEE.nfbias","OPEE.nfail")
simtab2a<-simtab2[simtab2$Param %in% c("HR","Incline"),unames1]
simtab2a$Param<-ifelse(simtab2a$TrueHalf!="10","",ifelse(simtab2a$Param=="Incline","Half-Life",as.character(simtab2a$Param)))
colnames(simtab2a)<-c("Parameter","True Half-Life","Risk Groups","Mean","Median","Coverage","\\% Bias","\\# Fail")
simtab2a
print(xtable(simtab2a,label="tab:OPEECompare3v4G",caption=c("OPEE Performance by One-Parameter Half-Life Comparing 3- and 4- group simulations (tab:OPEECompare3v4G)","OPEE Performance by One-Parameter Half-Life Comparing 3- and 4- group simulations"),type="latex"),include.rownames=FALSE,file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/OPEECompare3v4G.tex",caption.placement="top",floating=TRUE,floating.environment="table")


## 3- vs 4-group simulations for TPEE Models ############################
usescen2<-c("Out10","Out10.4G","BC1","FourG","Out1k","Out1k4G")
simtab2<-rbind(cbind(Param="HR",HRres2[usescen2,]),cbind(Param="Incline",InRes[usescen2,]),cbind(Param="Decline",OutRes[usescen2,]))
simtab2<-cbind(Scen=rownames(simtab2),simtab2)
rownames(simtab2)<-NULL
simtab2<-data.frame(simtab2)

unames2<-c("Param","TrueOut","TrueTraj","TPEE.nfmu","TPEE.nfmed","TPEE.nfCP","TPEE.nfbias","TPEE.nfail")
simtab2b<-simtab2[,unames2]
simtab2b$Param<-ifelse(simtab2b$TrueOut!="10","",as.character(simtab2b$Param))
colnames(simtab2b)<-c("Parameter","True Decline","Risk Groups","Mean","Median","Coverage","\\% Bias","\\# Fail")
simtab2b
print(xtable(simtab2b,label="tab:TPEECompare3v4G",caption=c("TPEE Performance by Two-Parameter Half-Lives Comparing 3- and 4- group simulations (tab:TPEECompare3v4G)","TPEE Performance by Two-Parameter Half-Lives Comparing 3- and 4- group simulations "),type="latex"),include.rownames=FALSE,file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/TPEECompare3v4G.tex",caption.placement="top",floating=TRUE,floating.environment="table")

# - by Hazard Ratio ##################
usescen4<-c("HR1","HR10p","HR20p","BC1","HR5")

# - by Multivariate ##################
usescen4b<-c("BC1","FourG","NoUp","MVmono","MVmulti")
simtab3b<-rbind(cbind(Param="HR",HRres2[usescen4b,]),cbind(Param="Incline",InRes[usescen4b,]),cbind(Param="Decline",OutRes[usescen4b,]))
simtab3b<-cbind(Scen=rownames(simtab3b),simtab3b)
rownames(simtab3b)<-NULL
simtab3b<-data.frame(simtab3b)

unames3<-c("Scen","Param","OPEE.nfmu","OPEE.nfCP","OPEE.nfbias","OPEE.nfail","TPEE.nfmu","TPEE.nfCP","TPEE.nfbias","TPEE.nfail")
simtab3b4<-simtab3b[,unames3]
simtab3b4$Scen<-ifelse(simtab3b4$Param!="HR","",as.character(simtab3b4$Scen))
colnames(simtab3b4)<-c("Scenario","Parameter","Mean","Coverage","\\%  Bias","\\# Fail","Mean","Coverage","\\%  Bias","\\# Fail")
simtab3b4
print(xtable(simtab3b4,label="tab:TrajSims",caption=c("OPEE and TPEE Performance by Trajectory Variations (tab:TrajSims)","OPEE and TPEE Performance by Trajectory Variations"),type="latex"),include.rownames=FALSE,file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/TrajSims.tex",caption.placement="top",floating=TRUE,floating.environment="table")



### PLOTS FOR DEMONSTRATING SIMULATION SCENARIOS ######################

# - Basecase 1 Param Scenarios ##############
base1.up<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.up<-base1.up[base1.up$time!=0,]
base1.down<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
base1.down<-base1.down[base1.down$time!=0,]
base1.ctrl<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.ctrl<-base1.ctrl[base1.ctrl$time!=0,]
base1.on<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=900,intlen=1,studyt=900)
base1.on<-base1.on[base1.on$time!=0,]
base1.up$odds<-exp(base1.up$currC*log(1.5))
base1.down$odds<-exp(base1.down$currC*log(1.5))
base1.ctrl$odds<-exp(base1.ctrl$currC*log(1.5))
base1.on$odds<-exp(base1.on$currC*log(1.5))

base1.ctrl$traj<-"Off"
base1.down$traj<-"Down"
base1.up$traj<-"Up"
base1.on$traj<-"On"
basecase<-bind_rows(base1.ctrl,base1.down,base1.up)
basecase$scen<-"BC1"

## OLD IGNORE ############
# plot(base1.up$currC~base1.up$time,col="darkorchid4",type="l",lwd=2,ylim=c(0,1),xlab="Time (in days)",main="One Parameter Effective Exposure over Time \n Basecase One Parameter",ylab="Effective Exposure")
# lines(base1.down$currC~base1.down$time,col="red",lwd=2)
# lines(base1.ctrl$currC~base1.ctrl$time,col="darkgreen",lwd=2,lty=4)
# legend(locator(1), inset=c(-0.01,0), bty="n",seg.len=2,
#                legend=c("Up","Down","Control"), 
#                 col=c("darkorchid4","red","darkgreen"),
#                 lty=c(1,1,4),lwd=c(2,2,2),
#                 title="Subject Scenario")
# 
# plot(base1.up$odds~base1.up$time,col="darkorchid4",type="l",lwd=2,ylim=c(1,2),xlab="Time (in days)",main="One Parameter Effective Exposure over Time \n Basecase One Parameter",ylab="Odds Ratio")
# lines(base1.down$odds~base1.down$time,col="red",lwd=2)
# lines(base1.ctrl$odds~base1.ctrl$time,col="darkgreen",lwd=2,lty=4)
# legend(locator(1), inset=c(-0.01,0), bty="n",seg.len=2,
#        legend=c("Up","Down","Control"), 
#        col=c("darkorchid4","red","darkgreen"),
#        lty=c(1,1,4),lwd=c(2,2,2),
#        title="Subject Scenario")
#


# - Four Profiles in Basecase 1 Param Scenario ##################
fourgrp<-bind_rows(base1.ctrl,base1.down,base1.on,base1.up)
fourgrp$scen<-"FourG"

## OLD IGNORE ########
# base1.up<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
# base1.up<-base1.up[base1.up$time!=0,]
# base1.down<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
# base1.down<-base1.down[base1.down$time!=0,]
# base1.on<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=900,intlen=1,studyt=900)
# base1.on<-base1.on[base1.on$time!=0,]
# base1.ctrl<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
# base1.ctrl<-base1.ctrl[base1.ctrl$time!=0,]
# base1.up$odds<-exp(base1.up$currC*log(1.5))
# base1.down$odds<-exp(base1.down$currC*log(1.5))
# base1.ctrl$odds<-exp(base1.ctrl$currC*log(1.5))
# base1.on$odds<-exp(base1.on$currC*log(1.5))
# 
# base1.up$prob.bin<-base1.up$prob/(1-base1.up$prob)
# base1.down$prob.bin<-base1.down$prob/(1-base1.down$prob)
# base1.on$prob.bin<-base1.on$prob/(1-base1.on$prob)
# base1.ctrl$prob.bin<-base1.ctrl$prob/(1-base1.ctrl$prob)
# 
# plot(base1.up$currC~base1.up$time,col="darkorchid4",type="l",lwd=2,ylim=c(0,1),xlab="Time (in days)",main="One Parameter Effective Exposure over Time \n Basecase Four Groups",ylab="Effective Exposure")
# lines(base1.down$currC~base1.down$time,col="red",lwd=2)
# lines(base1.on$currC~base1.on$time,col="blue",lwd=2,lty=3)
# lines(base1.ctrl$currC~base1.ctrl$time,col="darkgreen",lwd=2,lty=4)
# legend(locator(1), inset=c(-0.01,0), bty="n",seg.len=2,
#        legend=c("Up","Down","On","Control"), 
#        col=c("darkorchid4","red","blue","darkgreen"),
#        lty=c(1,1,3,4),lwd=c(2,2,2,2),
#        title="Subject Scenario")
# 
# plot(base1.up$odds~base1.up$time,col="darkorchid4",type="l",lwd=2,ylim=c(1,2),xlab="Time (in days)",main="One Parameter Effective Exposure over Time \n Basecase Four Groups",ylab="Odds Ratio")
# lines(base1.down$odds~base1.down$time,col="red",lwd=2)
# lines(base1.on$odds~base1.on$time,col="blue",lwd=2,lty=3)
# lines(base1.ctrl$odds~base1.ctrl$time,col="darkgreen",lwd=2,lty=4)
# legend(locator(1), inset=c(-0.01,0), bty="n",seg.len=2,
#        legend=c("Up","Down","On","Control"), 
#        col=c("darkorchid4","red","blue","darkgreen"),
#        lty=c(1,1,3,4),lwd=c(2,2,2,2),
#        title="Subject Scenario")



# - No Incline OneParam ##########################
noupgrp<-bind_rows(base1.ctrl,base1.down,base1.on)
noupgrp$scen<-"NoUp"

# - Dose Mods OneParam ##########################
base1.up2<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=2,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
base1.up2<-base1.up2[base1.up2$time!=0,]
base1.down2<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=2,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
base1.down2<-base1.down2[base1.down2$time!=0,]
base1.up2$odds<-exp(base1.up2$currC*log(1.5))
base1.down2$odds<-exp(base1.down2$currC*log(1.5))

base1.down2$traj<-"Down2"
base1.up2$traj<-"Up2"

dosegrp<-bind_rows(base1.ctrl,base1.down,base1.up,base1.down2,base1.up2)
dosegrp$scen<-"DoseMods"

## OUTPUT BASECASE SCEN PLOTS #######################
subset<-bind_rows(basecase,fourgrp,noupgrp,dosegrp)
subset$scen<-factor(subset$scen)
subset$traj<-factor(subset$traj)

p1 <- ggplot(subset, aes(x = time, group=traj)) + 
  geom_line(aes(y = currC,group=traj,colour=traj)) + 
  geom_line(aes(y = odds-1,group=traj,colour=traj),linetype=2) + 
  scale_y_continuous(sec.axis = sec_axis(~.+1, name = "Hazard Ratio (dashed lines)")) + 
  scale_colour_manual(values = c("darkgreen","chartreuse3","black","darkviolet","red","orange")) + 
  labs(y = "Effective Exposure/Hazard (solid lines)",
              x = "Time (in days)",
              colour = "Basecase Type") + theme_minimal() +
  theme(legend.position ="none", legend.title = element_blank(), strip.text = element_text(size=18), axis.title.y = element_text(size=14), axis.title.y.right = element_text(size=14),  axis.title.x = element_text(size=14)) + 
  facet_wrap(~scen,ncol=2)
p1

tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/BasecasePlotsT.tex")
p1
dev.off()
jpeg("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/BasecasePlots.jpeg")
p1
dev.off()


# - Half=1 day One Param Scenarios #################

half1.up<-ScenSpec(half=1,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
half1.up<-half1.up[half1.up$time!=0,]
half1.down<-ScenSpec(half=1,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
half1.down<-half1.down[half1.down$time!=0,]
half1.ctrl<-ScenSpec(half=1,st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
half1.ctrl<-half1.ctrl[half1.ctrl$time!=0,]
half1.up$odds<-exp(half1.up$currC*log(1.5))
half1.down$odds<-exp(half1.down$currC*log(1.5))
half1.ctrl$odds<-exp(half1.ctrl$currC*log(1.5))

half1.ctrl$traj<-"Off"
half1.down$traj<-"Down"
half1.up$traj<-"Up"
hf1set<-bind_rows(half1.ctrl,half1.down,half1.up)
hf1set$scen<-"Half1"

# - Half=10 days One Param Scenarios #################

half10.up<-ScenSpec(half=10,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
half10.up<-half10.up[half10.up$time!=0,]
half10.down<-ScenSpec(half=10,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
half10.down<-half10.down[half10.down$time!=0,]
half10.ctrl<-ScenSpec(half=10,st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
half10.ctrl<-half10.ctrl[half10.ctrl$time!=0,]
half10.on<-ScenSpec(half=10,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=900,intlen=1,studyt=900)
half10.on<-half10.on[half10.on$time!=0,]

half10.up$odds<-exp(half10.up$currC*log(1.5))
half10.down$odds<-exp(half10.down$currC*log(1.5))
half10.ctrl$odds<-exp(half10.ctrl$currC*log(1.5))
half10.on$odds<-exp(half10.on$currC*log(1.5))

half10.ctrl$traj<-"Off"
half10.down$traj<-"Down"
half10.up$traj<-"Up"
half10.on$traj<-"On"
hf10set<-bind_rows(half10.ctrl,half10.down,half10.up)
hf10set$scen<-"Half10"
hf10set4g<-bind_rows(half10.ctrl,half10.down,half10.up,half10.on)
hf10set4g$scen<-"Half10.4G"

# - Half=30 days One Param Scenarios #################

half30.up<-ScenSpec(half=30,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
half30.up<-half30.up[half30.up$time!=0,]
half30.down<-ScenSpec(half=30,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
half30.down<-half30.down[half30.down$time!=0,]
half30.ctrl<-ScenSpec(half=30,st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
half30.ctrl<-half30.ctrl[half30.ctrl$time!=0,]
half30.on<-ScenSpec(half=30,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=900,intlen=1,studyt=900)
half30.on<-half30.on[half30.on$time!=0,]

half30.up$odds<-exp(half30.up$currC*log(1.5))
half30.down$odds<-exp(half30.down$currC*log(1.5))
half30.ctrl$odds<-exp(half30.ctrl$currC*log(1.5))
half30.on$odds<-exp(half30.on$currC*log(1.5))

half30.ctrl$traj<-"Off"
half30.down$traj<-"Down"
half30.up$traj<-"Up"
half30.on$traj<-"On"
hf30set4g<-bind_rows(half30.ctrl,half30.down,half30.up,half30.on)
hf30set4g$scen<-"Half30.4G"

# - Half=450 days One Param Scenarios #################

half450.up<-ScenSpec(half=450,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
half450.up<-half450.up[half450.up$time!=0,]
half450.down<-ScenSpec(half=450,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
half450.down<-half450.down[half450.down$time!=0,]
half450.ctrl<-ScenSpec(half=450,st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
half450.ctrl<-half450.ctrl[half450.ctrl$time!=0,]
half450.on<-ScenSpec(half=450,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=900,intlen=1,studyt=900)
half450.on<-half450.on[half450.on$time!=0,]

half450.up$odds<-exp(half450.up$currC*log(1.5))
half450.down$odds<-exp(half450.down$currC*log(1.5))
half450.ctrl$odds<-exp(half450.ctrl$currC*log(1.5))
half450.on$odds<-exp(half450.on$currC*log(1.5))

half450.ctrl$traj<-"Off"
half450.down$traj<-"Down"
half450.up$traj<-"Up"
half450.on$traj<-"On"
hf450set4g<-bind_rows(half450.ctrl,half450.down,half450.up,half450.on)
hf450set4g$scen<-"Half450.4G"

# - Half=1000 days One Param Scenarios #########################

half1k.up<-ScenSpec(half=1000,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
half1k.up<-half1k.up[half1k.up$time!=0,]
half1k.down<-ScenSpec(half=1000,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
half1k.down<-half1k.down[half1k.down$time!=0,]
half1k.ctrl<-ScenSpec(half=1000,st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
half1k.ctrl<-half1k.ctrl[half1k.ctrl$time!=0,]
half1k.up$odds<-exp(half1k.up$currC*log(1.5))
half1k.down$odds<-exp(half1k.down$currC*log(1.5))
half1k.ctrl$odds<-exp(half1k.ctrl$currC*log(1.5))

half1k.ctrl$traj<-"Off"
half1k.down$traj<-"Down"
half1k.up$traj<-"Up"
hf1kset<-bind_rows(half1k.ctrl,half1k.down,half1k.up)
hf1kset$scen<-"Half1k"


# - Half=1000 OneParam Four Groups ###################

hf1k4g.on<-ScenSpec(half=1000,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=900,intlen=1,studyt=900)
hf1k4g.on<-hf1k4g.on[hf1k4g.on$time!=0,]
hf1k4g.on$odds<-exp(hf1k4g.on$currC*log(1.5))

hf1k4g.on$traj<-"On"
hf1kset4g<-bind_rows(half1k.ctrl,half1k.down,half1k.up,hf1k4g.on)
hf1kset4g$scen<-"Half1k4G"

## OUTPUT HALF SCEN PLOTS #######################

subset2<-bind_rows(basecase,hf1set,hf1kset,hf1kset4g)
subset2$scen<-factor(subset2$scen)
subset2$traj<-factor(subset2$traj)

p2 <- ggplot(subset2, aes(x = time, group=traj)) + 
  geom_line(aes(y = currC,group=traj,colour=traj)) + 
  geom_line(aes(y = odds-1,group=traj,colour=traj),linetype=2) + 
  scale_y_continuous(sec.axis = sec_axis(~.+1, name = "Hazard Ratio (dashed lines)")) + 
  scale_colour_manual(values = c("darkgreen","black","darkviolet","red")) + 
  labs(y = "Effective Exposure/Hazard (solid lines)",
              x = "Time (in days)",
              colour = "Basecase Type") + theme_minimal() +
  theme(legend.position ="none", legend.title = element_blank(), strip.text = element_text(size=18), axis.title.y = element_text(size=14), axis.title.y.right = element_text(size=14),  axis.title.x = element_text(size=14)) + 
  facet_wrap(~scen,ncol=2)
p2


tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/HalfScenPlotsT.tex")
p2
dev.off()
jpeg("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/HalfScenPlots.jpeg")
p2
dev.off()

# subset3<-bind_rows(hf1set,hf10set,basecase,hf1kset)
# subset3$scen<-factor(subset3$scen)
# subset3$traj<-factor(subset3$traj)
# 
# p3 <- ggplot(subset3, aes(x = time, group=traj)) + 
#   geom_line(aes(y = currC,group=traj,colour=traj)) + 
#   geom_line(aes(y = odds-1,group=traj,colour=traj),linetype=2) + 
#   scale_y_continuous(sec.axis = sec_axis(~.+1, name = "Hazard Ratio (dashed lines)")) + 
#   scale_colour_manual(values = c("darkgreen","black","darkviolet","red")) + 
#   labs(y = "Effective Exposure/Hazard (solid lines)",
#        x = "Time (in days)",
#        colour = "Basecase Type") + 
#   theme(legend.position ="none", legend.title = element_blank(), strip.text = element_text(size=18), axis.title.y = element_text(size=14), axis.title.y.right = element_text(size=14),  axis.title.x = element_text(size=14)) + 
#   facet_wrap(~scen,ncol=2)
# p3

subset4<-bind_rows(hf10set4g,hf30set4g,fourgrp,hf450set4g)
subset4$scen<-factor(subset4$scen,levels = c("Half10.4G","Half30.4G","FourG","Half450.4G"))
subset4$traj<-factor(subset4$traj)

p4 <- ggplot(subset4, aes(x = time, group=traj)) + 
  geom_line(aes(y = currC,group=traj,colour=traj)) + 
  geom_line(aes(y = odds-1,group=traj,colour=traj),linetype=2) + 
  scale_y_continuous(sec.axis = sec_axis(~.+1, name = "Hazard Ratio (dashed lines)")) + 
  scale_colour_manual(values = c("darkgreen","black","darkviolet","red")) + 
  labs(y = "Effective Exposure/Hazard (solid lines)",
       x = "Time (in days)",
       colour = "Basecase Type") + theme_minimal() +
  theme(legend.position ="none", legend.title = element_blank(), strip.text = element_text(size=18), axis.title.y = element_text(size=14), axis.title.y.right = element_text(size=14),  axis.title.x = element_text(size=14)) + 
  facet_wrap(~scen,ncol=2)
p4

tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/HalfScenPlots2T.tex")
p4
dev.off()
jpeg("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/HalfScenPlots2.jpeg")
p4
dev.off()

# subset5<-bind_rows(hf10set,hf10set4g,basecase,fourgrp,hf1kset,hf1kset4g)
# subset5$scen<-factor(subset5$scen)
# subset5$traj<-factor(subset5$traj)
# 
# p5 <- ggplot(subset5, aes(x = time, group=traj)) + 
#   geom_line(aes(y = currC,group=traj,colour=traj)) + 
#   geom_line(aes(y = odds-1,group=traj,colour=traj),linetype=2) + 
#   scale_y_continuous(sec.axis = sec_axis(~.+1, name = "Hazard Ratio (dashed lines)")) + 
#   scale_colour_manual(values = c("darkgreen","black","darkviolet","red")) + 
#   labs(y = "Effective Exposure/Hazard (solid lines)",
#        x = "Time (in days)",
#        colour = "Basecase Type") + 
#   theme(legend.position ="none", legend.title = element_blank(), strip.text = element_text(size=18), axis.title.y = element_text(size=14), axis.title.y.right = element_text(size=14),  axis.title.x = element_text(size=14)) + 
#   facet_wrap(~scen,ncol=3)
# p5


# # - HR 5 OneParam ######################
# 
# or5.up<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
# or5.up<-or5.up[or5.up$time!=0,]
# or5.down<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
# or5.down<-or5.down[or5.down$time!=0,]
# or5.ctrl<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
# or5.ctrl<-or5.ctrl[or5.ctrl$time!=0,]
# or5.up$odds<-exp(or5.up$currC*log(5))
# or5.down$odds<-exp(or5.down$currC*log(5))
# or5.ctrl$odds<-exp(or5.ctrl$currC*log(5))
# 
# or5.up$traj<-"Up"
# or5.down$traj<-"Down"
# or5.ctrl$traj<-"Off"
# or5set<-bind_rows(or5.up,or5.down,or5.ctrl)
# or5set$scen<-"HR5"
# 
# # - NullHR OneParam ###########
# 
# HR1.up<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
# HR1.up<-HR1.up[HR1.up$time!=0,]
# HR1.down<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
# HR1.down<-HR1.down[HR1.down$time!=0,]
# HR1.ctrl<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
# HR1.ctrl<-HR1.ctrl[HR1.ctrl$time!=0,]
# HR1.up$odds<-exp(HR1.up$currC*log(1))
# HR1.down$odds<-exp(HR1.down$currC*log(1))
# HR1.ctrl$odds<-exp(HR1.ctrl$currC*log(1))
# 
# HR1.up$traj<-"Up"
# HR1.down$traj<-"Down"
# HR1.ctrl$traj<-"Off"
# HR1set<-bind_rows(HR1.up,HR1.down,HR1.ctrl)
# HR1set$scen<-"HR1"
# 
# subset<-bind_rows(basecase,HR1set)
# subset$scen<-factor(subset$scen)
# subset$traj<-factor(subset$traj)
# 
# tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/ORScenPlots.tex")
# p <- ggplot(subset, aes(x = time, group=traj))
# p <- p + geom_line(aes(y = odds,group=traj,colour=traj))
# # # modifying colours and theme options
# p <- p + scale_colour_manual(values = c("darkgreen","black","darkviolet","red"))
# p <- p + labs(y = "Hazard Ratio",
#               x = "Time (in days)",
#               colour = "Basecase Type")
# p <- p + theme(legend.position ="none", legend.title = element_blank()) + facet_wrap(~scen,ncol=2)
# p
# dev.off()

# - TwoParam Half (90,10) ###################

out10.up<-ScenSpec2(half=c(90,10),st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
out10.up<-out10.up[out10.up$time!=0,]
out10.down<-ScenSpec2(half=c(90,10),st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
out10.down<-out10.down[out10.down$time!=0,]
out10.ctrl<-ScenSpec2(half=c(90,10),st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
out10.ctrl<-out10.ctrl[out10.ctrl$time!=0,]
out10.up$odds<-exp(out10.up$currC*log(1.5))
out10.down$odds<-exp(out10.down$currC*log(1.5))
out10.ctrl$odds<-exp(out10.ctrl$currC*log(1.5))

out10.up$traj<-"Up"
out10.down$traj<-"Down"
out10.ctrl$traj<-"Off"
out10set<-bind_rows(out10.up,out10.down,out10.ctrl)
out10set$scen<-"Out10"

# - Half (90,10) TwoParam Four Groups ###################
out10.on<-ScenSpec2(half=c(90,10),st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=900,intlen=1,studyt=900)
out10.on<-out10.on[out10.on$time!=0,]

out10.on$odds<-exp(out10.on$currC*log(1.5))
out10.on$traj<-"On"

out10set4g<-bind_rows(out10.up,out10.down,out10.ctrl,out10.on)
out10set4g$scen<-"Out10.4g"

# - TwoParam Half (90,450) ###################

out450.up<-ScenSpec2(half=c(90,450),st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
out450.up<-out450.up[out450.up$time!=0,]
out450.down<-ScenSpec2(half=c(90,450),st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
out450.down<-out450.down[out450.down$time!=0,]
out450.ctrl<-ScenSpec2(half=c(90,450),st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
out450.ctrl<-out450.ctrl[out450.ctrl$time!=0,]
out450.on<-ScenSpec2(half=c(90,450),st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=900,intlen=1,studyt=900)
out450.on<-out450.on[out450.on$time!=0,]
out450.on$odds<-exp(out450.on$currC*log(1.5))
out450.up$odds<-exp(out450.up$currC*log(1.5))
out450.down$odds<-exp(out450.down$currC*log(1.5))
out450.ctrl$odds<-exp(out450.ctrl$currC*log(1.5))

out450.up$traj<-"Up"
out450.down$traj<-"Down"
out450.on$traj<-"On"
out450.ctrl$traj<-"Off"
out450set<-bind_rows(out450.up,out450.down,out450.ctrl)
out450set$scen<-"Out450"
out450set4g<-bind_rows(out450.up,out450.down,out450.ctrl,out450.on)
out450set4g$scen<-"Out450.4g"

# - TwoParam Half (450,90) ###################

in450.up<-ScenSpec2(half=c(450,90),st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
in450.up<-in450.up[in450.up$time!=0,]
in450.down<-ScenSpec2(half=c(450,90),st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
in450.down<-in450.down[in450.down$time!=0,]
in450.ctrl<-ScenSpec2(half=c(450,90),st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
in450.ctrl<-in450.ctrl[in450.ctrl$time!=0,]
in450.on<-ScenSpec2(half=c(450,90),st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=900,intlen=1,studyt=900)
in450.on<-in450.on[in450.on$time!=0,]
in450.on$odds<-exp(in450.on$currC*log(1.5))
in450.up$odds<-exp(in450.up$currC*log(1.5))
in450.down$odds<-exp(in450.down$currC*log(1.5))
in450.ctrl$odds<-exp(in450.ctrl$currC*log(1.5))

in450.up$traj<-"Up"
in450.down$traj<-"Down"
in450.on$traj<-"On"
in450.ctrl$traj<-"Off"
in450set<-bind_rows(in450.up,in450.down,in450.ctrl)
in450set$scen<-"In450"
in450set4g<-bind_rows(in450.up,in450.down,in450.ctrl,in450.on)
in450set4g$scen<-"In450.4g"

# - Half (90,1000) TwoParam ###################
out1k.up<-ScenSpec2(half=c(90,1000),st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
out1k.up<-out1k.up[out1k.up$time!=0,]
out1k.down<-ScenSpec2(half=c(90,1000),st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
out1k.down<-out1k.down[out1k.down$time!=0,]
out1k.ctrl<-ScenSpec2(half=c(90,1000),st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
out1k.ctrl<-out1k.ctrl[out1k.ctrl$time!=0,]
out1k.up$odds<-exp(out1k.up$currC*log(1.5))
out1k.down$odds<-exp(out1k.down$currC*log(1.5))
out1k.ctrl$odds<-exp(out1k.ctrl$currC*log(1.5))

out1k.up$traj<-"Up"
out1k.down$traj<-"Down"
out1k.ctrl$traj<-"Off"
out1kset<-bind_rows(out1k.up,out1k.down,out1k.ctrl)
out1kset$scen<-"Out1k"


# - Half (90,1000) TwoParam Four Groups ###################
out1k4g.on<-ScenSpec2(half=c(90,1000),st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=900,intlen=1,studyt=900)
out1k4g.on<-out1k4g.on[out1k4g.on$time!=0,]

out1k4g.on$odds<-exp(out1k4g.on$currC*log(1.5))
out1k4g.on$traj<-"On"

out1kset4g<-bind_rows(out1k.up,out1k.down,out1k.ctrl,out1k4g.on)
out1kset4g$scen<-"Out1k4G"

## OUTPUT TWO PARAM SCEN PLOTS #######################
subset6<-bind_rows(basecase,out10set,out1kset4g,out1kset)
subset6$scen<-factor(subset6$scen)
subset6$traj<-factor(subset6$traj)

p6 <- ggplot(subset6, aes(x = time, group=traj)) + 
  geom_line(aes(y = currC,group=traj,colour=traj)) + 
  geom_line(aes(y = odds-1,group=traj,colour=traj),linetype=2) + 
  scale_y_continuous(sec.axis = sec_axis(~.+1, name = "Hazard Ratio (dashed lines)")) + 
  scale_colour_manual(values = c("darkgreen","black","darkviolet","red")) + 
  labs(y = "Effective Exposure/Hazard (solid lines)",
              x = "Time (in days)",
              colour = "Basecase Type") + theme_minimal() +
  theme(legend.position ="none", legend.title = element_blank(), strip.text = element_text(size=18), axis.title.y = element_text(size=14), axis.title.y.right = element_text(size=14),  axis.title.x = element_text(size=14)) + 
  facet_wrap(~scen,ncol=2)
p6

tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/TwoParamScenPlotsTex.tex")
p6
dev.off()
jpeg("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/TwoParamScenPlots.jpeg")
p6
dev.off()

# subset7<-bind_rows(out10set,out10set4g,in450set4g,out450set4g,out1kset4g,out1kset)
# subset7$scen<-factor(subset7$scen,levels = c("Out10","Out10.4g","In450.4g","Out450.4g","Out1k","Out1k4G"))
# subset7$traj<-factor(subset7$traj)
# 
# p7 <- ggplot(subset7, aes(x = time, group=traj)) + 
#   geom_line(aes(y = currC,group=traj,colour=traj)) + 
#   geom_line(aes(y = odds-1,group=traj,colour=traj),linetype=2) + 
#   scale_y_continuous(sec.axis = sec_axis(~.+1, name = "Hazard Ratio (dashed lines)")) + 
#   scale_colour_manual(values = c("darkgreen","black","darkviolet","red")) + 
#   labs(y = "Effective Exposure/Hazard (solid lines)",
#        x = "Time (in days)",
#        colour = "Basecase Type") + 
#   theme(legend.position ="none", legend.title = element_blank(), strip.text = element_text(size=18), axis.title.y = element_text(size=14), axis.title.y.right = element_text(size=14),  axis.title.x = element_text(size=14)) + 
#   facet_wrap(~scen,ncol=3)
# p7

# subset8<-bind_rows(fourgrp,out10set4g,out450set4g,out1kset4g)
# subset8$scen<-factor(subset8$scen)
# subset8$traj<-factor(subset8$traj)
# 
# p8 <- ggplot(subset8, aes(x = time, group=traj)) + 
#   geom_line(aes(y = currC,group=traj,colour=traj)) + 
#   geom_line(aes(y = odds-1,group=traj,colour=traj),linetype=2) + 
#   scale_y_continuous(sec.axis = sec_axis(~.+1, name = "Hazard Ratio (dashed lines)")) + 
#   scale_colour_manual(values = c("darkgreen","black","darkviolet","red")) + 
#   labs(y = "Effective Exposure/Hazard (solid lines)",
#        x = "Time (in days)",
#        colour = "Basecase Type") + 
#   theme(legend.position ="none", legend.title = element_blank(), strip.text = element_text(size=18), axis.title.y = element_text(size=14), axis.title.y.right = element_text(size=14),  axis.title.x = element_text(size=14)) + 
#   facet_wrap(~scen,ncol=2)
# p8

subset9<-bind_rows(fourgrp,in450set4g,out450set4g,hf450set4g)
subset9$scen<-factor(subset9$scen)
subset9$traj<-factor(subset9$traj)

p9 <- ggplot(subset9, aes(x = time, group=traj)) + 
  geom_line(aes(y = currC,group=traj,colour=traj)) + 
  geom_line(aes(y = odds-1,group=traj,colour=traj),linetype=2) + 
  scale_y_continuous(sec.axis = sec_axis(~.+1, name = "Hazard Ratio (dashed lines)")) + 
  scale_colour_manual(values = c("darkgreen","black","darkviolet","red")) + 
  labs(y = "Effective Exposure/Hazard (solid lines)",
       x = "Time (in days)",
       colour = "Basecase Type") + theme_minimal() +
  theme(legend.position ="none", legend.title = element_blank(), strip.text = element_text(size=18), axis.title.y = element_text(size=14), axis.title.y.right = element_text(size=14),  axis.title.x = element_text(size=14)) + 
  facet_wrap(~scen,ncol=2)
p9

tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/TwoParamScenPlots2T.tex")
p9
dev.off()
jpeg("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/TwoParamScenPlots2.jpeg")
p9
dev.off()

# - Multivariate Simulations off of BWHS Data ############################
betas<-readRDS(file="C:/Users/Hanna/Dropbox/BU Grad/THESIS/Betas_ForSims.rds")
inme4<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/BWHS_ForSims.csv")
names(inme4)
betas<-c(C.in=log(3),betas)
inme4$C.in<-C1fun.h(thalf=3,dat=inme4)
inme4$Int<-1
cox.covs1<-c("bmi","cholmed","highchol","vigexcat2","vigex34","famhxcvd","menostat1","menostatm","agemenlt45","agemen45t49","agemenmiss","alccurr","alcpast","diabetes","hypertension")
cox.covs3<-c("C.in","Int","age",cox.covs1)
# inme4$C.in<-C1fun.2h(thalf=c(2,7),dat=inme4)$Conc

### CALCULATE THE PREDICTED PROBABILITY AT EVENT FOR EACH SUBJECT AT EACH TIME ####
B=as.matrix(inme4[,cox.covs3])
inme4$prob<-sapply(1:nrow(B), function(s) exp(sum(betas*B[s,]))/(1+exp(sum(betas*B[s,]))))
inme4$pee<-exp(inme4$C.in*log(3))/(1+exp(inme4$C.in*log(3)))

inme4<-inme4[order(inme4$ID,inme4$time),]
keepers2<-sort(unique(inme4$ID[(inme4$time==0 & inme4$switch %in% c(1,3) & inme4$tStart1>10) | inme4$switch==2])) # restrict smokers throughout and study smoking cessators to at least 10 years of prior smoking history at baseline, plus non-smokers throughout
inme.2<-inme4[inme4$ID %in% keepers2,]

ongrp<-sort(unique(inme.2$ID[inme.2$switch==1 & inme.2$time==0 & inme.2$summiss==0]))
nevergrp<-sort(unique(inme.2$ID[inme.2$switch==2 & inme.2$time==0 & inme.2$summiss==0]))
quitgrp<-sort(unique(inme.2$ID[inme.2$switch==3 & inme.2$time==0 & inme.2$summiss==0])) # & inme.2$smoker==0 & inme.2$tStart2<4 & inme.2$age<40
useids<-sort(c(sample(ongrp,5),sample(quitgrp,5)))

inme2<-inme.2[inme.2$ID %in% useids,]
inme2$swatch<-factor(inme2$switch)

inme4$swatch<-factor(inme4$switch,labels=c("Smokers","NonSmokers","Quitters","Initiators","Unstable"))

ongrp<-sort(unique(inme4$ID[inme4$switch==1 & inme4$time==0 & inme4$summiss==0]))
quitgrp<-sort(unique(inme4$ID[inme4$switch==3 & inme4$time==0 & inme4$summiss==0 & inme4$tStart1>10]))
upgrp<-sort(unique(inme4$ID[inme4$switch==4 & inme4$time==0 & inme4$summiss==0]))
vargrp<-sort(unique(inme4$ID[inme4$switch==5 & inme4$time==0 & inme4$summiss==0]))

useup<-sample(upgrp,5)
usequit<-sample(quitgrp,5)
usevar<-sample(vargrp,5)
useon<-sample(ongrp,5)
useids<-c(useon,usequit,useup,usevar)

# ids used on March 28 to make plots 
# useids<-c(47024,87563,95873,125837,149767,160376,163071,186126,190396,196913,274183,284220,303002,312366,314357,318783,337232,350226,367558,370486)

inme2<-inme4[inme4$ID %in% useids,]
take<-c("darkgreen","brown3","darksalmon","cadetblue4","darkgoldenrod4","black","deeppink4","cyan3","coral2","blueviolet","deeppink","darkslategrey","chartreuse4","blue4","bisque4","darkorange2","red","blue","darkviolet","cornflowerblue")
for(i in 1:20){
  inme2$ID2[inme2$ID==useids[i]]<-i
}
inme2$ID2<-factor(inme2$ID2)
inme2$ID<-factor(inme2$ID)


p <- ggplot(inme2, aes(x = time, group=ID2)) + 
  geom_line(aes(y = C.in,group=ID2,colour=ID2)) + 
  labs(y = "Effective Exposure",
              x = "Time (in years)") + 
  scale_colour_manual(values = take) + theme_minimal() +
  theme(legend.position ="none", legend.title = element_blank(), strip.text = element_text(size=14), axis.title.y = element_text(size=14), axis.title.x = element_text(size=14)) + 
  facet_wrap(~swatch,ncol=2)
p

tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/BWHSTrajectoriesT.tex")
p
dev.off()
pdf("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/BWHSTrajectoriesPDF.pdf")
p
dev.off()
jpeg("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/BWHSTrajectories.jpeg")
p
dev.off()


######################################################

# ## Differences between Estimated Betas, True Betas, and Input Betas ######
# 
# BC1tdiff.opee<-data.frame(diff=sapply(1:length(unique(fullres2[[1]]$sim)), function(t) fullres2[[1]]$Beta1.Est[fullres2[[1]]$sim==t & fullres2[[1]]$estalgo=="1param"]-fullres2[[1]]$Beta1.Est[fullres2[[1]]$sim==t & fullres2[[1]]$estalgo=="trueEE"]),group="True Beta",estalgo="OPEE")
# BC1tdiff.tpee<-data.frame(diff=sapply(1:length(unique(fullres2[[1]]$sim)), function(t) fullres2[[1]]$Beta1.Est[fullres2[[1]]$sim==t & fullres2[[1]]$estalgo=="2param"]-fullres2[[1]]$Beta1.Est[fullres2[[1]]$sim==t & fullres2[[1]]$estalgo=="trueEE"]),group="True Beta",estalgo="TPEE")
# BC1indiff.opee<-data.frame(diff=sapply(1:length(unique(fullres2[[1]]$sim)), function(t) fullres2[[1]]$Beta1.Est[fullres2[[1]]$sim==t & fullres2[[1]]$estalgo=="1param"]-log(1.5)),group="Simulated Beta",estalgo="OPEE")
# BC1indiff.tpee<-data.frame(diff=sapply(1:length(unique(fullres2[[1]]$sim)), function(t) fullres2[[1]]$Beta1.Est[fullres2[[1]]$sim==t & fullres2[[1]]$estalgo=="2param"]-log(1.5)),group="Simulated Beta",estalgo="TPEE")
# 
# BC1tdiff.opee2<-data.frame(diff=sapply(1:length(unique(fullres2[[1]]$sim)), function(t) fullres2[[1]]$Ratio[fullres2[[1]]$sim==t & fullres2[[1]]$estalgo=="1param"]-fullres2[[1]]$Ratio[fullres2[[1]]$sim==t & fullres2[[1]]$estalgo=="trueEE"]),group="True Ratio",estalgo="OPEE")
# BC1tdiff.tpee2<-data.frame(diff=sapply(1:length(unique(fullres2[[1]]$sim)), function(t) fullres2[[1]]$Ratio[fullres2[[1]]$sim==t & fullres2[[1]]$estalgo=="2param"]-fullres2[[1]]$Ratio[fullres2[[1]]$sim==t & fullres2[[1]]$estalgo=="trueEE"]),group="True Ratio",estalgo="TPEE")
# BC1indiff.opee2<-data.frame(diff=sapply(1:length(unique(fullres2[[1]]$sim)), function(t) fullres2[[1]]$Ratio[fullres2[[1]]$sim==t & fullres2[[1]]$estalgo=="1param"]-1.5),group="Simulated Ratio",estalgo="OPEE")
# BC1indiff.tpee2<-data.frame(diff=sapply(1:length(unique(fullres2[[1]]$sim)), function(t) fullres2[[1]]$Ratio[fullres2[[1]]$sim==t & fullres2[[1]]$estalgo=="2param"]-1.5),group="Simulated Ratio",estalgo="TPEE")
# 
# df<-as.data.frame(rbind(BC1indiff.opee,BC1tdiff.opee))
# 
# ### OUTPUT COMPARISON OF BIAS USING THE TRUE VS. SIMULATED BETA IN THE BASECASE SCENARIO ##################
# tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/BetaBiases_BC1OPEE.tex")
# ggplot(df) + geom_histogram(aes(x=diff, fill=group),colour="grey30",alpha=0.5,bins=25,position="identity") + labs(title="Bias in the Beta Estimates from OPEE",x="Difference",y="Frequency", fill="Compared to")
# dev.off()

######################################################
# SENSITIVITY ANALYSES  #########################################

## INTERVAL-BASED ANALYSES #############################

BC1int<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Basecase1_Pooled.csv",header=T)
BC1int1<-BC1int[BC1int$intlen==1,]
BC1int10<-BC1int[BC1int$intlen==10,]
BC1int50<-BC1int[BC1int$intlen==50,]
BC1int100<-BC1int[BC1int$intlen==100,]
BC1int300<-BC1int[BC1int$intlen==300,]
BC1int900<-BC1int[BC1int$intlen==900,]
BC1int1$scen<-c("int1")
BC1int10$scen<-c("int10")
BC1int50$scen<-c("int50")
BC1int100$scen<-c("int100")
BC1int300$scen<-c("int300")
BC1int900$scen<-c("int900")

intres<-list(BC1int10=BC1int10,BC1int50=BC1int50,BC1int100=BC1int100,BC1int300=BC1int300,BC1int900=BC1int900)
intlen.nm<-c("10","50","100","300","900")
full.opee.int<-bind_rows(lapply(1:length(intres), function(q) opeeintres(intres[[q]],namer=intlen.nm[q])))
full.tpee.int<-bind_rows(lapply(1:length(intres), function(q) tpeeintres(intres[[q]],namer=intlen.nm[q])))
full.oth.int<-bind_rows(lapply(1:length(intres), function(q) othintres(intres[[q]],namer=intlen.nm[q])))

# full.oth.int<-na.omit(full.oth.int)

# OUTPUT - OPEE Results for Interval Analyses #####
print(xtable(full.opee.int,caption=c("Interval-Based OPEE Results (file=tab:SimsIntOPEE)","Interval-Based OPEE Results"),label=c("tab:SimsIntOPEE"),type="latex"),include.rownames=FALSE,file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsIntOPEE.tex",caption.placement="top",floating=TRUE,floating.environment="sidewaystable")

# OUTPUT - TPEE Results for Interval Analyses #####
print(xtable(full.tpee.int,caption=c("Interval-Based TPEE Results (file=tab:SimsIntTPEE)","Interval-Based TPEE Results"),label=c("tab:SimsIntTPEE"),type="latex"),include.rownames=FALSE,file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsIntTPEE.tex",caption.placement="top",floating=TRUE,floating.environment="sidewaystable")

# OUTPUT - Standard Results for Interval Analyses #####
print(xtable(full.oth.int,caption=c("Interval-Based Standard Metrics Results (file=tab:SimsIntStandard)","Interval-Based Standard Metrics Results"),label=c("tab:SimsIntStandard"),type="latex"),include.rownames=FALSE,file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/SimsIntStandard.tex",caption.placement="top",floating=TRUE,floating.environment="sidewaystable")

int10aic<-intaic(dat=BC1int10)
int50aic<-intaic(dat=BC1int50)
int100aic<-intaic(dat=BC1int100)
int300aic<-intaic(dat=BC1int300)
int900aic<-intaic(dat=BC1int900)


### DOSE MODS - Results Comparing the Binary and Dose-Level OPEE/TPEE ######
doseres<-fullres[fullres$scen=="DoseMods",]
doseres2<-split.data.frame(doseres,doseres$sim)

tapply(doseres$Ratio,doseres$estalgo,mean,na.rm=T)
tapply(doseres$Half.in,doseres$estalgo,mean,na.rm=T)
tapply(doseres$Half.out,doseres$estalgo,mean,na.rm=T)
tapply(doseres$CP.inh,doseres$estalgo,mean,na.rm=T)
tapply(doseres$CP.outh,doseres$estalgo,mean,na.rm=T)
tapply(doseres$CP.rat,doseres$estalgo,mean,na.rm=T)

minAIC<-sapply(1:length(doseres2), function(q) doseres2[[q]][which.min(doseres2[[q]][,c("AIC")]),c("estalgo")])
table(factor(minAIC))

doseres3<-doseres[!(doseres$estalgo %in% c("1param","2param","trueEE")),]
doseres4<-split.data.frame(doseres3,doseres3$sim)

minAIC2<-sapply(1:length(doseres4), function(q) doseres4[[q]][which.min(doseres4[[q]][,c("AIC")]),c("estalgo")])
table(factor(minAIC2))

### Null HR Mods - Comparing the Fixed Half Results to OPEE/TPEE/TrueEE etc ####
or1res<-fullres[fullres$scen=="HR1",]
or1res$diff3a<-(or1res$Ratio-or1res$rat)/or1res$rat
pbiasor1<-tapply(or1res$diff3a*100,or1res$estalgo,mean)
pbiasor1<-pbiasor1[c("CatModDown","CatModUp","DoseMod","EverMod","FixHalf:1","FixHalf:10","FixHalf:100","FixHalf:1000")]

or1res2<-split.data.frame(or1res,or1res$sim)

tapply(or1res$Ratio,or1res$estalgo,mean,na.rm=T)

minAIC<-sapply(1:length(or1res2), function(q) or1res2[[q]][which.min(or1res2[[q]][,c("AIC")]),c("estalgo")])
table(factor(minAIC))

or1res3<-or1res[!(or1res$estalgo %in% c("1param","2param","1paramBin","2paramBin","trueEE")),]
or1res4<-split.data.frame(or1res3,or1res3$sim)

minAIC2<-sapply(1:length(or1res4), function(q) or1res4[[q]][which.min(or1res4[[q]][,c("AIC")]),c("estalgo")])
table(factor(minAIC2))

AIC.HR1.tab<-table(factor(minAIC2,levels=c("CatModDown","DoseMod","EverMod","FixHalf:1","FixHalf:10","FixHalf:100","FixHalf:1000")))
AIC.HR1.tab

meanHR1.Rat<-tapply(or1res3$Ratio,or1res3$estalgo,mean,na.rm=T)
meanHR1.Rat<-meanHR1.Rat[c("CatModDown","CatModUp","DoseMod","EverMod","FixHalf:1","FixHalf:10","FixHalf:100","FixHalf:1000")]
meanHR1.Rat

### HR 1.1 Mods - Comparing the Fixed Half Results to OPEE/TPEE/TrueEE etc ####
or10pres<-fullres[fullres$scen=="HR10p",]
or10pres$diff3a<-(or10pres$Ratio-or10pres$rat)/or10pres$rat
pbiasor10p<-tapply(or10pres$diff3a*100,or10pres$estalgo,mean)
pbiasor10p<-pbiasor10p[c("CatModDown","CatModUp","DoseMod","EverMod","FixHalf:1","FixHalf:10","FixHalf:100","FixHalf:1000")]

or10pres2<-split.data.frame(or10pres,or10pres$sim)

tapply(or10pres$Ratio[or10pres$excl!=1],or10pres$estalgo[or10pres$excl!=1],mean,na.rm=T)
tapply(or10pres$Ratio,or10pres$estalgo,mean,na.rm=T)

minAIC<-sapply(1:length(or10pres2), function(q) or10pres2[[q]][which.min(or10pres2[[q]][,c("AIC")]),c("estalgo")])
table(factor(minAIC))

or10pres3<-or10pres[!(or10pres$estalgo %in% c("1param","2param","1paramBin","2paramBin","trueEE")),]
or10pres4<-split.data.frame(or10pres3,or10pres3$sim)

minAIC2<-sapply(1:length(or10pres4), function(q) or10pres4[[q]][which.min(or10pres4[[q]][,c("AIC")]),c("estalgo")])
table(factor(minAIC2))

AIC.HR10p.tab<-table(factor(minAIC2,levels=c("CatModDown","DoseMod","EverMod","FixHalf:1","FixHalf:10","FixHalf:100","FixHalf:1000")))
AIC.HR10p.tab

meanHR10p.Rat<-tapply(or10pres3$Ratio,or10pres3$estalgo,mean,na.rm=T)
meanHR10p.Rat<-meanHR10p.Rat[c("CatModDown","CatModUp","DoseMod","EverMod","FixHalf:1","FixHalf:10","FixHalf:100","FixHalf:1000")]
meanHR10p.Rat

### HR 1.2 Mods - Comparing the Fixed Half Results to OPEE/TPEE/TrueEE etc ####
or20pres<-fullres[fullres$scen=="HR20p",]
or20pres$diff3a<-(or20pres$Ratio-or20pres$rat)/or20pres$rat
pbiasor20p<-tapply(or20pres$diff3a*100,or20pres$estalgo,mean)
pbiasor20p<-pbiasor20p[c("CatModDown","CatModUp","DoseMod","EverMod","FixHalf:1","FixHalf:10","FixHalf:100","FixHalf:1000")]

or20pres2<-split.data.frame(or20pres,or20pres$sim)

format(tapply(or20pres$Ratio[or20pres$excl!=1],or20pres$estalgo[or20pres$excl!=1],mean,na.rm=T),digits=4,scientific=F)
tapply(or20pres$Ratio,or20pres$estalgo,mean,na.rm=T)

minAIC<-sapply(1:length(or20pres2), function(q) or20pres2[[q]][which.min(or20pres2[[q]][,c("AIC")]),c("estalgo")])
table(factor(minAIC))

or20pres3<-or20pres[!(or20pres$estalgo %in% c("1param","2param","1paramBin","2paramBin","trueEE")),]
or20pres4<-split.data.frame(or20pres3,or20pres3$sim)

minAIC2<-sapply(1:length(or20pres4), function(q) or20pres4[[q]][which.min(or20pres4[[q]][,c("AIC")]),c("estalgo")])
table(factor(minAIC2))

AIC.or20p.tab<-table(factor(minAIC2,levels=c("CatModDown","DoseMod","EverMod","FixHalf:1","FixHalf:10","FixHalf:100","FixHalf:1000")))
AIC.or20p.tab

meanor20p.Rat<-tapply(or20pres3$Ratio,or20pres3$estalgo,mean,na.rm=T)
meanor20p.Rat<-meanor20p.Rat[c("CatModDown","CatModUp","DoseMod","EverMod","FixHalf:1","FixHalf:10","FixHalf:100","FixHalf:1000")]
meanor20p.Rat


## OUTPUT - FIXED HALF-LIFE RESULTS TABLE ###################
AICfixed<-rbind(AIC.HR1.tab,AIC.HR10p.tab,AIC.or20p.tab)
AICfixed<-cbind(AICfixed[,1],AICfixed)
colnames(AICfixed)<-c("CatModDown","CatModUp","DoseMod","EverMod","Fix1","Fix10","Fix100","Fix1k")
AICfixed<-cbind(Param=c("N AIC"),AICfixed)
AICfixed<-cbind(Scen=c("nullHR","HR10p","HR20p"),AICfixed)

Ratfixed<-rbind(meanHR1.Rat,meanHR10p.Rat,meanor20p.Rat)
fixHR<-lapply(1:length(Ratfixed[1,]), function(q) sapply(1:length(Ratfixed[,q]), function(c) fmtconvert(Ratfixed[c,q],2)))
Ratfixed<-do.call(cbind,fixHR)
colnames(Ratfixed)<-c("CatModDown","CatModUp","DoseMod","EverMod","Fix1","Fix10","Fix100","Fix1k")
Ratfixed<-cbind(Param=c("Mean"),Ratfixed)
Ratfixed<-cbind(Scen=c("nullHR","HR10p","HR20p"),Ratfixed)

biasfixed<-rbind(pbiasor1,pbiasor10p,pbiasor20p)
fixbias<-lapply(1:length(biasfixed[1,]), function(q) sapply(1:length(biasfixed[,q]), function(c) fmtconvert(biasfixed[c,q],4)))
biasfixed<-do.call(cbind,fixbias)
colnames(biasfixed)<-c("CatModDown","CatModUp","DoseMod","EverMod","Fix1","Fix10","Fix100","Fix1k")
biasfixed<-cbind(Param=c("\\%  Bias"),biasfixed)
biasfixed<-cbind(Scen=c("nullHR","HR10p","HR20p"),biasfixed)

fullfix<-rbind(Ratfixed,biasfixed,AICfixed)
rownames(fullfix)<-NULL
fullfix2<-fullfix[c(which(fullfix[,1]=="nullHR"),which(fullfix[,1]=="HR10p"),which(fullfix[,1]=="HR20p")),]

print(xtable(fullfix2,label="tab:NullFixHR",caption=c("Conventional vs. Fixed Half-Life Models in Null and Nearly Null HR Scenarios (tab:NullFixHR)","Conventional vs. Fixed Half-Life Models in Null and Nearly Null HR Scenarios"),type="latex"),include.rownames=FALSE,file="C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/NullFixHR.tex",caption.placement="top",floating=TRUE,floating.environment="table")

######################################################
## INITIALIZATION IN BASECASE SCENARIO ###############

######################################################

######################################################

## Hazard Ratio vs. Effective Exposure By Time in Basecase Dosing #############
# Chapter 2 Interpretation Paradigm figure

base1.up<-ScenSpec(half=5.85,st.dose=1,baser=0.1,OR=2.63,Cp.vec=1,ts.vec=0,tf.vec=20,intlen=1,studyt=20)
base1.down<-ScenSpec(half=5.85,st.dose=1,baser=0.1,OR=2.63,Cp.vec=1,ts.vec=-30,tf.vec=0,intlen=1,studyt=20)
base1.up$odds<-exp(base1.up$currC*log(2.63))
base1.down$odds<-exp(base1.down$currC*log(2.63))
base1.up2<-ScenSpec(half=5.85,st.dose=1,baser=0.1,OR=2.63,Cp.vec=2,ts.vec=0,tf.vec=20,intlen=1,studyt=20)
base1.up2$odds<-exp(base1.up2$currC*log(2.63))
base1.down2<-ScenSpec(half=5.85,st.dose=1,baser=0.1,OR=2.63,Cp.vec=2,ts.vec=-30,tf.vec=0,intlen=1,studyt=20)
base1.down2$odds<-exp(base1.down2$currC*log(2.63))
base1.down$scen<-"base1.down"
base1.down2$scen<-"base1.down2"
base1.up$scen<-"base1.up"
base1.up2$scen<-"base1.up2"
oldfullset<-bind_rows(base1.down,base1.down2)


fullset<-bind_rows(base1.up,base1.up2,base1.down,base1.down2)
fullset$up<-ifelse(fullset$scen %in% c("base1.up","base1.up2"),1,0)
fullset$up<-factor(fullset$up,labels=c("Down","Up"))
subset<-fullset[fullset$up=="Down",]

## OUTPUT PLOT FOR INTERPRETATION PARADIGM SECTION #################
p1<-data.frame(time=4.1256855,currC=0.5958011,odds=0.7791399,scen="base1.down2",up="Down")
p2<-data.frame(time=2.9295094,currC=1.3730434,odds=2.7723978,scen="base1.down2",up="Down")
p3<-data.frame(time=5.85,currC=0.9714072,odds=1.5582798,scen="base1.down2",up="Down")
p3b<-data.frame(time=0,currC=1.9428144,odds=5.5447956,scen="base1.down2",up="Down")
# p4<-data.frame(time=5.85,currC=1,odds=1.621727,scen="base1.up2",up="Up")
# p5<-data.frame(time=5.85,currC=0.9393351,odds=1.5582798,scen="base1.up",up="Up")
p <- ggplot(subset, aes(x = time, group=scen)) + 
    geom_line(aes(y = currC,group=scen,colour=scen)) + 
    geom_line(aes(y = odds-1,group=scen,colour=scen),linetype=2)  +
    scale_y_continuous(limits=c(0,6),sec.axis = sec_axis(~.+1, name = "Hazard Ratio (dashed lines)")) + 
    scale_colour_manual(values = c("blue","orangered","red","darkgreen")) + 
    labs(y = "Effective Exposure (solid lines)",x = "Time (in years)",colour = "Basecase Type") + 
  theme_bw() + 
    theme(legend.position ="none", legend.title = element_blank(), strip.text = element_text(size=14), axis.title.y = element_text(size=12), axis.title.y.right = element_text(size=12),  axis.title.x = element_text(size=12)) + 
  geom_point(data = p1,aes(x=time,y=odds), colour="dodgerblue2",shape=17,size=2) +
  # geom_vline(data=p1,aes(xintercept=time),linetype="dotted",colour="dodgerblue2",lwd=1)  + 
  geom_point(data = p2,aes(x=time,y=odds), colour="firebrick4",fill="firebrick4",shape=23,size=2) + 
  # geom_vline(data=p2,aes(xintercept=time),linetype="dotted",colour="firebrick4",lwd=1) + 
  annotate("rect", xmin = p2$time-0.5, xmax = p2$time+0.5, ymin = p2$odds-0.15, ymax = p2$odds+0.15, colour = "firebrick4",fill="firebrick4",alpha=0.2) + 
  annotate("rect", xmin = p1$time-0.5, xmax = p1$time+0.5, ymin = p1$odds-0.15, ymax = p1$odds+0.15, colour = "dodgerblue2",fill="dodgerblue2",alpha=0.2) + 
  geom_point(data=p3,aes(x=time,y=odds),colour="grey30",shape=22,size=2,fill="grey30") + 
  geom_point(data=p3b,aes(x=time,y=odds),colour="grey30",shape=22,size=2,fill="grey30") + 
  geom_hline(data=p3,aes(yintercept=odds),colour="grey30") +
  annotate("text", x = 3, y = 5.55, label = "HR=6.5, time=0",size=4) +
  annotate("text", x = 6.5, y = 2.8, label = "HR=3.78, time=2.93", size=4)+
  annotate("text", x = 3, y = 0, label = "HR=1.78, time=4.13", size=4)+
  annotate("text", x = 9, y = 1.8, label = "HR=2.6, time=5.85", size=4)+
  annotate("segment", x = 3,xend=p1$time-0.5, y = 0.1,yend=0.5)
  # geom_vline(data=p3,aes(xintercept=time),colour="grey30") + 
  # geom_hline(data=p4,aes(yintercept=odds),colour="grey30") + 
  # geom_vline(data=p4,aes(xintercept=time),colour="grey30") + 
  # geom_hline(data=p5,aes(yintercept=odds),colour="grey30",linetype=4)

  p
  
tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/InterpretationPlot2.tex")
p
dev.off()

jpeg("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/InterpretationPlot2.jpeg")
p
dev.off()


######################################################


####   FAILURE SURFACE AND CONTOUR PLOTS ####################

# Contour and 3D Surface Plots for Failure in Simulation 200 of Base Case Scenario ###############
vsimple<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/BC1_sim200PLL.csv", header=T)

xes<-sort(unique(vsimple$hin))
ohs<-sort(unique(vsimple$hout))
g<-expand.grid(hout=ohs,hin=xes)
# Must be sorted correctly
vsimple<-vsimple[order(vsimple$hin,vsimple$hout),]
# Packs/day for full covar in simple sample
g$loglik<-vsimple$logLik[vsimple$hin==g$hin & vsimple$hout==g$hout]
z.matrix<-matrix(g$loglik, nrow=length(xes))
g[which.max(g$loglik),]
which.max(z.matrix)

# Joint confidence bounds
llim.90j <- max(vsimple$logLik)-(qchisq(.90,2)/2)
llim.95j <- max(vsimple$logLik)-(qchisq(.95,2)/2)
llim.99j <- max(vsimple$logLik)-(qchisq(.99,2)/2)

# Make the surface at the 95% joint CI
z2<-matrix(rep(llim.95j,160000),ncol=400)

y_temp<-list(
  showgrid=T,
  zeroline=T,
  nticks=10,
  showline=T,
  title="Half-out")
x_temp<-list(
  showgrid=T,
  zeroline=T,
  nticks=10,
  showline=T,
  title="Half-in")
z_temp<-list(
  showgrid=T,
  zeroline=T,
  nticks=10,
  showline=T,
  title="",
  showticklabels=F,
  showlegend=F)

# z3<-data.frame(x=7.5,y=6.25,z=seq(-15960,-15900,10))
p3<-plot_ly(x=xes,y=xes,z=z.matrix,type="surface") %>%
  add_surface(z = ~z2, opacity=0.7, showlegend=FALSE) %>% 
  # add_trace(x=z3$x,y=z3$y,z=z3$z) %>%
  layout(title="Profile Log-Likelihood Surface for Base Case sim 200",showlegend=FALSE,scene = list(xaxis=x_temp,yaxis=y_temp,zaxis=z_temp,camera = list(eye = list(x = -0.5, y = -3.5, z = 1.25))))
p3

contour(xes,xes,z.matrix, xlab="half.in", ylab="half.out", levels=c(llim.90j,llim.95j,llim.99j), lty=c(3,2,1), col=c("grey80",1,"grey50"), lwd=c(2,2,2))

onep<-vsimple[vsimple$hin==vsimple$hout,]
max1p<-onep$hin[onep$logLik==max(onep$logLik)]

xes<-sort(unique(vsimple$hin))
check1<-split.data.frame(vsimple,vsimple$hin)
checkin<-do.call(rbind,lapply(1:length(xes), function(t) check1[[t]][which.max(check1[[t]]$logLik),]))
check2<-split.data.frame(vsimple,vsimple$hout)
checkout<-do.call(rbind,lapply(1:length(xes), function(t) check2[[t]][which.max(check2[[t]]$logLik),]))
rm(check1,check2)

points(90,10, pch=16, col="darkgoldenrod", cex=1.5)
points(vsimple$hin[which.max(vsimple$logLik)],vsimple$hout[which.max(vsimple$logLik)], pch=16, col=2, cex=1.5)
legend('topright', c('99% joint CI contour','95% joint CI contour','90% joint CI contour','Half Estimate: 1-param Algo','Half Estimates: 2-param PLL','True 1-param Half','Profile Likelihood for incline','Profile Likelihood for decline'), lty=c(3,2,1,NA,NA,NA,1,1), col=c("grey80",1,"grey50",3,2,"darkgoldenrod","deeppink","blue"), lwd=c(2,2,2,NA,NA,NA,1,1), pch=c(NA,NA,NA,16,16,16,NA,NA), bty='n', cex=.8,bg='white')
lines(checkin$hout~checkin$hin,col="deeppink")
lines(checkout$hout~checkout$hin,col="blue")
points(max1p,max1p, pch=16, col=3, cex=1.5)
title(paste0("PLL Contours Base Case Simulation: ",200))

# Contour and 3D Surface Plots for Failure in Simulation 56 of 4-group Out10 Scenario ###############
vsimple<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Out10_4GPLL_sim56.csv", header=T)

xes<-sort(unique(vsimple$hin))
ohs<-sort(unique(vsimple$hout))
g<-expand.grid(hout=ohs,hin=xes)
# Must be sorted correctly
vsimple<-vsimple[order(vsimple$hin,vsimple$hout),]
# Packs/day for full covar in simple sample
g$loglik<-vsimple$logLik[vsimple$hin==g$hin & vsimple$hout==g$hout]
z.matrix<-matrix(g$loglik, nrow=length(xes))
g[which.max(g$loglik),]
which.max(z.matrix)

# Joint confidence bounds
llim.90j <- max(vsimple$logLik)-(qchisq(.90,2)/2)
llim.95j <- max(vsimple$logLik)-(qchisq(.95,2)/2)
llim.99j <- max(vsimple$logLik)-(qchisq(.99,2)/2)

# Make the surface at the 95% joint CI
z2<-matrix(rep(llim.95j,160000),ncol=400)

y_temp<-list(
  showgrid=T,
  zeroline=T,
  nticks=10,
  showline=T,
  title="Half-out")
x_temp<-list(
  showgrid=T,
  zeroline=T,
  nticks=10,
  showline=T,
  title="Half-in")
z_temp<-list(
  showgrid=T,
  zeroline=T,
  nticks=10,
  showline=T,
  title="",
  showticklabels=F,
  showlegend=F)

# z3<-data.frame(x=7.5,y=6.25,z=seq(-15960,-15900,10))
p3<-plot_ly(x=xes,y=xes,z=z.matrix,type="surface") %>%
  add_surface(z = ~z2, opacity=0.7, showlegend=FALSE) %>% 
  # add_trace(x=z3$x,y=z3$y,z=z3$z) %>%
  layout(title="Profile Log-Likelihood Surface for Out10.4G sim 56",showlegend=FALSE,scene = list(xaxis=x_temp,yaxis=y_temp,zaxis=z_temp,camera = list(eye = list(x = -0.5, y = -3.5, z = 1.25))))
p3

dat<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/Out10_4GPLL_sim56.csv")
dat$hout<-as.numeric(dat$hout)
dat$hin<-as.numeric(dat$hin)
rownames(dat)<-NULL
dat<-dat[order(dat$hout,dat$hin),]
hpll<-seq(2,900,2)
g<-expand.grid(hin=hpll, hout=hpll)
g$z<-dat$logLik[dat$hin==g$hin & dat$hout==g$hout]
z.matrix<-matrix(g$z, nrow=length(hpll))

#limits for joint profile likelihood CI
lower.limit1a <- max(dat$logLik)-(qchisq(.90,2)/2)
lower.limit1b <- max(dat$logLik)-(qchisq(.95,2)/2)
lower.limit1c <- max(dat$logLik)-(qchisq(.99,2)/2)

contour(hpll,hpll,z.matrix, xlab="half.in", ylab="half.out", levels=c(lower.limit1c,lower.limit1b,lower.limit1a), lty=c(3,2,1), col=c("grey80",1,"grey50"), lwd=c(2,2,2))

onep<-dat[dat$hin==dat$hout,]
max1p<-onep$hin[onep$logLik==max(onep$logLik)]

xes<-sort(unique(dat$hin))
check1<-split.data.frame(dat,dat$hin)
checkin<-do.call(rbind,lapply(1:length(xes), function(t) check1[[t]][which.max(check1[[t]]$logLik),]))
check2<-split.data.frame(dat,dat$hout)
checkout<-do.call(rbind,lapply(1:length(xes), function(t) check2[[t]][which.max(check2[[t]]$logLik),]))
rm(check1,check2)

points(90,10, pch=16, col="darkgoldenrod", cex=1.5)
points(dat$hin[which.max(dat$logLik)],dat$hout[which.max(dat$logLik)], pch=16, col=2, cex=1.5)
legend('topright', c('99% joint CI contour','95% joint CI contour','90% joint CI contour','Half Estimate: 1-param Algo','Half Estimates: 2-param PLL','True 1-param Half','Profile Likelihood for incline','Profile Likelihood for decline'), lty=c(3,2,1,NA,NA,NA,1,1), col=c("grey80",1,"grey50",3,2,"darkgoldenrod","deeppink","blue"), lwd=c(2,2,2,NA,NA,NA,1,1), pch=c(NA,NA,NA,16,16,16,NA,NA), bty='n', cex=.8,bg='white')
lines(checkin$hout~checkin$hin,col="deeppink")
lines(checkout$hout~checkout$hin,col="blue")
points(max1p,max1p, pch=16, col=3, cex=1.5)
title(paste0("PLL Contours Out10 Simulation: ",56))

# Contour and 3D Surface Plots for Failure in Simulation 541 of 1,000 Subjects Scenario ###############
vsimple<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/N1k_PLL_sim541.csv", header=T)

xes<-sort(unique(vsimple$hin))
ohs<-sort(unique(vsimple$hout))
xes<-xes[xes>=0]
ohs<-ohs[ohs>=0]

g<-expand.grid(hout=ohs,hin=xes)
# Must be sorted correctly
vsimple<-vsimple[order(vsimple$hin,vsimple$hout),]
# Packs/day for full covar in simple sample
vsim2<-vsimple[vsimple$hin>=0 & vsimple$hout>=0,]
g$loglik<-vsim2$logLik[vsim2$hin==g$hin & vsim2$hout==g$hout]
z.matrix<-matrix(g$loglik, nrow=length(xes))
g[which.max(g$loglik),]
which.max(z.matrix)

# Joint confidence bounds
llim.90j <- max(vsim2$logLik)-(qchisq(.90,2)/2)
llim.95j <- max(vsim2$logLik)-(qchisq(.95,2)/2)
llim.99j <- max(vsim2$logLik)-(qchisq(.99,2)/2)

# Make the surface at the 95% joint CI
z2<-matrix(rep(llim.95j,length(xes)**2),ncol=length(xes))

y_temp<-list(
  showgrid=T,
  zeroline=T,
  nticks=10,
  showline=T,
  title="Half-out")
x_temp<-list(
  showgrid=T,
  zeroline=T,
  nticks=10,
  showline=T,
  title="Half-in")
z_temp<-list(
  showgrid=T,
  zeroline=T,
  nticks=10,
  showline=T,
  title="",
  showticklabels=F,
  showlegend=F)

p3<-plot_ly(x=xes,y=xes,z=z.matrix,type="surface") %>%
  add_surface(z = ~z2, opacity=0.7, showlegend=FALSE) %>% 
  # add_trace(x=z3$x,y=z3$y,z=z3$z) %>%
  layout(title="Profile Log-Likelihood Surface for N1k sim 541",showlegend=FALSE,scene = list(xaxis=x_temp,yaxis=y_temp,zaxis=z_temp,camera = list(eye = list(x = -0.5, y = -3.5, z = 1.25))))
p3


######################################################

######################################################



####   PROSPECTUS PLOTS ####################

## OPEE by different half-lives ######

half.vals<-c(10,90,450,1000)
scens<-lapply(1:length(half.vals), function(t) data.frame(cbind(scen=half.vals[t],ScenSpec2(half=half.vals[t],Cp.vec=c(1,0),ts.vec=c(0,900),tf.vec=c(900,1800),studyt=1800))))
scen<-bind_rows(scens)
scen$scen<-factor(scen$scen,labels = c("10","90","450","1000"))

p <- ggplot(scen, aes(x = time, group=scen)) +
        geom_line(aes(y = currC,group=scen,colour=scen)) +
        labs(y = "Effective Exposure",  
             x = "Time (in days)", colour="Half-Life (days)")  +
        scale_colour_manual(values = c("darkorchid4","red","darkgreen","blue")) +
        theme_bw() +
  theme(axis.title.y = element_text(vjust=2),
        axis.title.x = element_text(vjust=1),
        axis.title = element_text(size = rel(1.2)),
        axis.text = element_text(size = rel(1)),
        legend.position =c(0.8,0.7),
        legend.text=element_text(size=rel(1)),
        plot.title=element_text(size = rel(1),vjust=0,hjust=0.5))
p
tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/OPEE_CompareHalf.tex")
p 
dev.off()
tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/OPEE_CompareHalf2.tex")
p +  scale_y_continuous(limits=c(0,1),breaks=seq(0,1,0.1),expand=c(0,0.025)) +
  scale_x_continuous(limits=c(0,1800),breaks=c(10,90,450,900,1350,1800),expand=c(0,20))
dev.off()


## TPEE vs. OPEE ######

lead<-ScenSpec2(half=c(90,9000),st.dose=1,baser=0.1,OR=1.5,struct=0,Cp.vec=c(1,0),ts.vec=c(0,180),tf.vec=c(180,1000),intlen=1,studyt=NULL)
lead2<-ScenSpec2(half=c(90,90),st.dose=1,baser=0.1,OR=1.5,struct=0,Cp.vec=c(1,0),ts.vec=c(0,180),tf.vec=c(180,1000),intlen=1,studyt=NULL)
leadall<-bind_rows(cbind(lead2,scen=1),cbind(lead,scen=2))
leadall$scen<-factor(leadall$scen,labels=c("OPEE","TPEE"))
p <- ggplot(leadall, aes(x = time, group=scen)) +
  geom_line(aes(y = currC,group=scen,colour=scen),size=rel(1)) +
  scale_y_continuous(limits=c(0,1),breaks=seq(0,1,0.2),expand=c(0,0))+
  labs(y = "Effective Exposure", x = "Time (in days)", colour="") +
  theme_bw()+
  theme(legend.position =c(0.8,0.5),
        axis.title.x = element_text(vjust=1),
        axis.text = element_text(size=rel(1.5)),
        axis.title = element_text(size = rel(1.75),face="bold"),
        plot.title=element_text(hjust=0.5,size=rel(2),face="bold"),
        legend.text=element_text(size=rel(2)))
p
tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/OPEEvsTPEE.tex")
p
dev.off()

#OLD

# get the range for the x and y axis 
  xrange <- range(leadall[,"time"]) 
  yrange <- range(leadall[,"currC"]) 
  plot(xrange,yrange,type="n",xlab="Time (in days)",ylab="Effective Exposure") 
    vals<-levels(as.factor(leadall[,"sim"]))
    ntrees<-nlevels(as.factor(leadall[,"sim"]))
    # set up the plot 
    colors <- c("blue","red") 
    linetype <- c(1:ntrees) 
    # add lines 
    for (i in 1:ntrees) { 
      bc=vals[i]
      if(is.numeric(leadall[,"sim"])) {
        tree <- leadall[round(leadall[,"sim"],2)==bc,]
      } else {
        tree <- leadall[as.factor(leadall[,"sim"])==bc,] 
      }
      tree<-tree[with(tree, order(tree[,"time"])),]
      lines(tree[,"time"], tree[,"currC"], type="l", lwd=1,lty=linetype[i], col=colors[i]) 
    } 
    # add a legend 
    legend("right", inset=c(-0.01,0), bty="n",vals, cex=0.8, col=colors,lty=linetype, title=gtite)
  title(main="Comparison of Effective Exposure Over Time \n By Number of Lag Parameters")

  
## Multiple dosing ######
  
  scen.multi<-ScenSpec(half=90, Cp.vec=c(2,1,2),ts.vec=c(0,300,900), tf.vec=c(300,900,1200),studyt=1200,OR=1.5); scen.multi$OR<-exp(scen.multi$currC*log(1.5))
  
  scen1<-ScenSpec(half=90, Cp.vec=c(2),ts.vec=c(0),tf.vec=c(300),studyt=1200,OR=1.5); scen1$OR<-exp(scen1$currC*log(1.5))
  
  scen2<-ScenSpec(half=90, Cp.vec=c(1),ts.vec=c(300),tf.vec=c(900),studyt=1200,OR=1.5); scen2$OR<-exp(scen2$currC*log(1.5))
  
  scen3<-ScenSpec(half=90, Cp.vec=c(2),ts.vec=c(900),tf.vec=c(1200),studyt=1200,OR=1.5); scen3$OR<-exp(scen3$currC*log(1.5))
  
  tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/MultiDose.tex")
  plot(scen1$OR~scen1$time,col="darkorchid4",type="l",lwd=2,ylim=c(0,3),xlab="Time (in days)",main="Multiple Dosing",ylab="Hazard Ratio")
  lines(scen2$OR[scen3$time>=300]~scen2$time[scen3$time>=300],col="red",lwd=2)
  lines(scen3$OR[scen3$time>=900]~scen3$time[scen3$time>=900],col="darkgreen",lwd=2)
  lines(scen.multi$OR~scen.multi$time,lwd=2,lty=2,col="blue")
  abline(v=c(20,30),lty=2)
  legend("top", inset=c(-0.01,0), bty="n",seg.len=1,ncol=2,
         legend=c("2 Packs/Day","1 Pack/Day","2 Packs/Day","Effective Exposure"), bg="white",cex=0.8,
         col=c("darkorchid4","red","darkgreen","blue"),lty=c(1,1,1,2),lwd=c(2,2,2,3))
  dev.off()
  
  
## Multiple dosing using packs examples ######
  
  scen1<-ScenSpec(half=5.85, Cp.vec=c(2),ts.vec=c(0),tf.vec=c(20),studyt=80,OR=2.63)
  scen1$OR<-exp(scen1$currC*log(2.63))
  scen1$scen<-1
  
  scen2<-ScenSpec(half=5.85, Cp.vec=c(1),ts.vec=c(20),tf.vec=c(60),studyt=80,OR=2.63)
  scen2$currC[scen2$time<20]<-NA
  scen2$OR<-exp(scen2$currC*log(2.63))
  scen2$scen<-2
  
  scen3<-ScenSpec(half=5.85, Cp.vec=c(2),ts.vec=c(60),tf.vec=c(80),studyt=80,OR=2.63)
  scen3$currC[scen3$time<60]<-NA
  scen3$OR<-exp(scen3$currC*log(2.63))
  scen3$scen<-3
  
  scen.multi<-ScenSpec(half=5.85, Cp.vec=c(2,1,2),ts.vec=c(0,20,60), tf.vec=c(20,60,80),studyt=80,OR=2.63)
  scen.multi$OR<-exp(scen.multi$currC*log(2.63))
  scen.multi$scen<-4
  
  scen.step<-scen.multi[,c("time","currD")]
  names(scen.step)[which(names(scen.step)=="currD")]<-"currC"
  scen.step$OR<-exp(scen.step$currC*log(2.63))
  scen.step$scen<-5
  
  scen.all<-bind_rows(scen1,scen2,scen3,scen.multi)
  # scen.all$scen<-factor(scen.all$scen,labels=c("2 packs/day","1 pack/day","2 packs/day","Effective Exposure"))
  scen.all<-data.frame(scen.all)
  
p1<-ggplot(data=scen.all,aes(x=time,y=OR)) +
  labs(y = "Hazard Ratio",x = "Time (in years)") +
  scale_y_continuous(breaks=seq(1,7),limits=c(1,7),expand=c(0,0)) +
  scale_x_continuous(breaks=seq(0,80,10),expand=c(0,0)) +
  scale_colour_manual("",values = c("d1"="darkorchid","d2"="red","d3"="green3","Effective Exposure"="blue")) + 
  theme_minimal() +
  theme(axis.title.y = element_text(vjust=2),
        axis.title.x = element_text(vjust=1),
        axis.title = element_text(size = rel(1)),
        plot.title=element_text(size = rel(1),vjust=0,hjust=0.5))

p2<- p1 +  geom_line(data=na.omit(scen1),aes(x=time,y = OR, color="d1"),color="darkorchid",size=1) + geom_vline(aes(xintercept=20),linetype="dotted",lwd=0.5)
p2

p3<- p2 + geom_line(data=na.omit(scen2),aes(x=time,y = OR, color="d2"),color="red",size=1) + geom_vline(aes(xintercept=60),linetype="dotted",lwd=0.5)
p3

p4<- p3 + geom_line(data=na.omit(scen3),aes(x=time,y = OR, color="d3"),color="green3",size=1) + ggtitle("Individual Effective Exposures")
p4

p5<-p4 + geom_line(data=na.omit(scen.multi),aes(x=time,y = OR, color="Effective Exposure"),color="blue",size=1,linetype=2) + ggtitle("Individual vs. Total Effective Exposures")
p5

p6<-p1 + geom_line(data=na.omit(scen.multi),aes(x=time,y = OR, color="Effective Exposure"),color="blue",size=1,linetype=2) + geom_vline(aes(xintercept=20),linetype="dotted",lwd=0.5)+ geom_vline(aes(xintercept=60),linetype="dotted",lwd=0.5)+ ggtitle("Total Effective Exposure")
p6

p7<-p1 + geom_line(data=na.omit(scen.step),aes(x=time,y = OR, color="Standard Measure"),color="black",size=1,linetype=1) + geom_vline(aes(xintercept=20),linetype="dotted",lwd=0.5)+ geom_vline(aes(xintercept=60),linetype="dotted",lwd=0.5)+ ggtitle("Standard Exposure Metric")
p7

# tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/MultiDosePacks.tex",width=2.4,height=2.8)
# print(p5)
# dev.off()
# 
# tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/EEonly.tex",width=2.4,height=1.4)
# print(p6)
# dev.off()
# tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/EEindividual.tex",width=2.4,height=1.4)
# print(p4)
# dev.off()
# tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/StandardMultiD.tex",width=2.4,height=1.4)
# print(p7)
# dev.off()

# OLD CODE #################
tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/MultiDosePacks.tex")
plot(scen1$OR~scen1$time,col="darkorchid4",type="l",lwd=2,ylim=c(0.5,7),xlab="Time (in Years)",main="Multiple Dosings and Exposures",ylab="Hazard Ratio")
lines(scen2$OR[scen3$time>=20]~scen2$time[scen3$time>=20],col="red",lwd=2)
lines(scen3$OR[scen3$time>=60]~scen3$time[scen3$time>=60],col="darkgreen",lwd=2)
lines(scen.multi$OR~scen.multi$time,lwd=2,lty=2,col="blue")
abline(v=c(20,60),lty=2)
# legend("top", inset=c(-0.01,0), bty="n",seg.len=1,ncol=2, legend=c("2 Packs/Day","1 Pack/Day","2 Packs/Day","Effective Exposure"), bg="white",cex=0.8,         col=c("darkorchid4","red","darkgreen","blue"),lty=c(1,1,1,2),lwd=c(2,2,2,3))
dev.off()
