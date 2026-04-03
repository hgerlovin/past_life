require(plyr)
require(dplyr)
seqid<-seq(1:1000)

testFunction <- function (loc,filen) {
  return(tryCatch(read.csv(paste0("/project/lagest/",paste0(loc,filen)),header=T), error=function(e) NULL))
}

# ADD A COLUMN TO A DATASET WITH THE DATASET NAME #####################
addname<-function(resdat){
  return(cbind(resdat,namerun=deparse(substitute(resdat))))
}

## COMBINE SIMULATION RESULTS FOR ANALYTIC EVALUATION OF PERFORMANCE ######################
manidat<-function(datst,h1,h2,rat){
  
  datstnew<-datst
  datstnew$aicparam<-ifelse(datstnew$modtype %in% c("cph","cph2"),1,2) # Intercept in pooled models
  if(length(datstnew$sim.1)>0){ 
    datstnew$sim<-ifelse(is.na(datstnew$sim),datstnew$sim.1,datstnew$sim)
  }
  
  if(length(datstnew$sim.time.elapsed)>0){ 
    datstnew$sim.time<-ifelse(is.na(datstnew$sim.time),datstnew$sim.time.elapsed,datstnew$sim.time)
  }
  
  if(any(names(datstnew) %in% c("sim.1","sim.time.elapsed","dup"))){
    datstnew<-datstnew[,!(names(datstnew) %in% c("sim.1","sim.time.elapsed","dup"))]
  }
  
  datin<-split.data.frame(datstnew,datstnew$estalgo)
  
  dat.1p<-datin[["1param"]]
  
  print(paste("OPEE # Inf Ratio",sum(is.infinite(dat.1p$Ratio))))
  print(paste("OPEE # NA Half",sum(is.na(dat.1p$In.HSE))))
  print(paste("OPEE # NA BetaHSE",sum(is.na(dat.1p$Beta1.HSE))))
  print(table(NA.beta=is.na(dat.1p$Beta1.HSE),NA.in=is.na(dat.1p$In.HSE)))
  print(table(NA.beta=is.na(dat.1p$Beta1.HSE),inf.Ratio=is.infinite(dat.1p$Ratio)))
  
  dat.1p.excl<-dat.1p$sim[is.infinite(dat.1p$Ratio) | is.na(dat.1p$Beta1.HSE) | is.na(dat.1p$In.HSE)]
  print(paste("OPEE Total # Failed",length(dat.1p.excl)))
  
  dat.1p$CP.inh<-ifelse(is.na(dat.1p$In.HSE),0,
                        ifelse(h1>=dat.1p$In.95L & h1<=dat.1p$In.95U,1,0))
  
  if(h1!=h2){
    dat.1p$CP.outh<-ifelse(is.na(dat.1p$In.HSE),0,
                           ifelse(h2>=dat.1p$In.95L & h2<=dat.1p$In.95U,1,0))
  }
  
  dat.1p$CP.rat<-ifelse((is.na(dat.1p$Beta1.HSE) | is.infinite(dat.1p$Ratio)),0,
                        ifelse(rat>=dat.1p$Ratio.H95L & rat<=dat.1p$Ratio.H95U,1,0))
  datin[["1param"]]<-dat.1p
  
  dat.2p<-datin[["2param"]] 
  
  print(paste("TPEE # Inf Ratio",sum(is.infinite(dat.2p$Ratio))))
  print(paste("TPEE # NA Half.in",sum(is.na(dat.2p$In.HSE))))
  print(paste("TPEE # NA Half.out",sum(is.na(dat.2p$Out.HSE))))
  print(paste("TPEE # NA BetaHSE",sum(is.na(dat.2p$Beta1.HSE))))
  print(table(NA.in=is.na(dat.2p$In.HSE),NA.out=is.na(dat.2p$Out.HSE)))
  print(table(NA.beta=is.na(dat.2p$Beta1.HSE),NA.out=is.na(dat.2p$Out.HSE)))
  print(table(NA.beta=is.na(dat.2p$Beta1.HSE),NA.in=is.na(dat.2p$In.HSE)))
  print(table(NA.beta=is.na(dat.2p$Beta1.HSE),inf.Ratio=is.infinite(dat.2p$Ratio)))
  
  dat.2p.excl<-dat.2p$sim[is.infinite(dat.2p$Ratio) | is.na(dat.2p$Beta1.HSE) | is.na(dat.2p$In.HSE) | is.na(dat.2p$Out.HSE)]
  print(paste("TPEE Total # Failed",length(dat.2p.excl)))
  
  dat.2p$CP.inh<-ifelse(is.na(dat.2p$In.HSE),0,
                        ifelse(h1>=dat.2p$In.95L & h1<=dat.2p$In.95U,1,0))
  dat.2p$CP.outh<-ifelse(is.na(dat.2p$Out.HSE),0,
                         ifelse(h2>=dat.2p$Out.95L & h2<=dat.2p$Out.95U,1,0))
  dat.2p$CP.rat<-ifelse((is.na(dat.2p$Beta1.HSE) | is.infinite(dat.2p$Ratio)),0,
                        ifelse(rat>=dat.2p$Ratio.H95L & rat<=dat.2p$Ratio.H95U,1,0))
  datin[["2param"]]<-dat.2p
  
  if(deparse(substitute(datst))=="dosesims"){
    
    dat.1p<-datin[["1paramBin"]]
    
    print(paste("OPEE Binary # Inf Ratio",sum(is.infinite(dat.1p$Ratio))))
    print(paste("OPEE Binary # NA Half",sum(is.na(dat.1p$In.HSE))))
    print(paste("OPEE Binary # NA BetaHSE",sum(is.na(dat.1p$Beta1.HSE))))
    print(table(NA.beta=is.na(dat.1p$Beta1.HSE),NA.in=is.na(dat.1p$In.HSE)))
    print(table(NA.beta=is.na(dat.1p$Beta1.HSE),inf.Ratio=is.infinite(dat.1p$Ratio)))
    
    dat.1p.excl2<-dat.1p$sim[is.infinite(dat.1p$Ratio) | is.na(dat.1p$Beta1.HSE) | is.na(dat.1p$In.HSE)]
    print(paste("OPEE Binary Total # Failed",length(dat.1p.excl2)))
    
    dat.1p$CP.inh<-ifelse(is.na(dat.1p$In.HSE),0,
                          ifelse(h1>=dat.1p$In.95L & h1<=dat.1p$In.95U,1,0))
    
    dat.1p$CP.rat<-ifelse((is.na(dat.1p$Beta1.HSE) | is.infinite(dat.1p$Ratio)),0,
                          ifelse(rat>=dat.1p$Ratio.H95L & rat<=dat.1p$Ratio.H95U,1,0))
    datin[["1paramBin"]]<-dat.1p
    
    dat.2p<-datin[["2paramBin"]] 
    
    print(paste("TPEE Binary # Inf Ratio",sum(is.infinite(dat.2p$Ratio))))
    print(paste("TPEE Binary # NA Half.in",sum(is.na(dat.2p$In.HSE))))
    print(paste("TPEE Binary # NA Half.out",sum(is.na(dat.2p$Out.HSE))))
    print(paste("TPEE Binary # NA BetaHSE",sum(is.na(dat.2p$Beta1.HSE))))
    print(table(NA.in=is.na(dat.2p$In.HSE),NA.out=is.na(dat.2p$Out.HSE)))
    print(table(NA.beta=is.na(dat.2p$Beta1.HSE),NA.out=is.na(dat.2p$Out.HSE)))
    print(table(NA.beta=is.na(dat.2p$Beta1.HSE),NA.in=is.na(dat.2p$In.HSE)))
    print(table(NA.beta=is.na(dat.2p$Beta1.HSE),inf.Ratio=is.infinite(dat.2p$Ratio)))
    
    dat.2p.excl2<-dat.2p$sim[is.infinite(dat.2p$Ratio) | is.na(dat.2p$Beta1.HSE) | is.na(dat.2p$In.HSE) | is.na(dat.2p$Out.HSE)]
    print(paste("TPEE Binary Total # Failed",length(dat.2p.excl2)))
    
    dat.2p$CP.inh<-ifelse(is.na(dat.2p$In.HSE),0,
                          ifelse(h1>=dat.2p$In.95L & h1<=dat.2p$In.95U,1,0))
    dat.2p$CP.outh<-ifelse(is.na(dat.2p$Out.HSE),0,
                           ifelse(h2>=dat.2p$Out.95L & h2<=dat.2p$Out.95U,1,0))
    dat.2p$CP.rat<-ifelse((is.na(dat.2p$Beta1.HSE) | is.infinite(dat.2p$Ratio)),0,
                          ifelse(rat>=dat.2p$Ratio.H95L & rat<=dat.2p$Ratio.H95U,1,0))
    datin[["2paramBin"]]<-dat.2p
  }else{
    dat.1p.excl2<-NULL
    dat.2p.excl2<-NULL
  }
  
  datin[["CatModDown"]]$CP.rat<-ifelse(rat>=datin[["CatModDown"]]$Ratio.95L & rat<=datin[["CatModDown"]]$Ratio.95U,1,0)
  datin[["CatModUp"]]$CP.rat<-ifelse(rat>=datin[["CatModUp"]]$Ratio.95L & rat<=datin[["CatModUp"]]$Ratio.95U,1,0)
  datin[["trueEE"]]$CP.rat<-ifelse(rat>=datin[["trueEE"]]$Ratio.95L & rat<=datin[["trueEE"]]$Ratio.95U,1,0)
  datin[["calcC"]]$CP.rat<-ifelse(rat>=datin[["calcC"]]$Ratio.95L & rat<=datin[["calcC"]]$Ratio.95U,1,0)
  datin[["DoseMod"]]$CP.rat<-ifelse(rat>=datin[["DoseMod"]]$Ratio.95L & rat<=datin[["DoseMod"]]$Ratio.95U,1,0)
  datin[["EverMod"]]$CP.rat<-ifelse(rat>=datin[["EverMod"]]$Ratio.95L & rat<=datin[["EverMod"]]$Ratio.95U,1,0)
  
  
  datin[["CatModUp"]]$AIC<-2*(datin[["CatModUp"]]$aicparam+1)-2*datin[["CatModUp"]]$logL
  datin[["CatModDown"]]$AIC<-2*(datin[["CatModDown"]]$aicparam+1)-2*datin[["CatModDown"]]$logL
  datin[["1param"]]$AIC<-2*(datin[["1param"]]$aicparam+1)-2*datin[["1param"]]$logL
  datin[["1paramBin"]]$AIC<-2*(datin[["1paramBin"]]$aicparam+1)-2*datin[["1paramBin"]]$logL
  datin[["2param"]]$AIC<-2*(datin[["2param"]]$aicparam+2)-2*datin[["2param"]]$logL
  datin[["2paramBin"]]$AIC<-2*(datin[["2paramBin"]]$aicparam+2)-2*datin[["2paramBin"]]$logL
  
  if(deparse(substitute(datst)) %in% c("out10","out10.4g","out30.4g","out1k","out1k4g","out450.4g","in450.4g")){
    datin[["trueEE"]]$AIC<-2*(datin[["trueEE"]]$aicparam+2)-2*datin[["trueEE"]]$logL
    datin[["calcC"]]$AIC<-2*(datin[["calcC"]]$aicparam+2)-2*datin[["calcC"]]$logL
  } else {
    datin[["trueEE"]]$AIC<-2*(datin[["trueEE"]]$aicparam+1)-2*datin[["trueEE"]]$logL
    datin[["calcC"]]$AIC<-2*(datin[["calcC"]]$aicparam+1)-2*datin[["calcC"]]$logL
  }
  
  if(deparse(substitute(datst)) %in% c("HR1","HR10p","HR20p")){
    datin[["FixHalf:1"]]$CP.rat<-ifelse(rat>=datin[["FixHalf:1"]]$Ratio.95L & rat<=datin[["FixHalf:1"]]$Ratio.95U,1,0)
    datin[["FixHalf:10"]]$CP.rat<-ifelse(rat>=datin[["FixHalf:10"]]$Ratio.95L & rat<=datin[["FixHalf:10"]]$Ratio.95U,1,0)
    datin[["FixHalf:100"]]$CP.rat<-ifelse(rat>=datin[["FixHalf:100"]]$Ratio.95L & rat<=datin[["FixHalf:100"]]$Ratio.95U,1,0)
    datin[["FixHalf:1000"]]$CP.rat<-ifelse(rat>=datin[["FixHalf:1000"]]$Ratio.95L & rat<=datin[["FixHalf:1000"]]$Ratio.95U,1,0)
    datin[["FixHalf:1"]]$AIC<-2*(datin[["FixHalf:1"]]$aicparam+1)-2*datin[["FixHalf:1"]]$logL
    datin[["FixHalf:10"]]$AIC<-2*(datin[["FixHalf:10"]]$aicparam+1)-2*datin[["FixHalf:10"]]$logL
    datin[["FixHalf:100"]]$AIC<-2*(datin[["FixHalf:100"]]$aicparam+1)-2*datin[["FixHalf:100"]]$logL
    datin[["FixHalf:1000"]]$AIC<-2*(datin[["FixHalf:1000"]]$aicparam+1)-2*datin[["FixHalf:1000"]]$logL
  }
  
  datstnew<-bind_rows(datin)
  if(deparse(substitute(datst))=="dosesims"){
    datstnew$excl<-ifelse((datstnew$sim %in% dat.2p.excl & datstnew$estalgo=="2param") | (datstnew$sim %in% dat.1p.excl & datstnew$estalgo=="1param") | (datstnew$sim %in% dat.2p.excl2 & datstnew$estalgo=="2paramBin") | (datstnew$sim %in% dat.1p.excl2 & datstnew$estalgo=="1paramBin"),1,0)
  } else{
    datstnew$excl<-ifelse((datstnew$sim %in% dat.2p.excl & datstnew$estalgo=="2param") | (datstnew$sim %in% dat.1p.excl & datstnew$estalgo=="1param"),1,0)
  }
  datst2<-datstnew[datstnew$excl!=1,]
  
  print("Coverage Probabilities, Only OPEE/TPEE restricted to Non-Failed Sims")
  cprat<-tapply(datst2$CP.rat,datst2$estalgo,mean,na.rm=T)
  cpinh<-tapply(datst2$CP.inh,datst2$estalgo,mean,na.rm=T)
  cpouth<-tapply(datst2$CP.outh,datst2$estalgo,mean,na.rm=T)
  cptab<-data.frame(bind_rows(cprat,cpinh,cpouth),row.names = c("Ratio","Incline","Decline"))
  print(cptab)
  rm(datst2,cptab)
  
  datstnew2<-datstnew[!(datstnew$estalgo %in% c("1paramBin","2paramBin")),]
  dropsim<-sort(unique(datstnew2$sim[datstnew2$excl==1 & !(datstnew2$estalgo %in% c("1paramBin","2paramBin"))]))
  datst2<-datstnew[!(datstnew$sim %in% dropsim),]
  datstnew$anyex<-ifelse(datstnew$sim %in% dropsim,1,0)
  
  print("Coverage Probabilities For All Models Restricted to Sims With No OPEE/TPEE Failures")
  cprat<-tapply(datst2$CP.rat,datst2$estalgo,mean,na.rm=T)
  cpinh<-tapply(datst2$CP.inh,datst2$estalgo,mean,na.rm=T)
  cpouth<-tapply(datst2$CP.outh,datst2$estalgo,mean,na.rm=T)
  cptab<-data.frame(bind_rows(cprat,cpinh,cpouth),row.names = c("Ratio","Incline","Decline"))
  print(cptab)
  rm(datst2,cptab)
  
  datstnew<-data.frame(datstnew,h1,h2,rat)
  return(datstnew)
}

# Convert simulations/results output into a format that is good for tables -- #############
fmtconvert<-function(val,dig){
  if(dig==0){
    return(formatC(val,format="d"))
  }else if(abs(val)>1e5){
    return(format(val,scientific=T,digits=dig))
  }else if(abs(val)<1e-5){
    return(format(val,scientific=T,digits=dig))
  }else{
    return(formatC(val,digits=dig,format="f"))
  }
}

# ## Black Women's Health Study Profile Log Likelihood Fits #############
# # reader1<-sort(list.files("/project/lagest/BWHS_PLL"))
# # vecinfo<-grep("PLL",reader1)
# # fullsamp<-lapply(1:length(vecinfo), function(x) testFunction(loc="BWHS_PLL/",reader1[vecinfo[x]]))
# # fullsamp<-do.call(rbind,fullsamp)
# # hin<-seq(0.5,20,0.5)
# # hout<-hin
# # g<-expand.grid(list(hin=hin,hout=hout))
# # write.csv(fullsamp,"/project/lagest/BWHS_PLL_18DEC2017.csv",row.names=F)
# # 
# # rm(fullsamp,reader1,vecinfo,hin,hout,g)
# # 
# # reader2<-sort(list.files("/project/lagest/BWHS_paper1"))
# # vecinfo<-grep("PLL",reader2)
# # fullsamp<-lapply(1:length(vecinfo), function(x) testFunction(loc="BWHS_paper1/",reader2[vecinfo[x]]))
# # fullsamp<-do.call(rbind,fullsamp)
# # write.csv(fullsamp,"/project/lagest/BWHS_simplePLL_10JAN2018.csv",row.names=F)
# # 
# # rm(fullsamp,reader2,vecinfo)
# 
# reader1<-sort(list.files("/project/lagest/BWHS_PLL"))
# vecinfo<-grep("PLL",reader1)
# fullsamp<-lapply(1:length(vecinfo), function(x) testFunction(loc="BWHS_PLL/",reader1[vecinfo[x]]))
# fullsamp<-do.call(rbind,fullsamp)
# write.csv(fullsamp,"/project/lagest/BWHS_PLL_30JUL2018.csv",row.names=F)
# 
# rm(fullsamp,reader1,vecinfo)
# # complete 7/30/18
# 
# reader2<-sort(list.files("/project/lagest/BWHS2_PLL"))
# vecinfo<-grep("PLL",reader2)
# fullsamp<-lapply(1:length(vecinfo), function(x) testFunction(loc="BWHS2_PLL/",reader2[vecinfo[x]]))
# fullsamp<-do.call(rbind,fullsamp)
# write.csv(fullsamp,"/project/lagest/BWHS_simplePLL_30JUL2018.csv",row.names=F)
# 
# rm(fullsamp,reader2,vecinfo)
# 
# completed 7/30/18
# 
# ## Basecase Scenario Simulations ######################################
# 
# reader1<-sort(list.files("/project/lagest/BC1_Info"))
# vecinfo<-grep("info",reader1)
# info<-lapply(1:length(vecinfo), function(x) testFunction(loc="BC1_Info/",reader1[vecinfo[x]]))
# info<-do.call(rbind,info)
# names(info)
# names(info)[1]<-"sim.time"
# names(info)[5]<-"sim"
# seqid[!(seqid %in% info$sim)]
# rm(reader1,vecinfo)
# 
# reader2<-sort(list.files("/project/lagest/BC1_Truth"))
# vect<-grep(".csv",reader2)
# true<-lapply(1:length(vect), function(x) testFunction(loc="BC1_Truth/",reader2[vect[x]]))
# true<-do.call(rbind,true)
# seqid[!(seqid %in% true$sim)]
# rm(reader2,vect)
# 
# reader3<-sort(list.files("/project/lagest/BC1_OPEE_30k"))
# vecop<-grep(".csv",reader3)
# opee<-lapply(1:length(vecop), function(x) testFunction(loc="BC1_OPEE_30k/",reader3[vecop[x]]))
# opee<-do.call(rbind,opee)
# seqid[!(seqid %in% opee$sim)]
# rm(reader3,vecop)
# length(unique(sort(opee$sim[is.na(opee$In.HSE) | is.na(opee$Beta1.HSE)])))
# length(unique(sort(opee$sim[is.na(opee$Beta1.HSE)])))
# length(unique(sort(opee$sim[is.na(opee$In.HSE)])))
# 
# reader4<-sort(list.files("/project/lagest/BC1_TPEE"))
# vectp<-grep(".csv",reader4)
# tpee<-lapply(1:length(vectp), function(x) testFunction(loc="BC1_TPEE/",filen=reader4[vectp[x]]))
# tpee<-do.call(rbind,tpee)
# nores<-seqid[!(seqid %in% tpee$sim)]
# failres<-sort(tpee$sim[is.na(tpee$In.HSE) | is.na(tpee$Out.HSE) | is.na(tpee$Beta1.HSE)])
# tpee$dup<-duplicated(tpee$sim)
# use2<-sort(unique(tpee$sim[tpee$dup==TRUE]))
# subs<-tpee[tpee$sim %in% use2,]
# tpee<-tpee[!(tpee$sim %in% use2),]
# subs2<-subs[subs$dup==TRUE,]
# tpee<-bind_rows(tpee,subs2)
# # length(unique(sort(tpee$sim[is.na(tpee$In.HSE) | is.na(tpee$Out.HSE) | is.na(tpee$Beta1.HSE)])))
# # # Rerun TPEE to get new results? Try with initialized value at 30
# # reruns<-c(3,13,39,58,60,83,99,123,130,136,166,180,187,193,212,231,239,240,242,247,258,288,295,298,304,314,337,348,349,359,367,370,371,380,404,408,431,437,479,516,534,542,565,623,647,652,662,667,685,696,697,705,716,725,730,733,740,749,750,758,815,824,844,864,870,889,892,905,908,918,934,962,968,988,999)
# # subset<-tpee[tpee$sim %in% reruns,] # pull out the reruns sims
# # failre<-sort(subset$sim[(is.na(subset$In.HSE) | is.na(subset$Out.HSE) | is.na(subset$Beta1.HSE)) & subset$h0==30])
# # betterre<-sort(unique(subset$sim[!(subset$sim %in% failre)]))
# # subset<-subset[!(subset$sim %in% failre & subset$h0==30),]
# # subset<-subset[!(subset$sim %in% betterre & subset$h0==100),]
# # tpee<-tpee[!(tpee$sim %in% reruns),] # remove rerun lines
# # tpee<-bind_rows(subset,tpee)
# # failtpee<-tpee[tpee$sim %in% failres,]
# # rerunme<-c(13,39,57,58,59,60,123,130,136,137,166,169,180,187,193,197,198,199,200,212,231,238,240,242,250,253,254,255,256,258,277,278,279,280,288,295,298,304,314,337,348,349,359,367,371,377,380,404,408,421,422,423,424,425,426,427,428,431,437,443,477,506,512,526,534,623,647,652,661,662,663,664,667,672,685,697,705,716,730,740,755,758,767,768,812,815,824,829,841,842,843,844,864,870,873,874,875,876,889,890,891,892,904,905,908,918,935,949,950,951,952,955,968,999)
# rm(reader4,vectp)
# 
# full<-bind_rows(opee,true,tpee)
# full<-merge(info,full,all=T)
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/Basecase1_FullRes.csv",row.names=F)
# 
# rm(tpee,true,opee,info,full,check1,check2)
# # Completed 1/27/18
# 
# ## Simulation 200 failure PLL inspect #######################
# reader2<-sort(list.files("/project/lagest/BC1_PLL"))
# vecinfo<-grep("PLL",reader2)
# fullsamp<-lapply(1:length(vecinfo), function(x) testFunction(loc="BC1_PLL/",reader2[vecinfo[x]]))
# fullsamp<-do.call(rbind,fullsamp)
# write.csv(fullsamp,"/project/lagest/BC1_sim200PLL.csv",row.names=F)
# 
# rm(fullsamp,reader2,vecinfo)
# 
# # completed 3/1/18
# 
# ## Basecase Scenario Simulations - By Initialized Half-Life ######################################
# 
# reader5<-sort(list.files("/project/lagest/BC1_Init"))
# vectp<-grep(".csv",reader5)
# full<-lapply(1:length(vectp), function(x) testFunction(loc="BC1_Init/",filen=reader5[vectp[x]]))
# full<-do.call(rbind,full)
# table(full$h0,full$estalgo)
# seqid[!(seqid %in% full$sim[full$h0==40])]
# seqid[!(seqid %in% full$sim[full$h0==50])]
# seqid[!(seqid %in% full$sim[full$h0==60])]
# seqid[!(seqid %in% full$sim[full$h0==70])]
# seqid[!(seqid %in% full$sim[full$h0==80])]
# seqid[!(seqid %in% full$sim[full$h0==90])]
# seqid[!(seqid %in% full$sim[full$h0==100])]
# seqid[!(seqid %in% full$sim[full$h0==110])]
# seqid[!(seqid %in% full$sim[full$h0==120])]
# seqid[!(seqid %in% full$sim[full$h0==130])]
# seqid[!(seqid %in% full$sim[full$h0==180])]
# seqid[!(seqid %in% full$sim[full$h0==200])]
# 
# rm(reader5,vectp)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/BC1_byInit_FullRes.csv",row.names=F)
# rm(full)
# # Completed 2/26/18
# 
# ## INTERVAL ANALYSES - Basecase Scenario ######################################
# 
# reader2<-sort(list.files("/project/lagest/BC1_Pool"))
# vect<-grep(".csv",reader2)
# true<-lapply(1:length(vect), function(x) testFunction(loc="BC1_Pool/",reader2[vect[x]]))
# true2<-bind_rows(true)
# seqid[!(seqid %in% true2$sim)]
# rm(reader2,vect)
# 
# write.csv(true2,"/project/lagest/Basecase1_Pooled.csv",row.names=F)
# 
# rm(true,true2)
# # Completed 2/13/18
# 
# ## No Incline Scenario ######################################
# 
# read<-sort(list.files("/project/lagest/NoUp"))
# vecn<-grep(".csv",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="NoUp/",read[vecn[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# full2<-full[!(full$estalgo %in% c("1param","2param")),]
# 
# read2<-sort(list.files("/project/lagest/NoUp_EE"))
# vecn2<-grep(".csv",read2)
# eere<-lapply(1:length(vecn2), function(x) testFunction(loc="NoUp_EE/",read2[vecn2[x]]))
# eere<-do.call(rbind,eere)
# seqid[!(seqid %in% eere$sim)]
# # reruns<-c(9,10,11,12,137,138,139,140,381,382,383,384,457,458,459,460,991)
# 
# # failsims<-c(6,9,94,114,148,239,240,270,277,327,422,433,450,491,499,502,597,609,658,708,754,772,773,828)
# check1<-eere[(is.na(eere$In.HSE) | is.na(eere$Beta1.HSE)) & eere$estalgo=="1param",]
# check2<-eere[(is.na(eere$In.HSE) | is.na(eere$Out.HSE) | is.na(eere$Beta1.HSE)) & eere$estalgo=="2param",]
# 
# full<-bind_rows(full2,eere)
# 
# write.csv(full,"/project/lagest/NoIncline_FullRes.csv",row.names=F)
# 
# rm(full,full2,eere,read,read2,vecn2,vecn,check1,check2)
# # Completed 1/27/18
# 
# ## N = 100,000 on Basecase Sample ###################################################
# 
# reader1<-sort(list.files("/project/lagest/N100k_details"))
# vecinfo<-grep("info",reader1)
# info<-lapply(1:length(vecinfo), function(x) testFunction(loc="N100k_details/",filen=reader1[vecinfo[x]]))
# info<-do.call(rbind,info)
# names(info)
# seqid[!(seqid %in% info$sim)]
# rm(reader1,vecinfo)
# 
# reader2<-sort(list.files("/project/lagest/N100k_truth"))
# vect<-grep(".csv",reader2)
# true<-lapply(1:length(vect), function(x) testFunction(loc="N100k_truth/",filen=reader2[vect[x]]))
# true<-do.call(rbind,true)
# seqid[!(seqid %in% true$sim)]
# rm(reader2,vect)
# 
# # reader3<-sort(list.files("/project/lagest/N100k_OPEE"))
# # vecop<-grep(".csv",reader3)
# # opee<-lapply(1:length(vecop), function(x) testFunction(loc="N100k_OPEE/",filen=reader3[vecop[x]]))
# # opee<-do.call(rbind,opee)
# # seqid[!(seqid %in% opee$sim)]
# ## Failed N100K OPEE Runs
# ## c(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39,40,41,42,43,44,45,46,47,48,49,50,51,52,53,54,55,56,57,58,59,60,61,62,63,64,65,66,67,68,69,70,71,72,73,74,75,76,81,82,83,84,85,86,87,88,89,90,91,92,93,94,95,96,173,175,253,254,255,256,337,338,339,340,465,467,581,582,583,584,701,702,703,704,709,710,711,712,721,722,723,724,737,738,739,740,801,802,803,804,937,938,939,940,985,986,987,988,993,994,995,996)
# # rm(reader3,vecop)
# # 
# # reader4<-sort(list.files("/project/lagest/N100k_TPEE"))
# # vectp<-grep(".csv",reader4)
# # tpee<-lapply(1:length(vectp), function(x) testFunction(loc="N100k_TPEE/",filen=reader4[vectp[x]]))
# # tpee<-do.call(rbind,tpee)
# # seqid[!(seqid %in% tpee$sim)]
# # rm(reader4,vectp)
# 
# reader5<-sort(list.files("/project/lagest/N100k_EE"))
# vectp<-grep(".csv",reader5)
# eere<-lapply(1:length(vectp), function(x) testFunction(loc="N100k_EE/",filen=reader5[vectp[x]]))
# eere<-do.call(rbind,eere)
# seqid[!(seqid %in% eere$sim)]
# 
# rm(reader5,vectp)
# 
# full<-bind_rows(eere,true)
# # full<-bind_rows(opee,tpee,true)
# 
# # full<-bind_rows(opee,true)
# full<-merge(info,full,all=T)
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/N100k_FullRes.csv",row.names=F)
# # rm(opee,true,info,full,check1)
# rm(true,info,full,check1,check2,eere)
# # Completed 1/27/18
# 
# ## Half-Life Single Param = 1,000 days ###################################################################
# 
# reader1<-sort(list.files("/project/lagest/Half1k_details"))
# vecinfo<-grep("info",reader1)
# info<-lapply(1:length(vecinfo), function(x) testFunction(loc="Half1k_details/",filen=reader1[vecinfo[x]]))
# info<-do.call(rbind,info)
# names(info)
# names(info)[1]<-"sim.time"
# names(info)[5]<-"sim"
# seqid[!(seqid %in% info$sim)]
# rm(reader1,vecinfo)
# 
# reader2<-sort(list.files("/project/lagest/Half1k_truth"))
# vect<-grep(".csv",reader2)
# true<-lapply(1:length(vect), function(x) testFunction(loc="Half1k_truth/",reader2[vect[x]]))
# true<-do.call(rbind,true)
# seqid[!(seqid %in% true$sim)]
# rm(reader2,vect)
# 
# # reader3<-sort(list.files("/project/lagest/Half1k_OPEE"))
# # vecop<-grep(".csv",reader3)
# # opee<-lapply(1:length(vecop), function(x) testFunction(loc="Half1k_OPEE/",reader3[vecop[x]]))
# # opee<-do.call(rbind,opee)
# # seqid[!(seqid %in% opee$sim)]
# # rm(reader3,vecop)
# # 
# # reader4<-sort(list.files("/project/lagest/Half1k_TPEE"))
# # vectp<-grep(".csv",reader4)
# # tpee<-lapply(1:length(vectp), function(x) testFunction(loc="Half1k_TPEE/",filen=reader4[vectp[x]]))
# # tpee<-do.call(rbind,tpee)
# # seqid[!(seqid %in% tpee$sim)]
# # rm(reader4,vectp)
# #
# # full<-bind_rows(opee,tpee,true)
# 
# reader5<-sort(list.files("/project/lagest/Half1k_EE"))
# vectp<-grep(".csv",reader5)
# eere<-lapply(1:length(vectp), function(x) testFunction(loc="Half1k_EE/",filen=reader5[vectp[x]]))
# eere<-do.call(rbind,eere)
# seqid[!(seqid %in% eere$sim)]
# rm(reader5,vectp)
# 
# full<-bind_rows(eere,true)
# 
# full<-merge(info,full,all=T)
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/Half1k_FullRes.csv",row.names=F)
# # rm(opee,info,true,full,check1)
# rm(info,true,full,check1,check2,eere)
# # Completed 1/27/18
# 
# ## Null Odds/Risk Ratio in Basecase Scenario ##############################################################
# 
# reader1<-sort(list.files("/project/lagest/NullOR_details"))
# vecinfo<-grep("info",reader1)
# info<-lapply(1:length(vecinfo), function(x) testFunction(loc="NullOR_details/",reader1[vecinfo[x]]))
# info<-do.call(rbind,info)
# names(info)
# names(info)[1]<-"sim.time"
# names(info)[5]<-"sim"
# seqid[!(seqid %in% info$sim)]
# rm(reader1,vecinfo)
# 
# reader2<-sort(list.files("/project/lagest/NullOR_truth"))
# vect<-grep(".csv",reader2)
# true<-lapply(1:length(vect), function(x) testFunction(loc="NullOR_truth/",reader2[vect[x]]))
# true<-do.call(rbind,true)
# seqid[!(seqid %in% true$sim)]
# rm(reader2,vect)
# 
# reader2b<-sort(list.files("/project/lagest/NullOR_FixH"))
# vectb<-grep(".csv",reader2b)
# trueb<-lapply(1:length(vectb), function(x) testFunction(loc="NullOR_FixH/",reader2b[vectb[x]]))
# trueb<-do.call(rbind,trueb)
# seqid[!(seqid %in% trueb$sim)]
# rm(reader2b,vectb)
# 
# # reader3<-sort(list.files("/project/lagest/NullOR_OPEE"))
# # vecop<-grep(".csv",reader3)
# # opee<-lapply(1:length(vecop), function(x) testFunction(loc="NullOR_OPEE/",reader3[vecop[x]]))
# # opee<-do.call(rbind,opee)
# # # Failed NullOR OPEE
# # seqid[!(seqid %in% opee$sim)]
# # # paste(fnullo,collapse=",")
# # # fnullo<-c(10,19,31,42,52,68,78,87,97,117,129,130,138,170,171,179,187,195,215,240,261,281,306,323,331,341,342,344,358,377,383,401,408,410,420,428,436,450,456,467,469,500,501,540,550,551,553,566,582,587,591,595,611,622,656,667,676,685,693,705,712,739,773)
# # rm(reader3,vecop)
# # 
# # reader4<-sort(list.files("/project/lagest/NullOR_TPEE"))
# # vectp<-grep(".csv",reader4)
# # tpee<-lapply(1:length(vectp), function(x) testFunction(loc="NullOR_TPEE/",filen=reader4[vectp[x]]))
# # tpee<-do.call(rbind,tpee)
# # seqid[!(seqid %in% tpee$sim)]
# # rm(reader4,vectp)
# 
# reader5<-sort(list.files("/project/lagest/NullOR_EE"))
# vectp<-grep(".csv",reader5)
# eere<-lapply(1:length(vectp), function(x) testFunction(loc="NullOR_EE/",filen=reader5[vectp[x]]))
# eere<-do.call(rbind,eere)
# seqid[!(seqid %in% eere$sim)]
# rm(reader5,vectp)
# 
# # full<-bind_rows(opee,true,tpee,trueb)
# full<-bind_rows(true,eere,trueb)
# # full<-bind_rows(opee,true,trueb)
# full<-merge(info,full,all=T)
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/NullOR_FullRes.csv",row.names=F)
# 
# rm(check1,check2,full,info,true,trueb,eere)
# # Completed 1/27/18
# 
# ## Odds Ratio = 1.1 ~ See where algos break ######################################
# 
# reader2<-sort(list.files("/project/lagest/OR10p_full"))
# vect<-grep(".csv",reader2)
# full<-lapply(1:length(vect), function(x) testFunction(loc="OR10p_full/",reader2[vect[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# rm(reader2,vect)
# 
# write.csv(full,"/project/lagest/OR10percent_FullRes.csv",row.names=F)
# 
# rm(full)
# # Completed 2/9/18
# 
# ## Odds Ratio = 1.2 ~ See where algos break ######################################
# 
# reader2<-sort(list.files("/project/lagest/OR20p_full"))
# vect<-grep(".csv",reader2)
# full<-lapply(1:length(vect), function(x) testFunction(loc="OR20p_full/",reader2[vect[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# rm(reader2,vect)
# 
# write.csv(full,"/project/lagest/OR20percent_FullRes.csv",row.names=F)
# 
# rm(full)
# # Completed 2/24/18
# 
# ## N = 1,000 on Basecase Sample #########################################################################
# 
# read4<-sort(list.files("/project/lagest/N1k_full2"))
# vecn<-grep(".csv",read4)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="N1k_full2/",read4[vecn[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# 
# write.csv(full,"/project/lagest/N1k_FullRes.csv",row.names=F)
# rm(read4,vecn,full,check1,check2)
# # Completed 2/26/18
# 
# ## Simulation 541 in N=1,000 subjects failure PLL inspect #######################
# reader2<-sort(list.files("/project/lagest/N1k_PLL"))
# vecinfo<-grep("PLL",reader2)
# fullsamp<-lapply(1:length(vecinfo), function(x) testFunction(loc="N1k_PLL/",reader2[vecinfo[x]]))
# fullsamp<-do.call(rbind,fullsamp)
# write.csv(fullsamp,"/project/lagest/N1k_PLL_sim541.csv",row.names=F)
# 
# rm(fullsamp,reader2,vecinfo)
# 
# # Complete 3/11/18
# 
# ## N = 1,000 with Four Risk Profiles #########################################################################
# 
# read4<-sort(list.files("/project/lagest/N1k4G_full"))
# vecn<-grep(".csv",read4)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="N1k4G_full/",read4[vecn[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# 
# write.csv(full,"/project/lagest/N1k4G_FullRes.csv",row.names=F)
# rm(read4,vecn,full,check1,check2)
# # Complete 3/11/18
# 
# ## N = 10,000 on Basecase Sample #########################################################################
# 
# read4<-sort(list.files("/project/lagest/N10k_full"))
# vecn<-grep(".csv",read4)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="N10k_full/",read4[vecn[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# full<-full[full$estalgo!="1param",]
# 
# # read5<-sort(list.files("/project/lagest/N10k_TPEE"))
# # vect<-grep(".csv",read5)
# # tpee<-lapply(1:length(vect), function(x) testFunction(loc="N10k_TPEE/",read5[vect[x]]))
# # tpee<-do.call(rbind,tpee)
# # seqid[!(seqid %in% tpee$sim)]
# # # 205, 236
# # # length(unique(sort(tpee$sim[(is.na(tpee$In.HSE) | is.na(tpee$Out.HSE) | is.na(tpee$Beta1.HSE)) & tpee$h0==30])))
# # # reruns<-c(2,4,6,7,10,11,12,15,20,23,28,29,32,33,35,36,38,42,44,46,48,49,56,60,66,71,80,81,83,84,88,95,97,98,99,106,108,110,111,114,118,128,129,130,133,135,137,140,145,147,148,149,159,162,171,174,175,178,182,183,184,185,192,196,199,201,209,219,223,230,233,234,235,237,238,240,245,250,254,259,260,271,272,277,278,281,285,290,298,301,303,307,314,316,317,318,324,332,333,334,336,338,341,344,345,349,365,369,374,376,380,385,386,387,394,397,400,401,407,410,414,423,428,429,432,434,435,438,446,447,448,449,454,462,471,477,479,483,488,490,491,492,494,496,497,502,504,505,506,509,511,512,517,519,520,521,528,533,535,537,551,552,556,557,561,562,563,564,573,575,580,590,593,599,600,602,604,606,608,609,612,615,617,623,626,630,632,633,636,638,643,647,648,651,653,654,655,656,657,660,661,664,668,671,672,678,681,683,685,698,704,705,714,716,721,722,731,733,738,744,745,750,753,758,759,762,763,769,770,772,773,785,786,787,791,792,797,798,801,802,803,807,809,824,825,826,827,829,830,832,835,838,840,848,849,850,851,855,859,860,867,870,872,875,876,882,883,884,885,887,888,890,892,893,895,898,900,907,909,913,926,939,940,942,948,953,958,962,964,967,973,974,976,979,980,981,983,985,986,989,991,995,996)
# # # subset<-tpee[tpee$sim %in% reruns,] # pull out the reruns sims
# # # failre<-sort(subset$sim[(is.na(subset$In.HSE) | is.na(subset$Out.HSE) | is.na(subset$Beta1.HSE)) & subset$h0==30])
# # # betterre<-sort(unique(subset$sim[!(subset$sim %in% failre)]))
# # # subset<-subset[!(subset$sim %in% failre & subset$h0==30),]
# # # subset<-subset[!(subset$sim %in% betterre & subset$h0==100),]
# # # tpee<-tpee[!(tpee$sim %in% reruns),] # remove rerun lines
# # # tpee<-bind_rows(subset,tpee)
# # full<-bind_rows(full,tpee)
# 
# read5<-sort(list.files("/project/lagest/N10k_EE"))
# vect<-grep(".csv",read5)
# eere<-lapply(1:length(vect), function(x) testFunction(loc="N10k_EE/",read5[vect[x]]))
# eere<-do.call(rbind,eere)
# seqid[!(seqid %in% eere$sim)]
# full<-bind_rows(full,eere)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# 
# write.csv(full,"/project/lagest/N10k_FullRes.csv",row.names=F)
# rm(read4,read5,vecn,vect,full,tpee,check1,check2,eere)
# # Complete 1/25/18
# 
# ## Odds/Risk Ratio = 5 ######################################################################################
# 
# read4<-sort(list.files("/project/lagest/OR5_full"))
# vecn<-grep(".csv",read4)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="OR5_full/",read4[vecn[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# # check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# full<-full[full$estalgo!="1param",]
# rm(read4,vecn)
# 
# # read5<-sort(list.files("/project/lagest/OR5_TPEE"))
# # vect<-grep(".csv",read5)
# # tpee<-lapply(1:length(vect), function(x) testFunction(loc="OR5_TPEE/",read5[vect[x]]))
# # tpee<-do.call(rbind,tpee)
# # seqid[!(seqid %in% tpee$sim)]
# # # check2<-tpee[is.na(tpee$In.HSE) | is.na(tpee$Out.HSE) | is.na(tpee$Beta1.HSE),]
# # # length(unique(sort(tpee$sim[is.na(tpee$In.HSE) | is.na(tpee$Out.HSE) | is.na(tpee$Beta1.HSE)])))
# # rm(read5,vect)
# # full<-bind_rows(full,tpee)
# 
# read5<-sort(list.files("/project/lagest/OR5_EE"))
# vect<-grep(".csv",read5)
# eere<-lapply(1:length(vect), function(x) testFunction(loc="OR5_EE/",read5[vect[x]]))
# eere<-do.call(rbind,eere)
# seqid[!(seqid %in% eere$sim)]
# rm(read5,vect)
# 
# full<-bind_rows(full,eere)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/OR5_FullRes.csv",row.names=F)
# rm(full,check1,check2,tpee,eere)
# # Complete 1/25/18
# 
# ## Half-Life Single Parameter = 1 day ##############################################################################
# 
# read4<-sort(list.files("/project/lagest/Half1_full"))
# vecn<-grep(".csv",read4)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="Half1_full/",read4[vecn[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# rm(read4,vecn)
# full<-full[full$estalgo!="1param",]
# # Failed Half1 full - start points
# # 36 61 141 146 156 256 326 366 421 496 516 536 566 581 631 721 746 896 906
# 
# # read5<-sort(list.files("/project/lagest/Half1_TPEE"))
# # vect<-grep(".csv",read5)
# # tpee<-lapply(1:length(vect), function(x) testFunction(loc="Half1_TPEE/",read5[vect[x]]))
# # tpee<-do.call(rbind,tpee)
# # seqid[!(seqid %in% tpee$sim)]
# # rm(read5,vect)
# # # reruns<-c(98,236,241,261,437,442,462,605,698,752,813,850,964)
# # full<-bind_rows(full,tpee)
# 
# read5<-sort(list.files("/project/lagest/Half1_EE"))
# vect<-grep(".csv",read5)
# ee<-lapply(1:length(vect), function(x) testFunction(loc="Half1_EE/",read5[vect[x]]))
# ee<-do.call(rbind,ee)
# seqid[!(seqid %in% ee$sim)]
# rm(read5,vect)
# full<-bind_rows(full,ee)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/Half1_FullRes.csv",row.names=F)
# 
# rm(ee,full,check1,check2)
# #  Completed 1/27/18
# 
# ## Two-Parameter Half-Life = 90,10  ##############################################################################
# 
# read<-sort(list.files("/project/lagest/Out10_full"))
# vecn<-grep(".csv",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="Out10_full/",read[vecn[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# full<-full[full$estalgo!="1param",]
# rm(read,vecn)
# 
# # read5<-sort(list.files("/project/lagest/Out10_TPEE"))
# # vect<-grep(".csv",read5)
# # tpee<-lapply(1:length(vect), function(x) testFunction(loc="Out10_TPEE/",read5[vect[x]]))
# # tpee<-do.call(rbind,tpee)
# # seqid[!(seqid %in% tpee$sim)]
# # full<-bind_rows(full,tpee)
# # rm(read5,vect)
# 
# read5<-sort(list.files("/project/lagest/Out10_EE"))
# vect<-grep(".csv",read5)
# ee<-lapply(1:length(vect), function(x) testFunction(loc="Out10_EE/",read5[vect[x]]))
# ee<-do.call(rbind,ee)
# seqid[!(seqid %in% ee$sim)]
# full<-bind_rows(full,ee)
# rm(read5,vect)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# 
# write.csv(full,"/project/lagest/Out10_FullRes.csv",row.names=F)
# 
# rm(ee,check1,check2,full)
# # Completed TPEE models 3/12/18
# 
# ## Two-Parameter Half-Life = 90,1000  ##############################################################################
# 
# read<-sort(list.files("/project/lagest/Out1k_full"))
# vecn<-grep(".csv",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="Out1k_full/",read[vecn[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# full<-full[full$estalgo!="1param",]
# 
# # read5<-sort(list.files("/project/lagest/Out1k_TPEE"))
# # vect<-grep(".csv",read5)
# # tpee<-lapply(1:length(vect), function(x) testFunction(loc="Out1k_TPEE/",read5[vect[x]]))
# # tpee<-do.call(rbind,tpee)
# # seqid[!(seqid %in% tpee$sim)]
# # full<-bind_rows(full,tpee)
# # rm(read5,vect)
# 
# read5<-sort(list.files("/project/lagest/Out1k_EE"))
# vect<-grep(".csv",read5)
# ee<-lapply(1:length(vect), function(x) testFunction(loc="Out1k_EE/",read5[vect[x]]))
# ee<-do.call(rbind,ee)
# seqid[!(seqid %in% ee$sim)]
# full<-bind_rows(full,ee)
# rm(read5,vect)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# 
# write.csv(full,"/project/lagest/Out1k_FullRes.csv",row.names=F)
# 
# rm(ee,full,check1,check2)
# # completed 3/13/18
# 
# ## Four Risk Profiles in Basecase Scenario  #########################################################################
# 
# read<-sort(list.files("/project/lagest/FourScen_full"))
# vecn<-grep(".csv",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="FourScen_full/",read[vecn[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# full<-full[full$estalgo!="1param",]
# # check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# 
# # read5<-sort(list.files("/project/lagest/FourScen_TPEE"))
# # vect<-grep(".csv",read5)
# # tpee<-lapply(1:length(vect), function(x) testFunction(loc="FourScen_TPEE/",read5[vect[x]]))
# # tpee<-do.call(rbind,tpee)
# # seqid[!(seqid %in% tpee$sim)]
# # # check2<-tpee[is.na(tpee$In.HSE) | is.na(tpee$Out.HSE) | is.na(tpee$Beta1.HSE),]
# # length(unique(sort(tpee$sim[is.na(tpee$In.HSE) | is.na(tpee$Out.HSE) | is.na(tpee$Beta1.HSE)])))
# # # reruns<-c(39,58,64,120,180,240,304,312,314,349,380,408,428,494,623,647,667,696,697,705,726,773,812,841,864,870,908)
# # rm(read5,vect)
# # 
# # full<-bind_rows(full,tpee)
# 
# read5<-sort(list.files("/project/lagest/FourScen_EE"))
# vect<-grep(".csv",read5)
# ee<-lapply(1:length(vect), function(x) testFunction(loc="FourScen_EE/",read5[vect[x]]))
# ee<-do.call(rbind,ee)
# seqid[!(seqid %in% ee$sim)]
# length(unique(sort(ee$sim[is.na(ee$In.HSE) | is.na(ee$Out.HSE) | is.na(ee$Beta1.HSE)])))
# rm(read5,vect)
# 
# 
# full<-bind_rows(full,ee)
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/FourScen_FullRes.csv",row.names=F)
# 
# rm(full,tpee,check1,check2,ee)
# # Complete 1/25/18
# 
# ## Four Risk Profiles with Two-Parameter Half-Life = 90,1000  ########################################################
# 
# read<-sort(list.files("/project/lagest/Out1k4G_full"))
# vecn<-grep(".csv",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="Out1k4G_full/",read[vecn[x]]))
# full<-bind_rows(full)
# full<-full[!(full$estalgo %in% c("1param","2param")),]
# seqid[!(seqid %in% full$sim)] # rerun sim 951
# rm(read,vecn)
# 
# read<-sort(list.files("/project/lagest/Out1k4G_EE"))
# vecn<-grep(".csv",read)
# full2<-lapply(1:length(vecn), function(x) testFunction(loc="Out1k4G_EE/",read[vecn[x]]))
# 
# full2<-do.call(rbind,full2)
# seqid[!(seqid %in% full2$sim)]
# rm(read,vecn)
# 
# full<-bind_rows(full,full2)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/Out1k4G_FullRes.csv",row.names=F)
# 
# rm(full,check1,check2,full2)
# # Completed 3/13/18
# 
# ## Four Risk Profiles with Two-Parameter Half-Life = 90,450  ########################################################
# 
# read<-sort(list.files("/project/lagest/Out450"))
# vecn<-grep(".csv",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="Out450/",read[vecn[x]]))
# full<-bind_rows(full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/Out450_4G_FullRes.csv",row.names=F)
# 
# rm(full,check1,check2)
# # Complete 3/11/18
# 
# ## Four Risk Profiles with Two-Parameter Half-Life = 450,90  ########################################################
# 
# read<-sort(list.files("/project/lagest/In450"))
# vecn<-grep(".csv",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="In450/",read[vecn[x]]))
# full<-bind_rows(full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/In450_4G_FullRes.csv",row.names=F)
# 
# rm(full,check1,check2)
# # Completed 3/12/18
# 
# ## Four Risk Profiles with Two-Parameter Half-Life = 90,30  ########################################################
# 
# read<-sort(list.files("/project/lagest/Out30"))
# vecn<-grep(".csv",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="Out30/",read[vecn[x]]))
# full<-bind_rows(full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/Out30_4G_FullRes.csv",row.names=F)
# 
# rm(full,check1,check2)
# # Completed 3/13/18
# 
# ## Four Risk Profiles with Two-Parameter Half-Life = 90,10  ########################################################
# 
# read<-sort(list.files("/project/lagest/Out10_4G"))
# vecn<-grep(".csv",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="Out10_4G/",read[vecn[x]]))
# full<-bind_rows(full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/Out10_4G_FullRes.csv",row.names=F)
# 
# rm(full,check1,check2)
# # Completed 3/6/18
# 
# ## Simulation 56 in TPEE Four Groups (90,10) failure PLL inspect #######################
# reader2<-sort(list.files("/project/lagest/Out10_4GPLL"))
# vecinfo<-grep("PLL",reader2)
# fullsamp<-lapply(1:length(vecinfo), function(x) testFunction(loc="Out10_4GPLL/",reader2[vecinfo[x]]))
# fullsamp<-do.call(rbind,fullsamp)
# write.csv(fullsamp,"/project/lagest/Out10_4GPLL_sim56.csv",row.names=F)
# 
# rm(fullsamp,reader2,vecinfo)
# 
# # Complete 3/10/18
# 
# ## Four Risk Profiles with One-Parameter Half-Life = 1000  ########################################################
# 
# read<-sort(list.files("/project/lagest/Half1k4G_full"))
# vecn<-grep(".csv",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="Half1k4G_full/",read[vecn[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# full<-full[!(full$estalgo %in% c("1param","2param")),]
# 
# read<-sort(list.files("/project/lagest/Half1k4G_EE"))
# vecn<-grep(".csv",read)
# full2<-lapply(1:length(vecn), function(x) testFunction(loc="Half1k4G_EE/",read[vecn[x]]))
# full2<-do.call(rbind,full2)
# seqid[!(seqid %in% full2$sim)]
# rm(read,vecn)
# 
# full<-bind_rows(full,full2)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/Half1k4G_FullRes.csv",row.names=F)
# 
# rm(full,full2,check1,check2)
# # Complete 1/25/18
# 
# ## Dosing Fits Off of Basecase1  ########################################################
# 
# read<-sort(list.files("/project/lagest/Dose_full"))
# vecn<-grep(".csv",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="Dose_full/",read[vecn[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# 
# read<-sort(list.files("/project/lagest/Dose_Binary"))
# vecn<-grep(".csv",read)
# bin<-lapply(1:length(vecn), function(x) testFunction(loc="Dose_Binary/",read[vecn[x]]))
# bin<-do.call(rbind,bin)
# seqid[!(seqid %in% bin$sim)]
# rm(read,vecn)
# 
# full<-suppressWarnings(bind_rows(full,bin))
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/Dosing_FullRes.csv",row.names=F)
# 
# rm(full,check1,check2)
# # Completed 2/1/18
# 
# ## Multivariate Protracted Exposures BWHS Sims  ########################################################
# 
# read<-sort(list.files("/project/lagest/BWHS_MVSims"))
# vecn<-grep(".csv",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="BWHS_MVSims/",read[vecn[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/BWHS_MVSims_FullRes.csv",row.names=F)
# 
# rm(full,check1,check2)
# # Completed 2/20/18
# 
# ## Multivariate Protracted Exposures Simple-Set BWHS Sims  ########################################################
# 
# read<-sort(list.files("/project/lagest/BWHS_simple_MVSims"))
# vecn<-grep(".csv",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="BWHS_simple_MVSims/",read[vecn[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/BWHS2_MVSims_FullRes.csv",row.names=F)
# 
# rm(full,check1,check2)
# # completed 2/20/18
# 
# ## Four Risk Profiles with Half-Life Single Parameter = 450 days ########################################################
# 
# read<-sort(list.files("/project/lagest/Half450_4G"))
# vecn<-grep(".csv",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="Half450_4G/",read[vecn[x]]))
# full<-bind_rows(full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/Half450_4G_FullRes.csv",row.names=F)
# 
# rm(full,check1,check2)
# # Complete 3/10/18
# 
# ## Four Risk Profiles with Half-Life Single Parameter = 30 days  ########################################################
# 
# read<-sort(list.files("/project/lagest/Half30_4G"))
# vecn<-grep(".csv",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="Half30_4G/",read[vecn[x]]))
# full<-bind_rows(full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/Half30_4G_FullRes.csv",row.names=F)
# 
# rm(full,check1,check2)
# # Completed 3/12/18
# ## Four Risk Profiles with Half-Life Single Parameter = 10 days  ########################################################
# 
# read<-sort(list.files("/project/lagest/Half10_4G"))
# vecn<-grep(".csv",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="Half10_4G/",read[vecn[x]]))
# full<-bind_rows(full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/Half10_4G_FullRes.csv",row.names=F)
# 
# rm(full,check1,check2)
# # Completed 3/7/18
# 
# ## Half-Life Single Parameter = 10  days (3 risk profiles) ########################################################
# 
# read<-sort(list.files("/project/lagest/Half10_full"))
# vecn<-grep(".csv",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="Half10_full/",read[vecn[x]]))
# full<-bind_rows(full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/Half10_FullRes.csv",row.names=F)
# 
# rm(full,check1,check2)
# # Complete 3/10/18
# ## BWHS Sims - Half-Life = 3 months, HR = 1.5 ########################################################
# 
# read<-sort(list.files("/project/lagest/BWHS_MVSims"))
# vecn<-grep("Half3mo_HR50p",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="BWHS_MVSims/",read[vecn[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/FullBWHS_Half3m_HR50p_31JUL2018.csv",row.names=F)
# 
# rm(full,check1,check2)
# # Completed 7/31/18
# 
# ## BWHS Sims - Half-Life = 3 years, HR = 1.5 ########################################################
# 
# read<-sort(list.files("/project/lagest/BWHS_MVSims"))
# vecn<-grep("Half3_HR50p",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="BWHS_MVSims/",read[vecn[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/FullBWHS_Half3y_HR50p_31JUL2018.csv",row.names=F)
# 
# rm(full,check1,check2)
# # Completed 7/31/18
# 
# ## BWHS Sims - Half-Life = 10 years, HR = 1.5 ########################################################
# 
# read<-sort(list.files("/project/lagest/BWHS_MVSims"))
# vecn<-grep("Half10_HR50p",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="BWHS_MVSims/",read[vecn[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# write.csv(full,"/project/lagest/FullBWHS_Half10y_HR50p_31JUL2018.csv",row.names=F)
# 
# rm(full,check1,check2)
# # Completed 7/31/18
# ## BWHS Sims - Half-Life = 3 months, HR = 3 ########################################################
# 
# read<-sort(list.files("/project/lagest/BWHS_MVSims"))
# vecn<-grep("Half3mo_HR3",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="BWHS_MVSims/",read[vecn[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# full2<-manidat(full,0.25,0.25,3)
# write.csv(full,"/project/lagest/FullBWHS_Half3m_HR3_01AUG2018.csv",row.names=F)
# 
# rm(full,full2,check1,check2)
# # Completed 8/1/18
# 
# ## BWHS Sims - Half-Life = 3 years, HR = 3 ########################################################
# 
# read<-sort(list.files("/project/lagest/BWHS_MVSims"))
# vecn<-grep("Half3_HR3",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="BWHS_MVSims/",read[vecn[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# full2<-manidat(full,3,3,3)
# write.csv(full,"/project/lagest/FullBWHS_Half3y_HR3_01AUG2018.csv",row.names=F)
# 
# rm(full,full2,check1,check2)
# # Completed 8/1/18
# 
# ## BWHS Sims - Half-Life = 10 years, HR = 3 ########################################################
# 
# read<-sort(list.files("/project/lagest/BWHS_MVSims"))
# vecn<-grep("Half10_HR3",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="BWHS_MVSims/",read[vecn[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# full2<-manidat(full,10,10,3)
# write.csv(full,"/project/lagest/FullBWHS_Half10y_HR3_01AUG2018.csv",row.names=F)
# 
# rm(full,full2,check1,check2)
# # Completed 8/1/18
# ## BWHS Sims - Half-Life = 20 years, HR = 1.5 ########################################################
# 
# read<-sort(list.files("/project/lagest/BWHS_MVSims"))
# vecn<-grep("Half20_HR50p",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="BWHS_MVSims/",read[vecn[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# full2<-manidat(full,20,20,1.5)
# write.csv(full,"/project/lagest/FullBWHS_Half20y_HR50p_01AUG2018.csv",row.names=F)
# 
# rm(full,full2,check1,check2)
# # Completed 8/1/18
# 
# ## BWHS Sims - Half-Life = 20 years, HR = 3 ########################################################
# 
# read<-sort(list.files("/project/lagest/BWHS_MVSims"))
# vecn<-grep("Half20_HR3",read)
# full<-lapply(1:length(vecn), function(x) testFunction(loc="BWHS_MVSims/",read[vecn[x]]))
# full<-do.call(rbind,full)
# seqid[!(seqid %in% full$sim)]
# rm(read,vecn)
# 
# check1<-full[(is.na(full$In.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="1param",]
# check2<-full[(is.na(full$In.HSE) | is.na(full$Out.HSE) | is.na(full$Beta1.HSE)) & full$estalgo=="2param",]
# full2<-manidat(full,20,20,3)
# write.csv(full,"/project/lagest/FullBWHS_Half20y_HR3_01AUG2018.csv",row.names=F)
# 
# rm(full,full2,check1,check2)
# # Completed 8/1/18

## Basecase Scenario Simulations - New basecase for November 2018 ###################################

# Generated simulations
reader2<-sort(list.files("/project/lagest/Nov2018/BC/")) 
vect<-grep("_gensim",reader2) 
info<-lapply(1:length(vect), function(x) testFunction(loc="Nov2018/BC/",reader2[vect[x]])) 
info<-do.call(rbind,info) 
seqid[!(seqid %in% info$sim)]

siminfo<-unique(info[,c("sim","sim.time","tot.events","tot.n","tot.times","seed")])

# Initialized fits
vect<-grep("_fits",reader2) 
init<-lapply(1:length(vect), function(x) testFunction(loc="Nov2018/BC/",reader2[vect[x]])) 
init<-do.call(rbind,init) 
seqid[!(seqid %in% init$sim)]
init$intlen<-1

init2<-merge(init,siminfo,by="sim")

full12<-manidat(init2[init2$h0==12,],60,60,1.5)
full24<-manidat(init2[init2$h0==24,],60,60,1.5)
full30<-manidat(init2[init2$h0==30,],60,60,1.5)
full60<-manidat(init2[init2$h0==60,],60,60,1.5)
full72<-manidat(init2[init2$h0==72,],60,60,1.5) # best results
full120<-manidat(init2[init2$h0==120,],60,60,1.5)

# Interval analyses
vect<-grep("_interval",reader2) 
inter<-lapply(1:length(vect), function(x) testFunction(loc="Nov2018/BC/",reader2[vect[x]])) 
inter<-do.call(rbind,inter) 
seqid[!(seqid %in% inter$sim)]

inter2<-merge(inter,siminfo,by="sim")

# Combine results for all basecase analyses
info$intlen<-1
full<-suppressWarnings(bind_rows(info,init2,inter2))
rownames(full)<-NULL

write.csv(full,"/project/lagest/Nov2018/Basecase_FullRes_05DEC2018.csv",row.names=F)

## 20-YEAR FOLLOW-UP FOR NEW BASECASE - DECEMBER 2018 ###################################

# Generated simulations
reader2<-sort(list.files("/project/lagest/Nov2018/FU20Y/")) 
vect<-grep("_gensim",reader2) 
info<-lapply(1:length(vect), function(x) testFunction(loc="Nov2018/FU20Y/",reader2[vect[x]])) 
info<-do.call(rbind,info) 
seqid[!(seqid %in% info$sim)]

siminfo<-unique(info[,c("sim","sim.time","tot.events","tot.n","tot.times","seed")])

# 1-Month increment OPEE and TPEE fits
vect<-grep("_fits",reader2) 
init<-lapply(1:length(vect), function(x) testFunction(loc="Nov2018/FU20Y/",reader2[vect[x]])) 
init<-do.call(rbind,init) 
seqid[!(seqid %in% init$sim)]
init$intlen<-1

init2<-merge(init,siminfo,by="sim")

# Interval analyses
vect<-grep("_interval",reader2) 
inter<-lapply(1:length(vect), function(x) testFunction(loc="Nov2018/FU20Y/",reader2[vect[x]])) 
inter<-do.call(rbind,inter) 
seqid[!(seqid %in% inter$sim)]

inter2<-merge(inter,siminfo,by="sim")

# Combine results for all basecase analyses
info$intlen<-1
full<-suppressWarnings(bind_rows(info,init2,inter2))
rownames(full)<-NULL

write.csv(full,"/project/lagest/Nov2018/FU20Y_FullRes_11DEC2018.csv",row.names=F)

