## THIS PROGRAM CONTAINS ADDITIONAL CODE FROM THE DISSERTATION THAT IS NOT ALGORITHM-BASED ####

# source("C:/Users/Hanna/Dropbox/BU Grad/THESIS/Inner_23FEB2018.R")
# source("C:/Users/Hanna/Dropbox/BU Grad/THESIS/plot_scripts.R")


source("C:/Users/gerlovin/Dropbox/BU Grad/THESIS/plot_scripts.R")
require(tikzDevice)
require(ggplot2)
require(xtable)
require(plotrix)
require(RColorBrewer)
require(lattice)
require(animation)
require(magick)
require(plot3D)
require(rgl)
require(plot3Drgl)
require(plotly)
require(gganimate)
require(gridExtra)
require(grDevices)
require(emdbook)
Sys.setenv("plotly_username"="hgerlovin")
Sys.setenv("plotly_api_key"="Tchm2lVyOuNzL9J3fvUW")
require(plyr)
require(dplyr)
require(directlabels)
require(devtools)
install_github("hgerlovin/lagest",force=TRUE)
require(lagest)

# pklist<-gsub("package:", "", search()[grep("package",search())])
# write.bib(entry=pklist,file="C:/Users/Hanna/Dropbox/BU Grad/THESIS/Rcite.bib")

# Solve directly for excess risk reduction ##################
solve.time<-function(beta,D,half.in,half.out,time.in,reduct){
  sEE<-D*(1-exp(-log(2)*time.in/half.in)) 
  s.val1<-beta*sEE# determine the Risk starting point
  s.val<-exp(s.val1) # starting relative risk
  e.val<-s.val-((s.val-1)*reduct) # determine percent reduction of the excess risk
  e.val1<-log(e.val) # end risk
  endEE<-e.val1/beta
  risk.red<-abs(s.val1-e.val1)/s.val1
  ratiov<-e.val1/s.val1 # determine the ratio on the EE scale
  lnr<-log(ratiov) # prepare to solve for t
  t<-lnr/(-log(2)/half.out) # divide by the out parameter
  return(c(start.risk=s.val1,start.relrisk=s.val,time.needed=t,end.risk=e.val1,end.relrisk=e.val,relrisk.red=reduct,risk.red=risk.red,startEE=sEE,endEE=endEE))
}

solve.red<-function(beta,s.val,e.val,half.in,half.out){
  s.val1<-log(s.val) # determine the Risk starting point
  sEE<-s.val1/beta
  e.val1<-log(e.val) # end risk
  endEE<-e.val1/beta
  reduct<-abs(s.val-e.val)/(s.val-1) # determine percent reduction of the excess risk
  risk.red<-abs(s.val1-e.val1)/s.val1
  ratiov<-e.val1/s.val1 # determine the ratio on the EE scale
  lnr<-log(ratiov) # prepare to solve for t
  t<-lnr/(-log(2)/half.out) # divide by the out parameter
  return(c(start.risk=s.val1,start.relrisk=s.val,time.needed=t,end.risk=e.val1,end.relrisk=e.val,relrisk.red=reduct,risk.red=risk.red,startEE=sEE,endEE=endEE))
}

# betabin<-log(2.52)
# betapack<-log(2.74)
# 
# solve.red(beta=log(2.63),s.val=6.5447956,e.val=2.5582798,half.in=5.85,half.out=5.85)
# solve.time(beta=log(2.63),D=1,half.in=5.85,half.out=5.85,time.in=30,reduct=0.5)
# solve.time(beta=log(1.5),D=1,half.in=90,half.out=10,time.in=900,reduct=0.5)

# MAKE EE vs. STANDARD PLOT ###################
g_legend <- function(a.gplot){
  tmp <- ggplot_gtable(ggplot_build(a.gplot))
  leg <- which(sapply(tmp$grobs, function(x) x$name) == "guide-box")
  legend <- tmp$grobs[[leg]]
  return(legend)
}

makeEEplot<-function(h=5.85,Cv,sv,fv,studyt,or,unit="packs/day",lpos="top",cp=NULL){
  nC<-length(Cv)
  
  multi<-data.frame(ScenSpec2(half=h,Cp.vec=Cv,ts.vec=sv,tf.vec=fv,studyt=studyt,OR=or),scen=nC+2,plot=3)
  multi2<-multi[,c("time","currC","scen","plot")]
  
  finic<-multi[,c("time","currD")]
  names(finic)[which(names(finic)=="currD")]<-"currC"
  finic$scen<-nC+1
  finic$plot<-1
  
  slist<-lapply(1:nC,function(q) data.frame(ScenSpec2(half=h,Cp.vec=Cv[q],ts.vec=sv[q],tf.vec=fv[q],studyt=studyt,OR=or),scen=q,plot=2))
  for(y in 1:nC) {
    slist[[y]]$currC<-ifelse(slist[[y]]$time<sv[y],NA,slist[[y]]$currC)
  }
  slist2a<-bind_rows(slist)
  slist2<-na.omit(slist2a[,c("time","currC","scen","plot")])
  
  slist3<-bind_rows(slist2,finic,multi2)
  indi<-lapply(1:nC,function(i) paste0("E[it]^(",i,")==",Cv[i],"~",unit)) # labels for doses
  indi2<-unlist(indi)
  indi3<-sapply(1:nC,function(o) eval(parse(text=label_parsed(indi2[o]))))
  indi2[nC+1]<-""
  indi2[nC+2]<-"Effective Exposure"
  slist3$scen<-factor(slist3$scen,labels=indi2)
  slist3$plot<-factor(slist3$plot,labels=c("Standard Exposure Metric","Individual Effective Exposures","Total Effective Exposure"))
  slist3$OR<-exp(slist3$currC*log(or))
  maxHR<-ceiling(max(slist3$OR,na.rm=T))
  
  chgpts<-sort(unique(c(sv,fv)))
  if(chgpts[length(chgpts)]==studyt) chgpts<-chgpts[-length(chgpts)]
  chgpts<-chgpts[-1] # Don't need start time point
  # The palette with black:
  cbPalette <- c("darkorchid4","red","darkgreen","#E69F00","#56B4E9","#009E73","#F0E442","#0072B2","#D55E00","#CC79A7","#000000","#999999")
  
  p<- ggplot(data=slist3,aes(x=time,y=OR,group=scen)) + 
    geom_line(aes(colour=scen,group=scen))+
    facet_wrap(~plot,ncol=1)+
    labs(y = "Hazard Ratio",x = "Time (in years)",colour="") +
    scale_colour_manual("",breaks=indi,labels=indi3,values=c(cbPalette[1:nC],"black","blue")) + 
    scale_y_continuous(breaks=seq(1,maxHR,1),limits=c(1,maxHR),expand=c(0,0)) +
    scale_x_continuous(breaks=seq(0,studyt,10),expand=c(0,0)) +
    theme_minimal() +
    theme(axis.title.y = element_text(size=14),
          axis.title.x = element_text(size=14),
          legend.text=element_text(size=10), 
          legend.position =lpos,
          strip.text = element_text(size=12,face = "bold"),
          legend.margin=margin(0,0,0,0),
          legend.box.margin=margin(0,0,-10,0),
          # legend.key = element_rect(size = 1, color = 'white'),
          legend.key.size = unit(0.75, 'lines'))
  
  if(length(cp)>0){
    for(r in 1:length(chgpts)){
      loop_input <- paste("geom_vline(aes(xintercept=",chgpts[r],"), linetype='dashed',lwd=0.5)", sep="")
      p <- p + eval(parse(text=loop_input))
    }
  }
  return(p)
}

# GET THE OR FROM A MODEL OBJECT AND THE PRINTOUT BOUNDS ######################
returnOR<-function(modspec,coefname){
  ncoef<-as.numeric(length(coefname))
  OR<-numeric(length=ncoef)
  OR.95CI<-character(length=ncoef)
  Beta<-character(length=ncoef)
  param<-character(length=ncoef)
  
  for(y in 1:ncoef){
    beta.C<-as.numeric(modspec$coefficients[coefname[y]])
    se.C<-as.numeric(summary(modspec)$coefficients[coefname[y],"Std. Error"])
    OR.95L<-round(exp(beta.C-1.96*se.C),3)
    OR.95U<-round(exp(beta.C+1.96*se.C),3)
    
    OR[y]<-round(exp(beta.C),4)
    OR.95CI[y]<-paste0("(",paste0(OR.95L,paste0("-",paste0(OR.95U,")"))))
    Beta[y]<-paste(round(beta.C,4),paste0("(",paste0(round(se.C,3),")")))
    param[y]<-coefname[y]
  }
  resout<-cbind(param=param,Beta.SE=Beta,OR=OR,OR.95CI=OR.95CI)
  modname<-deparse(substitute(modspec))
  return(cbind(resout,logL=round(logLik(modspec),2),AIC=round(AIC(modspec),2),modname))
}

# GET THE HR FROM A MODEL OBJECT AND THE PRINTOUT BOUNDS #############
# MAY ALREADY EXIST IN THE INNER PROGRAM
returnHR<-function(modspec,coefname){
  ncoef<-as.numeric(length(coefname))
  HR<-numeric(length=ncoef)
  HR.95CI<-character(length=ncoef)
  Beta<-character(length=ncoef)
  param<-character(length=ncoef)
  
  for(y in 1:ncoef){
    beta.C<-as.numeric(modspec$coefficients[coefname[y]])
    se.C<-as.numeric(summary(modspec)$coefficients[coefname[y],"se(coef)"])
    HR.95L<-format(round(as.numeric(summary(modspec)$conf.int[coefname[y],"lower .95"]),3),nsmall=3)
    HR.95U<-format(round(as.numeric(summary(modspec)$conf.int[coefname[y],"upper .95"]),3),nsmall=3)
    
    HR[y]<-format(round(as.numeric(summary(modspec)$conf.int[coefname[y],"exp(coef)"]),4),nsmall=4)
    HR.95CI[y]<-paste0("(",paste0(HR.95L,paste0("-",paste0(HR.95U,")"))))
    Beta[y]<-paste(format(round(beta.C,4),nsmall=4),paste0("(",paste0(format(round(se.C,3),nsmall=3),")")))
    param[y]<-coefname[y]
  }
  resout<-cbind(param=param,Beta.SE=Beta,HR=HR,HR.95CI=HR.95CI)
  modname<-deparse(substitute(modspec))
  return(cbind(resout,logL=round(logLik(modspec),2),AIC=round(AIC(modspec),2),modname))
}

# PERFORM OPEE AND TPEE ANALYSES ON THE PREPARED DATA (BWHS) ###################
fitspec<-function(h0=10,datter=coxdat,covar=NULL){
  t1<-grep("time",names(datter),fixed=TRUE)
  t2<-grep("tstop",names(datter),fixed=TRUE)
  case<-grep("event",names(datter),fixed=TRUE)
  cv<-which(names(datter) %in% covar)
  s<-which(names(datter)=="age")
  stdose<-1
  results<-list()
  
  print("OPEE starting")
  st<-proc.time()
  s1p<-find.1half(h0=h0,datter=datter,covar=covar,stratas=c("age"),printer=1)$final.results
  print("Estimating OPEE Hessian Confidence Interval")
  s1p.ci<-BetaH.SEcph(datter=datter,t1=t1,t2=t2,case=case,cv=cv,s=s,h=as.numeric(s1p[6]),stdose=stdose)
  opee.time<-as.numeric(round((proc.time()-st)[3],1))
  rm(st)
  results[[1]]<-cbind(data.frame(t(c(s1p,s1p.ci))),estalgo="1param",fit.time=opee.time)
  print("OPEE Results")
  print(results[[1]])
  
  print("TPEE starting")
  st<-proc.time()
  s2p<-find.2half(h0=h0,datter=datter,tol.ll=1e-4,covar=covar,stratas=c("age"),printer=1)$final.results
  print("Estimating TPEE Hessian Confidence Intervals")
  s2p.ci<-Beta2H.SEcph(datter=datter,t1=t1,t2=t2,case=case,cv=cv,s=s,hin=as.numeric(s2p[6]),hout=as.numeric(s2p[7]),stdose=stdose)
  tpee.time<-as.numeric(round((proc.time()-st)[3],1))
  rm(st)
  results[[2]]<-cbind(data.frame(t(c(s2p,s2p.ci))),estalgo="2param",fit.time=tpee.time)
  print("TPEE Results")
  print(results[[2]])
  
  results<-suppressWarnings(bind_rows(results))
  
  return(results)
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

# Edit functions that produce PLL plots
seed.contour<-function(seednum,issue){
  dat<-read.csv(paste0(getwd(),paste0("/SimulationResults/BaseCase1/failures/PLLv2_seed",paste0(seednum,".csv"))))
  dat$hout<-as.numeric(dat$hout)
  dat$hin<-as.numeric(dat$hin)
  rownames(dat)<-NULL
  dat<-dat[order(dat$hout,dat$hin),]
  
  g<-expand.grid(hin=seq(0,900,5), hout=seq(0,900,5))
  g$z<-dat$logLik[dat$hin==g$hin & dat$hout==g$hout]
  z.matrix<-matrix(g$z, nrow=length(seq(0,900,5)))
  
  #limits for marginal profile likelihood CI
  lower.limit1a <- max(dat$logLik)-(qchisq(.90,1)/2)
  lower.limit1b <- max(dat$logLik)-(qchisq(.95,1)/2)
  lower.limit1c <- max(dat$logLik)-(qchisq(.99,1)/2)
  
  contour(seq(0,900,5),seq(0,900,5),z.matrix, xlab="half.in", ylab="half.out", levels=c(lower.limit1c,lower.limit1b,lower.limit1a), lty=c(3,2,1), col=c("grey80",1,"grey50"), lwd=c(2,2,2))
  
  onep<-dat[dat$hin==dat$hout,]
  max1p<-onep$hin[onep$logLik==max(onep$logLik)]
  
  points(90,90, pch=16, col="blue", cex=1.5)
  lines(seq(0,500,1)~seq(0,500,1),col="blue")
  points(dat$hin[dat$logLik==max(dat$logLik)],dat$hout[dat$logLik==max(dat$logLik)], pch=16, col=2, cex=1.5)
  legend('topright', c('99% marginal CI contour','95% marginal CI contour','90% marginal CI contour','Half Estimate: 1-param Algo','Half Estimates: 2-param PLL','True 1-param Half'), lty=c(3,2,1,NA,NA,NA), col=c("grey80",1,"grey50",3,2,"blue"), lwd=c(2,2,2,NA,NA,NA), pch=c(NA,NA,NA,16,16,16), bty='n', cex=.8,bg='white')
  abline(v=dat$hin[dat$logLik==max(dat$logLik)], col=2, lty=2)
  abline(h=dat$hout[dat$logLik==max(dat$logLik)], col=2, lty=2)
  points(max1p,max1p, pch=16, col=3, cex=1.5)
  title(paste0("PLL Contours BaseCase1 Simulation Seed: ",seednum))
  mtext(issue,side=3)
}

sim.contour<-function(simnum,issue){
  dat<-read.csv(paste0("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SimulationResults/BaseCase1/failures/PLLround3_resim",paste0(simnum,".csv")))
  dat$hout<-as.numeric(dat$hout)
  dat$hin<-as.numeric(dat$hin)
  rownames(dat)<-NULL
  dat<-dat[order(dat$hout,dat$hin),]
  
  g<-expand.grid(hin=c(1,seq(5,900,5)), hout=c(1,seq(5,900,5)))
  g$z<-dat$logLik[dat$hin==g$hin & dat$hout==g$hout]
  z.matrix<-matrix(g$z, nrow=length(c(1,seq(5,900,5))))
  
  #limits for marginal profile likelihood CI
  lower.limit1a <- max(dat$logLik)-(qchisq(.90,1)/2)
  lower.limit1b <- max(dat$logLik)-(qchisq(.95,1)/2)
  lower.limit1c <- max(dat$logLik)-(qchisq(.99,1)/2)
  
  contour(c(1,seq(5,900,5)),c(1,seq(5,900,5)),z.matrix, xlab="half.in", ylab="half.out", levels=c(lower.limit1c,lower.limit1b,lower.limit1a), lty=c(3,2,1), col=c("grey80",1,"grey50"), lwd=c(2,2,2))
  
  onep<-dat[dat$hin==dat$hout,]
  max1p<-onep$hin[onep$logLik==max(onep$logLik)]
  
  xes<-sort(unique(dat$hin))
  check1<-split.data.frame(dat,dat$hin)
  checkin<-do.call(rbind,lapply(1:length(xes), function(t) check1[[t]][which.max(check1[[t]]$logLik),]))
  check2<-split.data.frame(dat,dat$hout)
  checkout<-do.call(rbind,lapply(1:length(xes), function(t) check2[[t]][which.max(check2[[t]]$logLik),]))
  rm(check1,check2)
  
  points(90,90, pch=16, col="darkgoldenrod", cex=1.5)
  points(dat$hin[dat$logLik==max(dat$logLik)],dat$hout[dat$logLik==max(dat$logLik)], pch=16, col=2, cex=1.5)
  legend('topright', c('99% marginal CI contour','95% marginal CI contour','90% marginal CI contour','Half Estimate: 1-param Algo','Half Estimates: 2-param PLL','True 1-param Half','Profile Likelihood for incline','Profile Likelihood for decline'), lty=c(3,2,1,NA,NA,NA,1,1), col=c("grey80",1,"grey50",3,2,"darkgoldenrod","deeppink","blue"), lwd=c(2,2,2,NA,NA,NA,1,1), pch=c(NA,NA,NA,16,16,16,NA,NA), bty='n', cex=.8,bg='white')
  lines(checkin$hout~checkin$hin,col="deeppink")
  lines(checkout$hout~checkout$hin,col="blue")
  points(max1p,max1p, pch=16, col=3, cex=1.5)
  title(paste0("PLL Contours BaseCase1 Simulation: ",simnum))
  mtext(issue,side=3)
}

## Interval analyses #####
opeeintres<-function(df,namer){
  CP.opee.hf<-fmtconvert(100*tapply(df$CP.inh[df$estalgo=="1param"],df$modtype[df$estalgo=="1param"],mean,na.rm=T),2)
  # print("Coverage Half-Life")
  # print(CP.opee.hf)
  
  hf.opee.mu<-fmtconvert(tapply(df$Half.in[df$estalgo=="1param"],df$modtype[df$estalgo=="1param"],mean,na.rm=T),2)
  # print("Mean Half-Life")
  # print(hf.opee.mu)
  
  hf.opee.med<-fmtconvert(tapply(df$Half.in[df$estalgo=="1param"],df$modtype[df$estalgo=="1param"],median,na.rm=T),2)
  # print("Median Half-Life")
  # print(hf.opee.med)
  
  CP.opee.rat<-fmtconvert(100*tapply(df$CP.rat[df$estalgo=="1param"],df$modtype[df$estalgo=="1param"],mean,na.rm=T),2)
  # print("Coverage Ratio")
  # print(CP.opee.rat)
  
  rat.opee.mu<-fmtconvert(tapply(df$Ratio[df$estalgo=="1param"],df$modtype[df$estalgo=="1param"],mean,na.rm=T),2)
  # print("Mean Ratio")
  # print(rat.opee.mu)
  
  fail.opee<-fmtconvert(tapply(df$excl[df$estalgo=="1param"],df$modtype[df$estalgo=="1param"],sum,na.rm=T),0)
  # print("# Failed")
  # print(fail.opee)
  
  CP.nfopee.hf<-fmtconvert(100*tapply(df$CP.inh[df$estalgo=="1param" & df$excl!=1],df$modtype[df$estalgo=="1param" & df$excl!=1],mean,na.rm=T),2)
  # print("Coverage NF Half-Life")
  # print(CP.nfopee.hf)
  
  hf.nfopee.mu<-fmtconvert(tapply(df$Half.in[df$estalgo=="1param" & df$excl!=1],df$modtype[df$estalgo=="1param" & df$excl!=1],mean,na.rm=T),2)
  # print("Mean NF Half-Life")
  # print(hf.nfopee.mu)
  
  hf.nfopee.med<-fmtconvert(tapply(df$Half.in[df$estalgo=="1param" & df$excl!=1],df$modtype[df$estalgo=="1param" & df$excl!=1],median,na.rm=T),2)
  # print("Median NF Half-Life")
  # print(hf.nfopee.med)
  
  CP.nfopee.rat<-fmtconvert(100*tapply(df$CP.rat[df$estalgo=="1param" & df$excl!=1],df$modtype[df$estalgo=="1param" & df$excl!=1],mean,na.rm=T),2)
  # print("Coverage NF Ratio")
  # print(CP.nfopee.rat)
  
  rat.nfopee.mu<-fmtconvert(tapply(df$Ratio[df$estalgo=="1param" & df$excl!=1],df$modtype[df$estalgo=="1param" & df$excl!=1],mean,na.rm=T),2)
  # print("Mean NF Ratio")
  # print(rat.nfopee.mu)
  
  forout<-bind_rows(CP.opee.hf,hf.opee.mu,hf.opee.med,CP.opee.rat,rat.opee.mu,fail.opee,CP.nfopee.hf,hf.nfopee.mu,hf.nfopee.med,CP.nfopee.rat,rat.nfopee.mu)
  rowsnm<-c("CP.Half","Half.mu","Half.med","CP.Ratio","Ratio.mu","N.Fail.OPEE","CP.NF.Half","NF.Half.mu","NF.Half.med","CP.NF.Ratio","NF.Ratio.mu")
  forout<-data.frame(forout)
  rownames(forout)<-rowsnm
  forout<-data.frame(intlen=namer,modtype=c("cph","cph2","pool","pool2"),t(forout))
  forout
}

tpeeintres<-function(df,namer){
  CP.tpee.hf1<-fmtconvert(100*tapply(df$CP.inh[df$estalgo=="2param"],df$modtype[df$estalgo=="2param"],mean,na.rm=T),2)
  # print("Coverage Incline Half-Life")
  # print(CP.tpee.hf1)
  
  hf1.tpee.mu<-fmtconvert(tapply(df$Half.in[df$estalgo=="2param"],df$modtype[df$estalgo=="2param"],mean,na.rm=T),2)
  # print("Mean Incline Half-Life")
  # print(hf1.tpee.mu)
  
  hf1.tpee.med<-fmtconvert(tapply(df$Half.in[df$estalgo=="2param"],df$modtype[df$estalgo=="2param"],median,na.rm=T),2)
  # print("Median Incline Half-Life")
  # print(hf1.tpee.med)
  
  CP.tpee.hf2<-fmtconvert(100*tapply(df$CP.outh[df$estalgo=="2param"],df$modtype[df$estalgo=="2param"],mean,na.rm=T),2)
  # print("Coverage Decline Half-Life")
  # print(CP.tpee.hf2)
  
  hf2.tpee.mu<-fmtconvert(tapply(df$Half.out[df$estalgo=="2param"],df$modtype[df$estalgo=="2param"],mean,na.rm=T),2)
  # print("Mean Decline Half-Life")
  # print(hf2.tpee.mu)
  
  hf2.tpee.med<-fmtconvert(tapply(df$Half.out[df$estalgo=="2param"],df$modtype[df$estalgo=="2param"],median,na.rm=T),2)
  # print("Median Decline Half-Life")
  # print(hf2.tpee.med)
  
  CP.tpee.rat<-fmtconvert(100*tapply(df$CP.rat[df$estalgo=="2param"],df$modtype[df$estalgo=="2param"],mean,na.rm=T),2)
  # print("Coverage Ratio")
  # print(CP.tpee.rat)
  
  rat.tpee.mu<-fmtconvert(tapply(df$Ratio[df$estalgo=="2param"],df$modtype[df$estalgo=="2param"],mean,na.rm=T),2)
  # print("Mean Ratio")
  # print(rat.tpee.mu)
  
  fail.tpee<-fmtconvert(tapply(df$excl[df$estalgo=="2param"],df$modtype[df$estalgo=="2param"],sum,na.rm=T),0)
  # print("# Failed")
  # print(fail.tpee)
  
  CP.nftpee.hf1<-fmtconvert(100*tapply(df$CP.inh[df$estalgo=="2param" & df$excl!=1],df$modtype[df$estalgo=="2param" & df$excl!=1],mean,na.rm=T),2)
  # print("Coverage NF Incline Half-Life")
  # print(CP.nftpee.hf1)
  
  hf1.nftpee.mu<-fmtconvert(tapply(df$Half.in[df$estalgo=="2param" & df$excl!=1],df$modtype[df$estalgo=="2param" & df$excl!=1],mean,na.rm=T),2)
  # print("Mean NF Incline Half-Life")
  # print(hf1.nftpee.mu)
  
  hf1.nftpee.med<-fmtconvert(tapply(df$Half.in[df$estalgo=="2param" & df$excl!=1],df$modtype[df$estalgo=="2param" & df$excl!=1],median,na.rm=T),2)
  # print("Median NF Incline Half-Life")
  # print(hf1.nftpee.med)
  
  CP.nftpee.hf2<-fmtconvert(100*tapply(df$CP.outh[df$estalgo=="2param" & df$excl!=1],df$modtype[df$estalgo=="2param" & df$excl!=1],mean,na.rm=T),2)
  # print("Coverage NF Decline Half-Life")
  # print(CP.nftpee.hf2)
  
  hf2.nftpee.mu<-fmtconvert(tapply(df$Half.out[df$estalgo=="2param" & df$excl!=1],df$modtype[df$estalgo=="2param" & df$excl!=1],mean,na.rm=T),2)
  # print("Mean NF Decline Half-Life")
  # print(hf2.nftpee.mu)
  
  hf2.nftpee.med<-fmtconvert(tapply(df$Half.out[df$estalgo=="2param" & df$excl!=1],df$modtype[df$estalgo=="2param" & df$excl!=1],median,na.rm=T),2)
  # print("Median NF Decline Half-Life")
  # print(hf2.nftpee.med)
  
  CP.nftpee.rat<-fmtconvert(100*tapply(df$CP.rat[df$estalgo=="2param" & df$excl!=1],df$modtype[df$estalgo=="2param" & df$excl!=1],mean,na.rm=T),2)
  # print("Coverage NF Ratio")
  # print(CP.nftpee.rat)
  
  rat.nftpee.mu<-fmtconvert(tapply(df$Ratio[df$estalgo=="2param" & df$excl!=1],df$modtype[df$estalgo=="2param" & df$excl!=1],mean,na.rm=T),2)
  # print("Mean NF Ratio")
  # print(rat.nftpee.mu)
  
  forout<-bind_rows(CP.tpee.hf1,hf1.tpee.mu,hf1.tpee.med,CP.tpee.hf2,hf2.tpee.mu,hf2.tpee.med,CP.tpee.rat,rat.tpee.mu,fail.tpee,CP.nftpee.hf1,hf1.nftpee.mu,hf1.nftpee.med,CP.nftpee.hf2,hf2.nftpee.mu,hf2.nftpee.med,CP.nftpee.rat,rat.nftpee.mu)
  rowsnm<-c("CP.Incline","Incline.mu","Incline.med","CP.Decline","Decline.mu","Decline.med","CP.Ratio","Ratio.mu","N.Fail","CP.NF.Incline","NF.Incline.mu","NF.Incline.med","CP.NF.Decline","NF.Decline.mu","NF.Decline.med","CP.NF.Ratio","NF.Ratio.mu")
  forout<-data.frame(forout)
  rownames(forout)<-rowsnm
  forout<-data.frame(intlen=namer,modtype=c("cph","cph2","pool","pool2"),t(forout))
  forout
}

othintres<-function(df,namer){
  CP.calcC<-fmtconvert(100*tapply(df$CP.rat[df$estalgo=="calcC"],df$modtype[df$estalgo=="calcC"],mean,na.rm=T),2)

  calcC.mu<-fmtconvert(tapply(df$Ratio[df$estalgo=="calcC"],df$modtype[df$estalgo=="calcC"],mean,na.rm=T),2)

  CP.PvsN<-fmtconvert(100*tapply(df$CP.rat[df$estalgo=="CatModDown"],df$modtype[df$estalgo=="CatModDown"],mean,na.rm=T),2)
  
  PvsN.mu<-fmtconvert(tapply(df$Ratio[df$estalgo=="CatModDown"],df$modtype[df$estalgo=="CatModDown"],mean,na.rm=T),2)
  
  CP.CvsN<-fmtconvert(100*tapply(df$CP.rat[df$estalgo=="CatModUp"],df$modtype[df$estalgo=="CatModUp"],mean,na.rm=T),2)
  
  CvsN.mu<-fmtconvert(tapply(df$Ratio[df$estalgo=="CatModUp"],df$modtype[df$estalgo=="CatModUp"],mean,na.rm=T),2)
  
  CP.curr<-fmtconvert(100*tapply(df$CP.rat[df$estalgo=="DoseMod"],df$modtype[df$estalgo=="DoseMod"],mean,na.rm=T),2)
  
  Curr.mu<-fmtconvert(tapply(df$Ratio[df$estalgo=="DoseMod"],df$modtype[df$estalgo=="DoseMod"],mean,na.rm=T),2)
  
  CP.ever<-fmtconvert(100*tapply(df$CP.rat[df$estalgo=="EverMod"],df$modtype[df$estalgo=="EverMod"],mean,na.rm=T),2)
  
  Ever.mu<-fmtconvert(tapply(df$Ratio[df$estalgo=="EverMod"],df$modtype[df$estalgo=="EverMod"],mean,na.rm=T),2)
  
  CP.true<-fmtconvert(100*tapply(df$CP.rat[df$estalgo=="trueEE"],df$modtype[df$estalgo=="trueEE"],mean,na.rm=T),2)
  
  True.mu<-fmtconvert(tapply(df$Ratio[df$estalgo=="trueEE"],df$modtype[df$estalgo=="trueEE"],mean,na.rm=T),2)
  
  forout<-bind_rows(CP.calcC,calcC.mu,CP.PvsN,PvsN.mu,CP.CvsN,CvsN.mu,CP.curr,Curr.mu,CP.ever,Ever.mu,CP.true,True.mu)
  rowsnm<-c("CP.CalcC","CalcC.mu","CP.PvsN","PvsN.mu","CP.CvsN","CvsN.mu","CP.Curr","Curr.mu","CP.Ever","Ever.mu","CP.TrueEE","TrueEE.mu")
  forout<-data.frame(forout)
  rownames(forout)<-rowsnm
  forout<-data.frame(intlen=namer,modtype=c("cph","cph2","pool","pool2"),t(forout))
  forout
}

intaic<-function(dat){
  dat2<-dat[dat$estalgo %in% c("1param","2param","CatModDown","DoseMod","EverMod"),]
  dats<-split.data.frame(dat2,list(dat2$modtype))
  scen.order<-names(dats)
  dats2<-lapply(1:length(scen.order), function(x) split.data.frame(dats[[x]],dats[[x]]$sim))
  dat.aic<-lapply(1:length(scen.order), function(x) sapply(1:length(names(dats2[[x]])), function(q) dats2[[x]][[q]][which.min(dats2[[x]][[q]][,c("AIC")]),c("estalgo")]))
  dat.aic.tab<-lapply(1:length(scen.order), function(a) table(factor(dat.aic[[a]],levels=c("1param","2param","CatModDown","DoseMod","EverMod"))))
  dat.aic.tab<-data.frame(do.call(rbind,dat.aic.tab),row.names=scen.order)
  return(dat.aic.tab)
}
