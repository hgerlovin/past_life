source("C:/Users/Hanna/Dropbox/BU Grad/THESIS/externfun.R")
cox.covs1<-c("bmi","cholmed","highchol","vigexcat2","vigex34","famhxcvd","menostat1","menostatm","agemenlt45","agemen45t49","agemenmiss","alccurr","alcpast","diabetes","hypertension")

coxdat<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/BWHS_COX.csv", header=T)
coxdat<-coxdat[order(-coxdat$time,-coxdat$ID),]
coxdat5<-read.csv(file="C:/Users/Hanna/Dropbox/BU Grad/THESIS/BWHS_COX_subset.csv", header=T)
coxdat5<-coxdat5[order(-coxdat5$time,-coxdat5$ID),]

vsimple<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/BWHS_simplePLL_20FEB2018.csv", header=T)
vfull<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/BWHS_PLL_20FEB2018.csv", header=T)


vsimple$hout<-as.numeric(vsimple$hout)
vsimple$hin<-as.numeric(vsimple$hin)
vfull$hout<-as.numeric(vfull$hout)
vfull$hin<-as.numeric(vfull$hin)
sxes<-sort(unique(vsimple$hin))
sohs<-sort(unique(vsimple$hout))


vfull<-vfull[order(vfull$hin,vfull$hout),]
vsimple<-vsimple[order(vsimple$hin,vsimple$hout),]
rownames(vfull)<-NULL
rownames(vsimple)<-NULL

g<-expand.grid(hout=sohs,hin=sxes)
g$pvar<-vfull$pvar[vfull$hin==g$hin & vfull$hout==g$hout]

g$lls.pack<-vsimple$logLik2[vsimple$hin==g$hin & vsimple$hout==g$hout]
g$llf.pack<-vfull$logLik2[vfull$hin==g$hin & vfull$hout==g$hout]
g$lls.bin<-vsimple$logLik[vsimple$hin==g$hin & vsimple$hout==g$hout]
g$llf.bin<-vfull$logLik[vfull$hin==g$hin & vfull$hout==g$hout]

# FULL PROFILE RESULTS BY SAMPLE AND DOSING ######
gf.bin<-cbind(samp=1,dose=1,combo=1,ll=g$llf.bin,g)
gs.bin<-cbind(samp=2,dose=1,combo=2,ll=g$lls.bin,g)
gf.pack<-cbind(samp=1,dose=2,combo=3,ll=g$llf.pack,g)
gs.pack<-cbind(samp=2,dose=2,combo=4,ll=g$lls.pack,g)

max.fbin<-gf.bin[which.max(gf.bin$ll),] # Smoking max for full sample
max.sbin<-gs.bin[which.max(gs.bin$ll),] # Smoking max for simple sample
max.fpack<-gf.pack[which.max(gf.pack$ll),] # Packs/day max for full sample
max.spack<-gs.pack[which.max(gs.pack$ll),] # Packs/day max for simple sample

z.llf.bin<-matrix(gf.bin$ll, nrow=length(sxes))
z.lls.bin<-matrix(gs.bin$ll, nrow=length(sxes))
z.llf.pack<-matrix(gf.pack$ll, nrow=length(sxes))
z.lls.pack<-matrix(gs.pack$ll, nrow=length(sxes))


gf.bin1<-gf.bin[gf.bin$pvar==1,]
gf.pack1<-gf.pack[gf.pack$pvar==1,]
gs.bin1<-gs.bin[gs.bin$pvar==1,]
gs.pack1<-gs.pack[gs.pack$pvar==1,]

max1.fpack<-gf.pack1[which.max(gf.pack1$ll),] # Packs/day max for full sample
max1.spack<-gs.pack1[which.max(gs.pack1$ll),] # Packs/day max for simple sample
max1.fbin<-gf.bin1[which.max(gf.bin1$ll),] # Smoking max for full sample
max1.sbin<-gs.bin1[which.max(gs.bin1$ll),] # Smoking max for simple sample

k1<-seq(0.25,20,0.25)
gf.bin2<-gf.bin[gf.bin$hin %in% k1 & gf.bin$hout %in% k1,]
gs.bin2<-gs.bin[gs.bin$hin %in% k1 & gs.bin$hout %in% k1,]
gf.pack2<-gf.pack[gf.pack$hin %in% k1 & gf.pack$hout %in% k1,]
gs.pack2<-gs.pack[gs.pack$hin %in% k1 & gs.pack$hout %in% k1,]

gf.bin2[which.max(gf.bin2$ll),] # Smoking max for full sample
gs.bin2[which.max(gs.bin2$ll),] # Smoking max for simple sample
gf.pack2[which.max(gf.pack2$ll),] # Packs/day max for full sample
gs.pack2[which.max(gs.pack2$ll),] # Packs/Day max for simple sample

z2.llf.bin<-matrix(gf.bin2$ll, nrow=length(k1))
z2.lls.bin<-matrix(gs.bin2$ll, nrow=length(k1))
z2.llf.pack<-matrix(gf.pack2$ll, nrow=length(k1))
z2.lls.pack<-matrix(gs.pack2$ll, nrow=length(k1))

gfull<-bind_rows(gf.bin,gf.pack,gs.bin,gs.pack)
max.opee<-tapply(gfull$ll[gfull$pvar==1],gfull$combo[gfull$pvar==1],max)
max.tpee<-tapply(gfull$ll,gfull$combo,max)
gfull$samp<-factor(gfull$samp,labels=c("Full","Restricted"))
gfull$dose<-factor(gfull$dose,labels=c("Binary","Packs/Day"))
gfull$combo<-factor(gfull$combo,labels=c("Full-Binary","Restricted-Binary","Full-Packs/Day","Restricted-Packs/Day"))

max.tpee[1]
llim90j.fbin <- as.numeric(max.tpee[1]-(qchisq(.90,2)/2))
llim95j.fbin <- as.numeric(max.tpee[1]-(qchisq(.95,2)/2))
llim99j.fbin <- as.numeric(max.tpee[1]-(qchisq(.99,2)/2))
binf.tpee<-c(llim90j.fbin,llim95j.fbin,llim99j.fbin) #llim50j,llim75j,llim80j,

max.tpee[2]
llim90j.sbin <- as.numeric(max.tpee[2]-(qchisq(.90,2)/2))
llim95j.sbin <- as.numeric(max.tpee[2]-(qchisq(.95,2)/2))
llim99j.sbin <- as.numeric(max.tpee[2]-(qchisq(.99,2)/2))
bins.tpee<-c(llim90j.sbin,llim95j.sbin,llim99j.sbin) 

max.opee[2]
llim90m.sbin <- as.numeric(max.opee[2]-(qchisq(.90,1)/2))
llim95m.sbin <- as.numeric(max.opee[2]-(qchisq(.95,1)/2))
llim99m.sbin <- as.numeric(max.opee[2]-(qchisq(.99,1)/2))
bins.opee<-c(llim90m.sbin,llim95m.sbin,llim99m.sbin) 

max.opee[1]
llim90m.fbin <- as.numeric(max.opee[1]-(qchisq(.90,1)/2))
llim95m.fbin <- as.numeric(max.opee[1]-(qchisq(.95,1)/2))
llim99m.fbin <- as.numeric(max.opee[1]-(qchisq(.99,1)/2))
binf.opee<-c(llim90m.fbin,llim95m.fbin,llim99m.fbin) 

gfull1<-gfull[gfull$pvar==1,]


## 3D SURFACES FOR BINARY EXPOSURES FOR BOTH SAMPLES #########
z.llf.bin.lim95<-matrix(rep(llim95m.fbin,length(k1)**2),ncol=length(k1))
z.lls.bin.lim95<-matrix(rep(llim95m.sbin,length(k1)**2),ncol=length(k1))

y_temp<-list(
  showgrid=T,
  zeroline=T,
  nticks=10,
  showline=T,
  title="Decline")
x_temp<-list(
  showgrid=T,
  zeroline=T,
  nticks=10,
  showline=T,
  title="Incline")
z_temp<-list(
  showgrid=T,
  zeroline=T,
  nticks=10,
  showline=T,
  title="",
  showticklabels=F,
  showlegend=F)

surf.fbin<-plot_ly(x=k1,y=k1,z=z2.llf.bin,type="surface",showlegend=FALSE, showscale=FALSE) %>%
  add_surface(z = ~z.llf.bin.lim95, opacity=0.7, showlegend=FALSE, showscale=FALSE) %>%   # add_trace(x=z3$x,y=z3$y,z=z3$z) %>%
  layout(title="Profile Log-Likelihood Surface For Full Sample Binary Smoking",
         showlegend=FALSE,
         scene = list(xaxis=x_temp,yaxis=y_temp,zaxis=z_temp,
                      camera = list(eye = list(x = -0.5, y = -3.5, z = 1.25))))
surf.fbin

surf.sbin<-plot_ly(x=k1,y=k1,z=z2.lls.bin,type="surface",showlegend=FALSE, showscale=FALSE) %>%
  add_surface(z = ~z.lls.bin.lim95, opacity=0.7, showlegend=FALSE, showscale=FALSE) %>%   # add_trace(x=z3$x,y=z3$y,z=z3$z) %>%
  layout(title="Profile Log-Likelihood Surface For Restricted Sample Binary Smoking",
         showlegend=FALSE,
         scene = list(xaxis=x_temp,yaxis=y_temp,zaxis=z_temp,
                      camera = list(eye = list(x = -0.5, y = -3.5, z = 1.25))))
surf.sbin

# HALF LIFE OPEE SEARCH BY INITIALIZATION IN RESTRICTED SAMPLE BINARY OUTCOME ######
# starter3b<-find.1half(h0=3,datter=coxdat5,covar=cox.covs1,stratas="age",printer=1)
# starker3b<-data.frame(starter3b$extra)
# 
# starter1b<-find.1half(h0=1,datter=coxdat5,covar=cox.covs1,stratas="age",printer=1)
# starker1b<-data.frame(starter1b$extra)
# 
# starter5b<-find.1half(h0=5,datter=coxdat5,covar=cox.covs1,stratas="age",printer=1)
# starker5b<-data.frame(starter5b$extra)
# 
# starter7b<-find.1half(h0=7,datter=coxdat5,covar=cox.covs1,stratas="age",printer=1)
# starker7b<-data.frame(starter7b$extra)
# 
# rm(starter1b,starter3b,starter5b,starter7b)
# names(starker1b)<-c("hin","ll","beta","id","step")
# names(starker3b)<-c("hin","ll","beta","id","step")
# names(starker5b)<-c("hin","ll","beta","id","step")
# names(starker7b)<-c("hin","ll","beta","id","step")
# 
# write.csv(starker1b,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/OPEE_simp_init1.csv",row.names=F)
# write.csv(starker3b,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/OPEE_simp_init3.csv",row.names=F)
# write.csv(starker5b,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/OPEE_simp_init5.csv",row.names=F)
# write.csv(starker7b,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/OPEE_simp_init7.csv",row.names=F)

# OPEE ALGO PLOTS - RESTRICTED SAMPLE BINARY OUTCOME ##########

starker1b<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/OPEE_simp_init1.csv")
starker3b<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/OPEE_simp_init3.csv")
starker5b<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/OPEE_simp_init5.csv")
starker7b<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/OPEE_simp_init7.csv")

plot.sopee<-ggplot(gfull1[gfull1$combo=="Restricted-Binary",],aes(x=hin, y=ll)) +
  geom_point(colour="black",size=rel(1)) +
  geom_point(data=max1.sbin,aes(x=hin,y=ll),color="blue",size=rel(3)) +
  geom_vline(data=max1.sbin,aes(xintercept=hin),color="blue",linetype=2) +
  scale_x_continuous(limits=c(0,20.5),breaks=seq(0,20,2),expand=c(0,0)) +
  scale_y_continuous(limits=c(-14421,-14404),expand=c(0,0)) +
  ggtitle("Restricted BWHS Sample PLL: Binary Exposure") + 
  labs(y="Log-Likelihood",x ="Half-Life (in years)") + theme_bw() +
  theme(axis.title.y = element_text(vjust=2),
        axis.title.x = element_text(vjust=1),
        axis.text = element_text(size=rel(1.5)),
        axis.title = element_text(size = rel(1.75),face="bold"),
        axis.text.y = element_blank(),
        plot.title=element_text(hjust=0.5,size=rel(2),face="bold"))

png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/SimpleBinaryPLL.png",width=1024,height=768)
plot.sopee +   geom_hline(aes(yintercept=bins.opee[2]),color="darkgreen",linetype=1,size=rel(1)) +
  geom_hline(aes(yintercept=bins.opee[1]),color="darkorchid",linetype=1,size=rel(1)) +
  geom_hline(aes(yintercept=bins.opee[3]),color="red",linetype=1,size=rel(1))
dev.off()

# table(starker1b$step)
so1.0<-plot.sopee + geom_point(data=na.omit(starker1b[starker1b$step==0,]),size=rel(4),color="red",show.legend = F)
so1.1<-plot.sopee + geom_point(data=na.omit(starker1b[starker1b$step==1,]),size=rel(4),color="red",show.legend = F)
so1.2<-plot.sopee + geom_point(data=na.omit(starker1b[starker1b$step==2,]),size=rel(4),color="red",show.legend = F)
so1.3<-plot.sopee + geom_point(data=na.omit(starker1b[starker1b$step==3,]),size=rel(4),color="red",show.legend = F)
so1.4<-plot.sopee + geom_point(data=na.omit(starker1b[starker1b$step==4,]),size=rel(4),color="red",show.legend = F)
so1.5<-plot.sopee + geom_point(data=na.omit(starker1b[starker1b$step==5,]),size=rel(4),color="red",show.legend = F)
so1.6<-plot.sopee + geom_point(data=na.omit(starker1b[starker1b$step==6,]),size=rel(4),color="red",show.legend = F)
so1.7<-plot.sopee + geom_point(data=na.omit(starker1b[starker1b$step==7,]),size=rel(4),color="red",show.legend = F)

# play1<-plot.sopee + geom_point(data=na.omit(starker1b),aes(frame=step),size=rel(4),color="red",show.legend = F)
# gganimate(play1,interval=3,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE1/opee2_start1.gif")

png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE1/OPEE2algo1_0.png",width=1024,height=768)
so1.0
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE1/OPEE2algo1_1.png",width=1024,height=768)
so1.1
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE1/OPEE2algo1_2.png",width=1024,height=768)
so1.2
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE1/OPEE2algo1_3.png",width=1024,height=768)
so1.3
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE1/OPEE2algo1_4.png",width=1024,height=768)
so1.4
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE1/OPEE2algo1_5.png",width=1024,height=768)
so1.5
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE1/OPEE2algo1_6.png",width=1024,height=768)
so1.6
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE1/OPEE2algo1_7.png",width=1024,height=768)
so1.7
dev.off()

table(starker3b$step)
so3.0<-plot.sopee + geom_point(data=na.omit(starker3b[starker3b$step==0,]),size=rel(4),color="red",show.legend = F)
so3.1<-plot.sopee + geom_point(data=na.omit(starker3b[starker3b$step==1,]),size=rel(4),color="red",show.legend = F)
so3.2<-plot.sopee + geom_point(data=na.omit(starker3b[starker3b$step==2,]),size=rel(4),color="red",show.legend = F)
so3.3<-plot.sopee + geom_point(data=na.omit(starker3b[starker3b$step==3,]),size=rel(4),color="red",show.legend = F)
so3.4<-plot.sopee + geom_point(data=na.omit(starker3b[starker3b$step==4,]),size=rel(4),color="red",show.legend = F)
so3.5<-plot.sopee + geom_point(data=na.omit(starker3b[starker3b$step==5,]),size=rel(4),color="red",show.legend = F)
so3.6<-plot.sopee + geom_point(data=na.omit(starker3b[starker3b$step==6,]),size=rel(4),color="red",show.legend = F)
so3.7<-plot.sopee + geom_point(data=na.omit(starker3b[starker3b$step==7,]),size=rel(4),color="red",show.legend = F)

# play3<-plot.sopee + geom_point(data=na.omit(starker3b),aes(frame=step),size=rel(3),color="red",show.legend = F)
# gganimate(play3,interval=3,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE3/opee_start3.gif")

png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE3/OPEE2algo3_0.png",width=1024,height=768)
so3.0
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE3/OPEE2algo3_1.png",width=1024,height=768)
so3.1
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE3/OPEE2algo3_2.png",width=1024,height=768)
so3.2
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE3/OPEE2algo3_3.png",width=1024,height=768)
so3.3
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE3/OPEE2algo3_4.png",width=1024,height=768)
so3.4
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE3/OPEE2algo3_5.png",width=1024,height=768)
so3.5
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE3/OPEE2algo3_6.png",width=1024,height=768)
so3.6
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE3/OPEE2algo3_7.png",width=1024,height=768)
so3.7
dev.off()

# table(starker5b$step)
so5.0<-plot.sopee + geom_point(data=na.omit(starker5b[starker5b$step==0,]),size=rel(4),color="red",show.legend = F)
so5.1<-plot.sopee + geom_point(data=na.omit(starker5b[starker5b$step==1,]),size=rel(4),color="red",show.legend = F)
so5.2<-plot.sopee + geom_point(data=na.omit(starker5b[starker5b$step==2,]),size=rel(4),color="red",show.legend = F)
so5.3<-plot.sopee + geom_point(data=na.omit(starker5b[starker5b$step==3,]),size=rel(4),color="red",show.legend = F)
so5.4<-plot.sopee + geom_point(data=na.omit(starker5b[starker5b$step==4,]),size=rel(4),color="red",show.legend = F)

# play5<-plot.sopee + geom_point(data=na.omit(starker5b),aes(frame=step),size=rel(3),color="red",show.legend = F)
# gganimate(play5,interval=3,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE5/opee_start5.gif")

png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE5/OPEE2algo5_0.png",width=1024,height=768)
so5.0
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE5/OPEE2algo5_1.png",width=1024,height=768)
so5.1
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE5/OPEE2algo5_2.png",width=1024,height=768)
so5.2
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE5/OPEE2algo5_3.png",width=1024,height=768)
so5.3
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE5/OPEE2algo5_4.png",width=1024,height=768)
so5.4
dev.off()

# table(starker7b$step)
so7.0<-plot.sopee + geom_point(data=na.omit(starker7b[starker7b$step==0,]),size=rel(4),color="red",show.legend = F)
so7.1<-plot.sopee + geom_point(data=na.omit(starker7b[starker7b$step==1,]),size=rel(4),color="red",show.legend = F)
so7.2<-plot.sopee + geom_point(data=na.omit(starker7b[starker7b$step==2,]),size=rel(4),color="red",show.legend = F)
so7.3<-plot.sopee + geom_point(data=na.omit(starker7b[starker7b$step==3,]),size=rel(4),color="red",show.legend = F)
so7.4<-plot.sopee + geom_point(data=na.omit(starker7b[starker7b$step==4,]),size=rel(4),color="red",show.legend = F)
so7.5<-plot.sopee + geom_point(data=na.omit(starker7b[starker7b$step==5,]),size=rel(4),color="red",show.legend = F)

# play7<-plot.sopee + geom_point(data=na.omit(starker7b),aes(frame=step),size=rel(3),color="red",show.legend = F)
# gganimate(play7,interval=3,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE7/opee_start7.gif")

png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE7/OPEE2algo7_0.png",width=1024,height=768)
so7.0
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE7/OPEE2algo7_1.png",width=1024,height=768)
so7.1
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE7/OPEE2algo7_2.png",width=1024,height=768)
so7.2
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE7/OPEE2algo7_3.png",width=1024,height=768)
so7.3
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE7/OPEE2algo7_4.png",width=1024,height=768)
so7.4
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE7/OPEE2algo7_5.png",width=1024,height=768)
so7.5
dev.off()


# HALF LIFE TPEE SEARCH BY INITIALIZATION IN RESTRICTED SAMPLE BINARY OUTCOME ######
# tpeestart3b<-find.2half(h0=3,datter=coxdat5,covar=cox.covs1,stratas="age",printer=1)
# tpeestark3b<-data.frame(tpeestart3b$extra)
# 
# tpeestart1b<-find.2half(h0=1,datter=coxdat5,covar=cox.covs1,stratas="age",printer=1)
# tpeestark1b<-data.frame(tpeestart1b$extra)
# 
# tpeestart5b<-find.2half(h0=5,datter=coxdat5,covar=cox.covs1,stratas="age",printer=1)
# tpeestark5b<-data.frame(tpeestart5b$extra)
# 
# tpeestart7b<-find.2half(h0=7,datter=coxdat5,covar=cox.covs1,stratas="age",printer=1)
# tpeestark7b<-data.frame(tpeestart7b$extra)
# 
# rm(tpeestart1b,tpeestart3b,tpeestart5b,tpeestart7b)
# names(tpeestark1b)<-c("hin","hout","ll","beta","id","hname","step")
# names(tpeestark3b)<-c("hin","hout","ll","beta","id","hname","step")
# names(tpeestark5b)<-c("hin","hout","ll","beta","id","hname","step")
# names(tpeestark7b)<-c("hin","hout","ll","beta","id","hname","step")
# 
# write.csv(tpeestark1b,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/TPEE_simp_init1.csv",row.names=F)
# write.csv(tpeestark3b,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/TPEE_simp_init3.csv",row.names=F)
# write.csv(tpeestark5b,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/TPEE_simp_init5.csv",row.names=F)
# write.csv(tpeestark7b,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/TPEE_simp_init7.csv",row.names=F)

# TPEE PLOTS - RESTRICTED SAMPLE BINARY OUTCOME ##############
tpeestark1b<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/TPEE_simp_init1.csv")
tpeestark3b<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/TPEE_simp_init3.csv")
tpeestark5b<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/TPEE_simp_init5.csv")
tpeestark7b<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/TPEE_simp_init7.csv")

plot.stpee<-ggplot(gfull[gfull$combo=="Restricted-Binary",], aes(hin, hout,z=ll)) + 
  geom_raster(aes(fill=ll), show.legend = F) + 
  scale_fill_gradientn(colours = terrain.colors(10)) + 
  geom_contour(breaks=bins.tpee,color="black") + 
  geom_point(data=max.sbin,aes(x=hin,y=hout),color="blue",size=rel(2)) +
  geom_vline(data=max.sbin,aes(xintercept=hin),color="blue",linetype=2) +
  geom_hline(data=max.sbin,aes(yintercept=hout),color="blue",linetype=2) +
  scale_x_continuous(limits=c(0,20.2),breaks=seq(0,20,2),expand=c(0,0)) + 
  scale_y_continuous(limits=c(0,20.2),breaks=seq(0,20,2),expand=c(0,0)) + 
  ggtitle("Restricted BWHS Sample Binary Exposure Contour") + 
  labs(y="Decline Half-Life (in years)",x ="Incline Half-Life (in years)") + 
  theme_bw() +
  theme(axis.title.y = element_text(vjust=2),
        axis.title.x = element_text(vjust=1),
        axis.text = element_text(size = rel(1.5)),
        axis.title = element_text(size = rel(2)),
        plot.title=element_text(hjust=0.5,size=rel(2)))

png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/SimpleBinary_Contour.png",width=1024,height=768)
plot.stpee
dev.off()

# table(tpeestark1b$step)
st1.0<-plot.stpee + geom_point(data=na.omit(tpeestark1b[tpeestark1b$step==0,]),size=rel(4),color="red",show.legend = F)
st1.1<-plot.stpee + geom_point(data=na.omit(tpeestark1b[tpeestark1b$step==1,]),size=rel(4),color="red",show.legend = F)
st1.2<-plot.stpee + geom_point(data=na.omit(tpeestark1b[tpeestark1b$step==2,]),size=rel(4),color="red",show.legend = F)
st1.3<-plot.stpee + geom_point(data=na.omit(tpeestark1b[tpeestark1b$step==3,]),size=rel(4),color="red",show.legend = F)
st1.4<-plot.stpee + geom_point(data=na.omit(tpeestark1b[tpeestark1b$step==4,]),size=rel(4),color="red",show.legend = F)
st1.5<-plot.stpee + geom_point(data=na.omit(tpeestark1b[tpeestark1b$step==5,]),size=rel(4),color="red",show.legend = F)
st1.6<-plot.stpee + geom_point(data=na.omit(tpeestark1b[tpeestark1b$step==6,]),size=rel(4),color="red",show.legend = F)
st1.7<-plot.stpee + geom_point(data=na.omit(tpeestark1b[tpeestark1b$step==7,]),size=rel(4),color="red",show.legend = F)


png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE1/TPEE2algo1_0.png",width=1024,height=768)
st1.0
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE1/TPEE2algo1_1.png",width=1024,height=768)
st1.1
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE1/TPEE2algo1_2.png",width=1024,height=768)
st1.2
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE1/TPEE2algo1_3.png",width=1024,height=768)
st1.3
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE1/TPEE2algo1_4.png",width=1024,height=768)
st1.4
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE1/TPEE2algo1_5.png",width=1024,height=768)
st1.5
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE1/TPEE2algo1_6.png",width=1024,height=768)
st1.6
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE1/TPEE2algo1_7.png",width=1024,height=768)
st1.7
dev.off()


# table(tpeestark3b$step)
st3.0<-plot.stpee + geom_point(data=na.omit(tpeestark3b[tpeestark3b$step==0,]),size=rel(4),color="red",show.legend = F)
st3.1<-plot.stpee + geom_point(data=na.omit(tpeestark3b[tpeestark3b$step==1,]),size=rel(4),color="red",show.legend = F)
st3.2<-plot.stpee + geom_point(data=na.omit(tpeestark3b[tpeestark3b$step==2,]),size=rel(4),color="red",show.legend = F)
st3.3<-plot.stpee + geom_point(data=na.omit(tpeestark3b[tpeestark3b$step==3,]),size=rel(4),color="red",show.legend = F)
st3.4<-plot.stpee + geom_point(data=na.omit(tpeestark3b[tpeestark3b$step==4,]),size=rel(4),color="red",show.legend = F)
st3.5<-plot.stpee + geom_point(data=na.omit(tpeestark3b[tpeestark3b$step==5,]),size=rel(4),color="red",show.legend = F)
st3.6<-plot.stpee + geom_point(data=na.omit(tpeestark3b[tpeestark3b$step==6,]),size=rel(4),color="red",show.legend = F)
st3.7<-plot.stpee + geom_point(data=na.omit(tpeestark3b[tpeestark3b$step==7,]),size=rel(4),color="red",show.legend = F)
st3.8<-plot.stpee + geom_point(data=na.omit(tpeestark3b[tpeestark3b$step==8,]),size=rel(4),color="red",show.legend = F)
st3.9<-plot.stpee + geom_point(data=na.omit(tpeestark3b[tpeestark3b$step==9,]),size=rel(4),color="red",show.legend = F)
st3.10<-plot.stpee + geom_point(data=na.omit(tpeestark3b[tpeestark3b$step==10,]),size=rel(4),color="red",show.legend = F)

png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE3/TPEE2algo3_0.png",width=1024,height=768)
st3.0
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE3/TPEE2algo3_1.png",width=1024,height=768)
st3.1
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE3/TPEE2algo3_2.png",width=1024,height=768)
st3.2
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE3/TPEE2algo3_3.png",width=1024,height=768)
st3.3
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE3/TPEE2algo3_4.png",width=1024,height=768)
st3.4
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE3/TPEE2algo3_5.png",width=1024,height=768)
st3.5
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE3/TPEE2algo3_6.png",width=1024,height=768)
st3.6
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE3/TPEE2algo3_7.png",width=1024,height=768)
st3.7
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE3/TPEE2algo3_8.png",width=1024,height=768)
st3.8
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE3/TPEE2algo3_9.png",width=1024,height=768)
st3.9
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE3/TPEE2algo3_10.png",width=1024,height=768)
st3.10
dev.off()


table(tpeestark5b$step)
st5.0<-plot.stpee + geom_point(data=na.omit(tpeestark5b[tpeestark5b$step==0,]),size=rel(4),color="red",show.legend = F)
st5.1<-plot.stpee + geom_point(data=na.omit(tpeestark5b[tpeestark5b$step==1,]),size=rel(4),color="red",show.legend = F)
st5.2<-plot.stpee + geom_point(data=na.omit(tpeestark5b[tpeestark5b$step==2,]),size=rel(4),color="red",show.legend = F)
st5.3<-plot.stpee + geom_point(data=na.omit(tpeestark5b[tpeestark5b$step==3,]),size=rel(4),color="red",show.legend = F)
st5.4<-plot.stpee + geom_point(data=na.omit(tpeestark5b[tpeestark5b$step==4,]),size=rel(4),color="red",show.legend = F)
st5.5<-plot.stpee + geom_point(data=na.omit(tpeestark5b[tpeestark5b$step==5,]),size=rel(4),color="red",show.legend = F)

png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE5/TPEE2algo5_0.png",width=1024,height=768)
st5.0
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE5/TPEE2algo5_1.png",width=1024,height=768)
st5.1
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE5/TPEE2algo5_2.png",width=1024,height=768)
st5.2
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE5/TPEE2algo5_3.png",width=1024,height=768)
st5.3
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE5/TPEE2algo5_4.png",width=1024,height=768)
st5.4 
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE5/TPEE2algo5_5.png",width=1024,height=768)
st5.5
dev.off()

table(tpeestark7b$step)
st7.0<-plot.stpee + geom_point(data=na.omit(tpeestark7b[tpeestark7b$step==0,]),size=rel(4),color="red",show.legend = F)
st7.1<-plot.stpee + geom_point(data=na.omit(tpeestark7b[tpeestark7b$step==1,]),size=rel(4),color="red",show.legend = F)
st7.2<-plot.stpee + geom_point(data=na.omit(tpeestark7b[tpeestark7b$step==2,]),size=rel(4),color="red",show.legend = F)
st7.3<-plot.stpee + geom_point(data=na.omit(tpeestark7b[tpeestark7b$step==3,]),size=rel(4),color="red",show.legend = F)
st7.4<-plot.stpee + geom_point(data=na.omit(tpeestark7b[tpeestark7b$step==4,]),size=rel(4),color="red",show.legend = F)
st7.5<-plot.stpee + geom_point(data=na.omit(tpeestark7b[tpeestark7b$step==5,]),size=rel(4),color="red",show.legend = F)
st7.6<-plot.stpee + geom_point(data=na.omit(tpeestark7b[tpeestark7b$step==6,]),size=rel(4),color="red",show.legend = F)
st7.7<-plot.stpee + geom_point(data=na.omit(tpeestark7b[tpeestark7b$step==7,]),size=rel(4),color="red",show.legend = F)

png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE7/TPEE2algo7_0.png",width=1024,height=768)
st7.0
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE7/TPEE2algo7_1.png",width=1024,height=768)
st7.1
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE7/TPEE2algo7_2.png",width=1024,height=768)
st7.2
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE7/TPEE2algo7_3.png",width=1024,height=768)
st7.3
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE7/TPEE2algo7_4.png",width=1024,height=768)
st7.4
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE7/TPEE2algo7_5.png",width=1024,height=768)
st7.5
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE7/TPEE2algo7_6.png",width=1024,height=768)
st7.6
dev.off()
png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE7/TPEE2algo7_7.png",width=1024,height=768)
st7.7
dev.off()



# HALF LIFE OPEE SEARCH BY INITIALIZATION IN FULL SAMPLE BINARY OUTCOME ######
# starter3a<-find.1half(h0=3,datter=coxdat,covar=cox.covs1,stratas="age",printer=1)
# starker3a<-data.frame(starter3a$extra)
# 
# starter1a<-find.1half(h0=1,datter=coxdat,covar=cox.covs1,stratas="age",printer=1)
# starker1a<-data.frame(starter1a$extra)
# 
# starter5a<-find.1half(h0=5,datter=coxdat,covar=cox.covs1,stratas="age",printer=1)
# starker5a<-data.frame(starter5a$extra)
# 
# starter7a<-find.1half(h0=7,datter=coxdat,covar=cox.covs1,stratas="age",printer=1)
# starker7a<-data.frame(starter7a$extra)
# 
# rm(starter1a,starter3a,starter5a,starter7a)
# 
# names(starker1a)<-c("hin","ll","beta","id","step")
# names(starker3a)<-c("hin","ll","beta","id","step")
# names(starker5a)<-c("hin","ll","beta","id","step")
# names(starker7a)<-c("hin","ll","beta","id","step")
# 
# write.csv(starker1a,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/OPEE_full_init1.csv",row.names=F)
# write.csv(starker3a,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/OPEE_full_init3.csv",row.names=F)
# write.csv(starker5a,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/OPEE_full_init5.csv",row.names=F)
# write.csv(starker7a,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/OPEE_full_init7.csv",row.names=F)

# OPEE PLOTS - FULL SAMPLE BINARY OUTCOME ############

# Profile Likelihood Background Plot #
plot.fopee<-ggplot(gfull1[gfull1$combo=="Full-Binary",],aes(x=hin, y=ll)) +
  geom_line(colour="black",size=2) +
  geom_point(data=max1.fbin,aes(x=hin,y=ll),color="blue",size=3) +
  geom_vline(data=max1.fbin,aes(xintercept=hin),color="blue",linetype=2) +
  scale_x_continuous(limits=c(0,20.5),breaks=seq(0,20,2),expand=c(0,0)) +
  scale_y_continuous(limits=c(-17533,-17513),expand=c(0,0)) +
  ggtitle("Full BWHS Sample PLL: Binary Exposure") + 
  labs(y="Log-Likelihood",x ="Half-Life (in years)") + theme_bw() +
  theme(axis.title.y = element_text(vjust=2),
        axis.title.x = element_text(vjust=1),
        axis.text = element_text(size=14),
        axis.title = element_text(size =16),
        axis.text.y = element_blank(),
        plot.title=element_text(hjust=0.5,size=18))

png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/FullBinaryPLL.png")
plot.fopee +   geom_hline(aes(yintercept=binf.opee[2]),color="darkgreen",linetype=1,lwd=1) +
  geom_hline(aes(yintercept=binf.opee[1]),color="darkorchid",linetype=1,lwd=1) +
  geom_hline(aes(yintercept=binf.opee[3]),color="red",linetype=1,lwd=1)
dev.off()

starker1a<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/OPEE_full_init1.csv")
starker3a<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/OPEE_full_init3.csv")
starker5a<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/OPEE_full_init5.csv")
starker7a<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/OPEE_full_init7.csv")

starker1a$init<-1
starker3a$init<-3
starker5a$init<-5
starker7a$init<-7
allopee<-bind_rows(starker1a,starker3a,starker5a,starker7a)
maxstep<-max(allopee$step)

fixset<-function(inme){
  newn<-maxstep-max(inme$step)
  inme2<-inme[inme$step==max(inme$step),]
  if(newn!=0){
    extrastep<-inme2[which.max(inme2$ll),]
    list_dfs <- list()
    for(i in 1:newn) {
      list_dfs[[i]] <- extrastep
    }
    # combine them all with do.call
    my_big_df <- do.call(rbind, list_dfs)
    extram <- group_by(my_big_df, step) %>%  mutate(id2 = row_number())
    extram$step<-extram$step+extram$id2
    extram<-extram[,-length(colnames(extram))]
    newdf<-bind_rows(inme,extram)
  }else{
    newdf<-inme
  }
  return(newdf)
}

starker1<-fixset(inme=starker1a)
starker3<-fixset(inme=starker3a)
starker5<-fixset(inme=starker5a)
starker7<-fixset(inme=starker7a)

png(filename="C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE1/OPEEalgo1_%02d.png")
for (i in seq(0, maxstep,1)){
  print(plot.fopee + geom_point(data=na.omit(starker1[starker1$step==i,]),size=4,color="red",show.legend = F)+ geom_hline(aes(yintercept=binf.opee[2]),color="darkgreen",linetype=1,lwd=1))
}
dev.off()

png(filename="C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE3/OPEEalgo3_%02d.png")
for (i in seq(0, maxstep,1)){
  print(plot.fopee + geom_point(data=na.omit(starker3[starker3$step==i,]),size=rel(4),color="red",show.legend = F) + geom_hline(aes(yintercept=binf.opee[2]),color="darkgreen",linetype=1,lwd=1))
}
dev.off()

png(filename="C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE5/OPEEalgo5_%02d.png")
for (i in seq(0, maxstep,1)){
  print(plot.fopee + geom_point(data=na.omit(starker5[starker5$step==i,]),size=rel(4),color="red",show.legend = F)+ geom_hline(aes(yintercept=binf.opee[2]),color="darkgreen",linetype=1,lwd=1))
}
dev.off()

png(filename="C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/OPEE7/OPEEalgo7_%02d.png")
for (i in seq(0, maxstep,1)){
  print(plot.fopee + geom_point(data=na.omit(starker7[starker7$step==i,]),size=rel(4),color="red",show.legend = F)+ geom_hline(aes(yintercept=binf.opee[2]),color="darkgreen",linetype=1,lwd=1))
}
dev.off()



# HALF LIFE TPEE SEARCH BY INITIALIZATION IN FULL SAMPLE BINARY OUTCOME ######
# tpeestart3a<-find.2half(h0=3,datter=coxdat,covar=cox.covs1,stratas="age",printer=1)
# tpeestark3a<-data.frame(tpeestart3a$extra)
# 
# tpeestart1a<-find.2half(h0=1,datter=coxdat,covar=cox.covs1,stratas="age",printer=1)
# tpeestark1a<-data.frame(tpeestart1a$extra)
# 
# tpeestart5a<-find.2half(h0=5,datter=coxdat,covar=cox.covs1,stratas="age",printer=1)
# tpeestark5a<-data.frame(tpeestart5a$extra)
# 
# tpeestart7a<-find.2half(h0=7,datter=coxdat,covar=cox.covs1,stratas="age",printer=1)
# tpeestark7a<-data.frame(tpeestart7a$extra)
# 
# rm(tpeestart1a,tpeestart3a,tpeestart5a,tpeestart7a)
# names(tpeestark1a)<-c("hin","hout","ll","beta","id","hname","step")
# names(tpeestark3a)<-c("hin","hout","ll","beta","id","hname","step")
# names(tpeestark5a)<-c("hin","hout","ll","beta","id","hname","step")
# names(tpeestark7a)<-c("hin","hout","ll","beta","id","hname","step")
# 
# write.csv(tpeestark1a,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/TPEE_full_init1.csv",row.names=F)
# write.csv(tpeestark3a,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/TPEE_full_init3.csv",row.names=F)
# write.csv(tpeestark5a,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/TPEE_full_init5.csv",row.names=F)
# write.csv(tpeestark7a,"C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/TPEE_full_init7.csv",row.names=F)

# TPEE PLOTS - FULL SAMPLE BINARY OUTCOME ############
check1a<-split.data.frame(gf.bin,gf.bin$hin)
checkin<-do.call(rbind,lapply(1:length(sxes), function(t) check1a[[t]][which.max(check1a[[t]]$ll),]))
rm(check1a)

check2a<-split.data.frame(gf.bin,gf.bin$hout)
checkout<-do.call(rbind,lapply(1:length(sxes), function(t) check2a[[t]][which.max(check2a[[t]]$ll),]))
rm(check2a)

tpeestark1a<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/TPEE_full_init1.csv")
tpeestark3a<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/TPEE_full_init3.csv")
tpeestark5a<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/TPEE_full_init5.csv")
tpeestark7a<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/THESIS/SmokeCVD_Manuscript/AlgoRes/TPEE_full_init7.csv")

binf.tpee<-round(binf.tpee,2)
plot.ftpee<-ggplot(gfull[gfull$combo=="Full-Binary",], aes(hin, hout,z=ll)) + 
  geom_raster(aes(fill=ll), show.legend = F) + 
  scale_fill_gradientn(colours = terrain.colors(10)) + 
  geom_contour(aes(colour=..level..),breaks=binf.tpee,color="black") + 
  geom_point(data=max.fbin,aes(x=hin,y=hout),color="grey30",size=2) +
  geom_vline(data=max.fbin,aes(xintercept=hin),color="grey30",linetype=2) +
  geom_hline(data=max.fbin,aes(yintercept=hout),color="grey30",linetype=2) +
  scale_x_continuous(limits=c(0,20.2),breaks=seq(0,20,2),expand=c(0,0)) + 
  scale_y_continuous(limits=c(0,20.2),breaks=seq(0,20,2),expand=c(0,0)) + 
  ggtitle("Full BWHS Sample Contour Plot: Binary Exposure") + 
  labs(y="Decline Half-Life (in years)",x ="Incline Half-Life (in years)") + 
  theme_bw() +
  theme(axis.title.y = element_text(vjust=2),
        axis.title.x = element_text(vjust=1),
        axis.text = element_text(size =14),
        axis.title = element_text(size =16),
        plot.title=element_text(hjust=0.5,size=18))

p2<-plot.ftpee +
  geom_line(data=checkin,aes(x=hin,y=hout),color="blue",lwd=1.2,show.legend = T)+
  geom_line(data=checkout[checkout$hin<20,],aes(x=hin,y=hout),color="magenta",lty=2,lwd=1.2,show.legend = T) #+
  # annotate("text", x = 18.5, y = 11, label = "90% CI")+
  # annotate("text", x = 12, y = 12, label = "95% CI")+
  # annotate("text", x = 12, y = 14, label = "99% CI")
direct.label(p2, list("far.from.others.borders", colour='black'))

png("C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/FullBin_TPEEContour.png")
p2
dev.off()

tpee1a.full<-p2 + geom_point(data=na.omit(tpeestark1a),aes(frame=step),size=rel(4),color="red",show.legend = F)
gganimate(tpee1a.full,interval=3,"tpee1afull.gif")
tpee3a.full<-p2 + geom_point(data=na.omit(tpeestark3a),aes(frame=step),size=rel(4),color="red",show.legend = F)
gganimate(tpee3a.full,interval=3,"tpee3afull.gif")
tpee5a.full<-p2 + geom_point(data=na.omit(tpeestark5a),aes(frame=step),size=rel(4),color="red",show.legend = F)
gganimate(tpee5a.full,interval=3,"tpee5afull.gif")
tpee7a.full<-p2 + geom_point(data=na.omit(tpeestark7a),aes(frame=step),size=rel(4),color="red",show.legend = F)
gganimate(tpee7a.full,interval=3,"tpee7afull.gif")

# Search Animations ####
# table(tpeestark1a$step)
maxstep<-max(c(tpeestark1a$step,tpeestark3a$step,tpeestark5a$step,tpeestark7a$step))
tpee1<-fixset(inme=tpeestark1a)
tpee3<-fixset(inme=tpeestark3a)
tpee5<-fixset(inme=tpeestark5a)
tpee7<-fixset(inme=tpeestark7a)


png(filename="C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE1/TPEEalgo1_%02d.png")
for (i in seq(0, maxstep,1)){
  print(plot.ftpee + 
          geom_point(data=na.omit(tpee1[tpee1$step==i,]),size=rel(4),color="red",show.legend = F) +    
    geom_line(data=checkin,aes(x=hin,y=hout),color="blue",lwd=1.2,show.legend = T) +
    geom_line(data=checkout[checkout$hin<20,],aes(x=hin,y=hout),color="magenta",lty=2,lwd=1.2,show.legend = T))
}
dev.off()

# table(tpeestark3a$step)
png(filename="C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE3/TPEEalgo3_%02d.png")
for (i in seq(0, maxstep,1)){
  print(plot.ftpee + 
          geom_point(data=na.omit(tpee3[tpee3$step==i,]),size=rel(4),color="red",show.legend = F) +    
          geom_line(data=checkin,aes(x=hin,y=hout),color="blue",lwd=1.2,show.legend = T) +
          geom_line(data=checkout[checkout$hin<20,],aes(x=hin,y=hout),color="magenta",lty=2,lwd=1.2,show.legend = T))
}
dev.off()

png(filename="C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE5/TPEEalgo5_%02d.png")
for (i in seq(0, maxstep,1)){
  print(plot.ftpee + 
          geom_point(data=na.omit(tpee5[tpee5$step==i,]),size=rel(4),color="red",show.legend = F) +    
          geom_line(data=checkin,aes(x=hin,y=hout),color="blue",lwd=1.2,show.legend = T) +
          geom_line(data=checkout[checkout$hin<20,],aes(x=hin,y=hout),color="magenta",lty=2,lwd=1.2,show.legend = T))
}
dev.off()

png(filename="C:/Users/Hanna/Dropbox/BU Grad/THESIS/DefensePrep/Plots/TPEE7/TPEEalgo7_%02d.png")
for (i in seq(0, maxstep,1)){
  print(plot.ftpee + 
          geom_point(data=na.omit(tpee7[tpee7$step==i,]),size=rel(4),color="red",show.legend = F) +    
          geom_line(data=checkin,aes(x=hin,y=hout),color="blue",lwd=1.2,show.legend = T) +
          geom_line(data=checkout[checkout$hin<20,],aes(x=hin,y=hout),color="magenta",lty=2,lwd=1.2,show.legend = T))
}
dev.off()



#########################################
## FULL BWHS CONTOUR PLOT, BINARY SMOKING - OUTPUT AS TEX ######################
check1a<-split.data.frame(gf.bin,gf.bin$hin)
checkin<-do.call(rbind,lapply(1:length(sxes), function(t) check1a[[t]][which.max(check1a[[t]]$ll),]))
rm(check1a)

check2a<-split.data.frame(gf.bin,gf.bin$hout)
checkout<-do.call(rbind,lapply(1:length(sxes), function(t) check2a[[t]][which.max(check2a[[t]]$ll),]))
rm(check2a)

tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/FullContourBinary2.tex")
plot.con1<-contour(sxes,sxes,t(z.llf.bin), xlab="", ylab="", levels=c(llim99j.fbin,llim95j.fbin,llim90j.fbin), lty=c(3,2,1), col=c("grey20",1,"grey50"), lwd=c(2,2,2),axes=FALSE)
axis(side=1, at=seq(0,20,5), labels=seq(0,20,5))
axis(side=2, at=seq(0,20,5), labels=seq(0,20,5))
max.con1<-points(max.fbin$hin,max.fbin$hout, pch=17, col="red", cex=2)
pllin.con1<-lines(checkin$hout~checkin$hin,col="blue")
pllout.con1<-lines(checkout$hout[checkout$hin<20]~checkout$hin[checkout$hin<20],col=6,lty=2)
# title(main="Joint Profile Log-Likelihood Contours \nfor Smoking Exposure By 2 Lag Parameters",outer=TRUE,line=-3)
title(xlab="Incline Parameter \n(in half-life years)",outer=TRUE,line=-2)
title(ylab="Decline Parameter \n(in half-life years)",outer=TRUE,line=-2)
# legend(locator(1), ncol=2,c('99% CI','95% CI','90% CI','Incline PLL','Decline PLL','Maximum LogL'), lty=c(3,2,1,1,2,NA), col=c("grey20",1,"grey50","blue",6,"red"), lwd=c(2,2,2,1,1,NA), bty='n',pch=c(NA,NA,NA,NA,NA,17), bg="white",cex=.8)
legend(1,24, ncol=2,c('99\\% CI','95\\% CI','90\\% CI','Incline PLL','Decline PLL','Maximum LogL'), lty=c(3,2,1,1,2,NA), col=c("grey20",1,"grey50","blue",6,"red"), lwd=c(2,2,2,1,1,NA), bty='n',pch=c(NA,NA,NA,NA,NA,17), bg="white")
dev.off()


## SETUP OUTPUT FOR SIMPLE BWHS CONTOUR PLOTS ######################

check1b<-split.data.frame(gs.bin,gs.bin$hin)
checkin2<-do.call(rbind,lapply(1:length(sxes), function(t) check1b[[t]][which.max(check1b[[t]]$ll),]))
rm(check1b)

check2b<-split.data.frame(gs.bin,gs.bin$hout)
checkout2<-do.call(rbind,lapply(1:length(sxes), function(t) check2b[[t]][which.max(check2b[[t]]$ll),]))
rm(check2b)


## Restricted BWHS CONTOUR PLOT, BINARY SMOKING - OUTPUT AS TEX ######################
tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/SimpleContourBinary.tex")
plot.con2<-contour(sxes,sxes,t(z.lls.bin), xlab="", ylab="", levels=c(llim99j.sbin,llim95j.sbin,llim90j.sbin), lty=c(3,2,1), col=c("grey20",1,"grey50"), lwd=c(2,2,2),axes=FALSE)
axis(side=1, at=seq(0,20,5), labels=seq(0,20,5))
axis(side=2, at=seq(0,20,5), labels=seq(0,20,5))
max.con1<-points(max.sbin$hin,max.sbin$hout, pch=17, col="red", cex=2)
pllin.con1<-lines(checkin2$hout~checkin2$hin,col="blue")
pllout.con1<-lines(checkout2$hout[checkout2$hin<20]~checkout2$hin[checkout2$hin<20],col=6,lty=2)
title(main="Joint Profile Log-Likelihood Contours \nfor Smoking Exposure By 2 Lag Parameters",outer=TRUE,line=-3)
title(xlab="Incline Parameter \n(in half-life years)",outer=TRUE,line=-2)
title(ylab="Decline Parameter \n(in half-life years)",outer=TRUE,line=-2)
# legend(locator(1), ncol=2,c('99% CI','95% CI','90% CI','Incline PLL','Decline PLL','Maximum LogL'), lty=c(3,2,1,1,2,NA), col=c("grey20",1,"grey50","blue",6,"red"), lwd=c(2,2,2,1,1,NA), bty='n',pch=c(NA,NA,NA,NA,NA,17), bg="white",cex=.8)
legend(1,20, ncol=2,c('99\\% CI','95\\% CI','90\\% CI','Incline PLL','Decline PLL','Maximum LogL'), lty=c(3,2,1,1,2,NA), col=c("grey20",1,"grey50","blue",6,"red"), lwd=c(2,2,2,1,1,NA), bty='n',pch=c(NA,NA,NA,NA,NA,17), bg="white")
dev.off()

####################################################

# OCM PLOT ####################
ocm<-ScenSpec(half=90,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=1800)

p <- ggplot(ocm, aes(x = time)) + 
  geom_line(aes(y = currC),lwd=2) + 
  scale_y_continuous(limits=c(0,1.5)) + 
  geom_vline(aes(xintercept=900),linetype=2)+
  labs(y = "Plasma Level, C",x = "Time, t") + 
  theme_bw() + 
  theme(legend.position ="none", 
        legend.title = element_blank(), 
        axis.title = element_text(size=rel(2)),
        axis.title.x = element_text(hjust=0),
        axis.text = element_blank()) + 
  annotate("text", x = 900, y = 1.1, label = "Steady State Level - after 4-5 half-lives",size=rel(8))+
  annotate("text", x = 1000, y = 0, label = "t=S",size=rel(8)) 
p
tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/OCM.tex",height=5,width=10)
p
dev.off()

# SETUP MULTI-DOSE PACKS AND INTRO TO EE PLOTS ############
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
  theme_bw() +
  theme(axis.title.y = element_text(vjust=2),
        axis.title.x = element_text(vjust=1),
        axis.title = element_text(size = rel(0.8)),
        axis.text = element_text(size = rel(0.6)),
        plot.title=element_text(size = rel(0.8),vjust=0,hjust=0.5))

p2<- p1 +  geom_line(data=na.omit(scen1),aes(x=time,y = OR, color="d1"),color="darkorchid",size=1) + geom_vline(aes(xintercept=20),linetype="dotted",lwd=0.5)
p2

p3<- p2 + geom_line(data=na.omit(scen2),aes(x=time,y = OR, color="d2"),color="red",size=1) + geom_vline(aes(xintercept=60),linetype="dotted",lwd=0.5)
p3

p4<- p3 + geom_line(data=na.omit(scen3),aes(x=time,y = OR, color="d3"),color="green3",size=1) + ggtitle("Individual Effective Exposures")
p4

p5<-p4 + geom_line(data=na.omit(scen.multi),aes(x=time,y = OR, color="Effective Exposure"),color="blue",size=1,linetype=2)
p5

p6<-p1 + geom_line(data=na.omit(scen.multi),aes(x=time,y = OR, color="Effective Exposure"),color="blue",size=1,linetype=2) + geom_vline(aes(xintercept=20),linetype="dotted",lwd=0.5)+ geom_vline(aes(xintercept=60),linetype="dotted",lwd=0.5)+ ggtitle("Total Effective Exposure")
p6

p7<-p1 + annotate("segment", x = 1,xend=20, y = 6.9169,yend=6.9169,color="darkorchid",lwd=1.5) +
  annotate("segment", x = 20,xend=60, y = 2.63,yend=2.63,color="red",lwd=1.5) +
  annotate("segment", x = 60,xend=80, y = 6.9169,yend=6.9169,color="green3",lwd=1.5) +
  # geom_line(data=na.omit(scen.step),
  #                  aes(x=time,y = OR, color="Standard Measure"),
  #                  color="black",size=1,linetype=1) +
  geom_vline(aes(xintercept=20),linetype="dotted",lwd=0.5)+ 
  geom_vline(aes(xintercept=60),linetype="dotted",lwd=0.5)+ 
  ggtitle("Standard Exposure Metric") 
p7

# OUTPUT MULTI-DOSE PACKS AND INTRO TO EE PLOTS ############

tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/MultiDosePacks.tex",width=2.4,height=2.8)
p5
dev.off()

tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/EEonly.tex",width=2.4,height=1.4)
print(p6)
dev.off()
tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/EEindividual.tex",width=2.4,height=1.4)
print(p4)
dev.off()
tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/StandardMultiD.tex",width=2.4,height=1.4)
print(p7)
dev.off()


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
## OUTPUT PLOT FOR INTERPRETATION PARADIGM SECTION #################
base1.up<-ScenSpec(half=5.85,st.dose=1,baser=0.1,OR=2.63,Cp.vec=1,ts.vec=0,tf.vec=20,intlen=1,studyt=20)
base1.down<-ScenSpec(half=5.85,st.dose=1,baser=0.1,OR=2.63,Cp.vec=1,ts.vec=-30,tf.vec=0,intlen=1,studyt=20)
base1.up$odds<-exp(base1.up$currC*log(2.63))
base1.down$odds<-exp(base1.down$currC*log(2.63))
base1.up2<-ScenSpec(half=5.85,st.dose=1,baser=0.1,OR=2.63,Cp.vec=2,ts.vec=0,tf.vec=20,intlen=1,studyt=20)
base1.up2$odds<-exp(base1.up2$currC*log(2.63))
base1.down2<-ScenSpec(half=5.85,st.dose=1,baser=0.1,OR=2.63,Cp.vec=2,ts.vec=-30,tf.vec=0,intlen=1,studyt=20)
base1.down2$odds<-exp(base1.down2$currC*log(2.63))
base1.down$scen<-"1 pack/day"
base1.down2$scen<-"2 packs/day"
base1.up$scen<-"base1.up"
base1.up2$scen<-"base1.up2"
oldfullset<-bind_rows(base1.down,base1.down2)


fullset<-bind_rows(base1.up,base1.up2,base1.down,base1.down2)
fullset$up<-ifelse(fullset$scen %in% c("base1.up","base1.up2"),1,0)
fullset$up<-factor(fullset$up,labels=c("Down","Up"))
subset<-fullset[fullset$up=="Down",]

solve.time(beta=log(2.63),D=1,half.in=5.85,half.out=5.85,time.in=30,reduct=0.5)
solve.time(beta=log(2.63),D=2,half.in=5.85,half.out=5.85,time.in=30,reduct=0.5)
solve.red(beta=log(2.63),s.val=6.5447956,e.val=2.5582798,half.in=5.85,half.out=5.85)

p1<-data.frame(time=4.1256855,currC=0.5958011,odds=0.7791399,scen="1 pack/day",up="Down")
p2<-data.frame(time=2.9295094,currC=1.3730434,odds=2.7723978,scen="2 packs/day",up="Down")
p3<-data.frame(time=5.85,currC=0.9714072,odds=1.5582798,scen="2 packs/day",up="Down")
p3b<-data.frame(time=0,currC=1.9428144,odds=5.5447956,scen="2 packs/day",up="Down")
p <- ggplot(subset, aes(x = time, group=scen)) + 
  geom_line(aes(y = currC+1,group=scen,colour=scen),linetype=2) + 
  geom_line(aes(y = odds,group=scen,colour=scen))  +
  scale_y_continuous(limits=c(1,7),breaks=seq(1,7,1),
                     sec.axis = sec_axis(~.-1, name = "Effective Exposure (dashed lines)",breaks=seq(0,6,1))) + 
  scale_colour_manual(values = c("blue","orangered","red","darkgreen")) + 
  labs(y = "Hazard Ratio (solid lines)",
       x = "Time (in years)",colour = "Basecase Type") + 
  theme_bw() + 
  theme(legend.position =c(0.7,0.7), 
        legend.title = element_blank(), 
        axis.title = element_text(size=rel(1.5)),
        axis.text = element_text(size=rel(1.2))) + 
  geom_point(data = p1,aes(x=time,y=odds+1), 
             colour="dodgerblue2",shape=17,size=rel(2)) +
  geom_point(data = p2,aes(x=time,y=odds+1), 
             colour="firebrick4",fill="firebrick4",shape=23,size=rel(2)) + 
  annotate("rect", xmin = p2$time-0.5, 
           xmax = p2$time+0.5, ymin = p2$odds+0.85, 
           ymax = p2$odds+1.15, 
           colour = "firebrick4",fill="firebrick4",alpha=0.2) + 
  annotate("rect", 
           xmin = p1$time-0.5, 
           xmax = p1$time+0.5, 
           ymin = p1$odds+0.85, 
           ymax = p1$odds+1.15, 
           colour = "dodgerblue2",fill="dodgerblue2",alpha=0.2) + 
  geom_point(data=p3,aes(x=time,y=odds+1),
             colour="grey30",
             shape=22,size=rel(2),fill="grey30") + 
  geom_point(data=p3b,aes(x=time,y=odds+1),
             colour="grey30",
             shape=22,size=rel(2),fill="grey30") + 
  geom_hline(data=p3,aes(yintercept=odds+1),colour="grey30") +
  annotate("text", x = 3, y = 6.6,
           label = "HR=6.5, time=0") +
  annotate("text", x = 6, y = 3.8, 
           label = "HR=3.78, time=2.93")+
  annotate("text", x = 3.5, y = 1.2, 
           label = "HR=1.78, time=4.13")+
  annotate("text", x = 8, y = 2.8, 
           label = "HR=2.6, time=5.85")+
  annotate("segment", x = 2.5,xend=4, y = 1.4,yend=1.7)

p

tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/InterpretationPlot2.tex")
p
dev.off()

jpeg("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/InterpretationPlot2.jpeg")
p
dev.off()

# Data Generation Slide #############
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

base1.ctrl$traj<-3
base1.down$traj<-2
base1.up$traj<-1
base1.on$traj<-4
basecase<-bind_rows(base1.ctrl,base1.down,base1.up)
basecase$scen<-"BC1"
basecase$traj<-factor(basecase$traj,labels=c("Up","Down","Ctrl"))
p1 <- ggplot(basecase, aes(x = time, group=traj)) + 
  geom_line(aes(y = currC,group=traj,colour=traj),lwd=1.2) + 
  geom_line(data=base1.on,aes(y=currC, colour="On"),linetype=2, lwd=1.1)+
  scale_colour_manual(values = c("Up"="darkgreen","Down"="darkviolet","Ctrl"="red","On"="blue")) + 
  labs(y = "Effective Exposure",
       x = "Time (in days)",
       colour = "") + theme_bw() +
  theme(legend.position ="top", legend.title = element_blank(), 
        strip.text = element_text(size=18), 
        axis.title.y = element_text(size=18), 
        axis.title.y.right = element_text(size=18),  
        axis.title.x = element_text(size=18),
        axis.text = element_text(size=14),
        legend.text=element_text(size=18,vjust=2),
        legend.margin = margin(0, 0, 0, -10))

tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/SimPlot.tex")
p1
dev.off()

# Information Hypothesis Slide ######################

half1k.up<-ScenSpec(half=1000,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
half1k.up<-half1k.up[half1k.up$time!=0,]
half1k.down<-ScenSpec(half=1000,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=0,intlen=1,studyt=900)
half1k.down<-half1k.down[half1k.down$time!=0,]
half1k.ctrl<-ScenSpec(half=1000,st.dose=1,baser=0.1,OR=1.5,Cp.vec=0,ts.vec=0,tf.vec=900,intlen=1,studyt=900)
half1k.ctrl<-half1k.ctrl[half1k.ctrl$time!=0,]
half1k.up$odds<-exp(half1k.up$currC*log(1.5))
half1k.down$odds<-exp(half1k.down$currC*log(1.5))
half1k.ctrl$odds<-exp(half1k.ctrl$currC*log(1.5))

half1k.ctrl$traj<-"Ctrl"
half1k.down$traj<-"Down"
half1k.up$traj<-"Up"
hf1kset<-bind_rows(half1k.ctrl,half1k.down,half1k.up)
hf1kset$scen<-"Half1k"

hf1k4g.on<-ScenSpec(half=1000,st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=900,intlen=1,studyt=900)
hf1k4g.on<-hf1k4g.on[hf1k4g.on$time!=0,]
hf1k4g.on$odds<-exp(hf1k4g.on$currC*log(1.5))

hf1k4g.on$traj<-"On"
hf1kset4g<-bind_rows(half1k.ctrl,half1k.down,half1k.up,hf1k4g.on)
hf1kset4g$scen<-"Half1k4G"


p2 <- ggplot(hf1kset, aes(x = time, group=traj)) + 
  geom_line(aes(y = currC,group=traj,colour=traj),lwd=1.2) + 
  geom_line(data=hf1k4g.on,aes(y=currC, colour="On"),linetype=2, lwd=1.1)+
  scale_y_continuous(limits=c(0,1))+
  scale_colour_manual(values = c("Up"="darkgreen","Down"="darkviolet","Ctrl"="red","On"="blue")) + 
  labs(y = "Effective Exposure",
       x = "Time (in days)",
       colour = "") + theme_bw() +
  theme(legend.position ="top", legend.title = element_blank(), 
        strip.text = element_text(size=18), 
        axis.title.y = element_text(size=18), 
        axis.title.y.right = element_text(size=18),  
        axis.title.x = element_text(size=18),
        axis.text = element_text(size=14),
        legend.text=element_text(size=18,vjust=2),
        legend.margin = margin(0, 0, 0, -10))

p2

tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/Half1k.tex")
p2
dev.off()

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
out10.ctrl$traj<-"Ctrl"
out10set<-bind_rows(out10.up,out10.down,out10.ctrl)
out10set$scen<-"Out10"

out10.on<-ScenSpec2(half=c(90,10),st.dose=1,baser=0.1,OR=1.5,Cp.vec=1,ts.vec=-900,tf.vec=900,intlen=1,studyt=900)
out10.on<-out10.on[out10.on$time!=0,]
out10.on$odds<-exp(out10.on$currC*log(1.5))

out10.on$traj<-"On"



p3 <- ggplot(out10set, aes(x = time, group=traj)) + 
  geom_line(aes(y = currC,group=traj,colour=traj),lwd=1.2) + 
  geom_line(data=out10.on,aes(y=currC, colour="On"),linetype=2, lwd=1.1)+
  scale_y_continuous(limits=c(0,1))+
  scale_colour_manual(values = c("Up"="darkgreen","Down"="darkviolet","Ctrl"="red","On"="blue")) + 
  labs(y = "Effective Exposure",
       x = "Time (in days)",
       colour = "") + theme_bw() +
  theme(legend.position ="top", legend.title = element_blank(), 
        strip.text = element_text(size=18), 
        axis.title.y = element_text(size=18), 
        axis.title.y.right = element_text(size=18),  
        axis.title.x = element_text(size=18),
        axis.text = element_text(size=14),
        legend.text=element_text(size=18,vjust=2),
        legend.margin = margin(0, 0, 0, -10))

p3

tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/Out10.tex")
p3
dev.off()
####################################################
# Make rotating animation of both curves #################

setwd("C:\\Users\\Hanna\\Dropbox\\BU Grad\\THESIS\\SmokeCVD_Manuscript\\TempPlots")
png(filename="fullbin%03d.png", width=500, height=500)
for (i in seq(360, 5 ,-5)){
  print(wireframe(ll ~ hin * hout, data = gf.bin, 
                  screen = list(z = i, x = -90, y=0),
                  scales = list(col="black",font=1,
                                z = list(draw = FALSE),
                                distance=c(0.5,0.5,0.5)),
                  xlab = list("Incline"), 
                  ylab = list("Decline"),
                  zlab = list("Log-Likelihood",rot=90),
                  drape=TRUE,shade=TRUE,colorkey = FALSE,
                  par.settings =  list(axis.line = list(col = 'transparent'))))
}
dev.off()

png(filename="restbin%03d.png", width=500, height=500)
for (i in seq(360, 5 ,-5)){
  print(wireframe(ll ~ hin * hout, data = gs.bin, 
                  screen = list(z = i, x = -90, y=0),
                  scales = list(col="black",font=1,
                                z = list(draw = FALSE),
                                distance=c(0.5,0.5,0.5)),
                  xlab = list("Incline"), 
                  ylab = list("Decline"),
                  zlab = list("Log-Likelihood",rot=90),
                  drape=TRUE,shade=TRUE,colorkey = FALSE,
                  par.settings =  list(axis.line = list(col = 'transparent'))))
}
dev.off()

# convert png to gif using ImageMagick
shell("convert -delay 30 full*.png full_bin.gif")
# convert png to gif using ImageMagick
shell("convert -delay 30 rest*.png rest_bin.gif")

####################################################
## SIMULATION RESULTS PLOTS FOR DEFENSE SLIDES #######################
# ## FULL RESULTS READ FILE ##############################################
fullres<-read.csv("C:/Users/Hanna/Dropbox/BU Grad/Thesis/SimulationResults/AllSimResults_27MAR2018.csv")
fullres$scen<-factor(fullres$scen)

nopee<-fmtconvert(tapply(fullres$excl[fullres$estalgo=="1param"],fullres$scen[fullres$estalgo=="1param"],sum),0)
ntpee<-fmtconvert(tapply(fullres$excl[fullres$estalgo=="2param"],fullres$scen[fullres$estalgo=="2param"],sum),0)
InputRatio<-tapply(fullres$rat,fullres$scen,mean)
TrueIn<-tapply(fullres$h1,fullres$scen,mean)
TrueOut<-tapply(fullres$h2,fullres$scen,mean)
TrueN<-tapply(fullres$nsize,fullres$scen,mean)
TrueTraj<-tapply(fullres$ntraj,fullres$scen,mean)
TrueHalf<-ifelse(TrueIn==TrueOut,TrueIn,paste0("(",paste0(TrueIn,paste0(",",paste0(TrueOut,")")))))
useorder<-c("BC1","N1k","N10k","N100k","FourG","NoUp","DoseMods","HR1","HR10p","HR20p","HR5","Half1","Half10","Half10.4G","Half30.4G","Half450.4G","Half1k","Half1k4G","MVmono","MVmulti","Out10","Out10.4G","Out30.4G","In450.4G","Out450.4G","Out1k","Out1k4G")

## Calculating Percent Bias ##############
fullres$diff1a<-(fullres$Half.in-fullres$h1)/fullres$h1
fullres$diff1b<-(fullres$Half.in-fullres$h1)
fullres$diff2a<-(fullres$Half.out-fullres$h2)/fullres$h2
fullres$diff2b<-(fullres$Half.out-fullres$h2)
fullres$diff3a<-(fullres$Ratio-fullres$rat)/fullres$rat
fullres$diff3b<-(fullres$Ratio-fullres$rat)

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
rm(HalfEst,HalfEst2,side,top)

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
rm(HalfEstb,HalfEstb2,side,top)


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

rm(Half.in.Est,Half.in.Est2,side,top)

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
rm(Half.out.Est,Half.out.Est2,side,top)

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
rm(Half.in.Estb,Half.in.Estb2,side,top)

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
rm(Half.out.Estb2,Half.out.Estb,side,top)

# Estimated Risk Ratios by EE Algorithm and Standard Metric types ####

AllRat<-tapply(fullres$Ratio,list(fullres$scen,fullres$estalgo),mean)
AllRat<-round(AllRat[,!(colnames(AllRat) %in% c("1paramBin","2paramBin","FixHalf:1","FixHalf:10","FixHalf:100","FixHalf:1000"))],4)
top<-colnames(AllRat)
side<-rownames(AllRat)
AllRat2<-lapply(1:length(AllRat[1,]), function(q) sapply(1:length(AllRat[,q]), function(c) fmtconvert(AllRat[c,q],2)))
AllRat<-do.call(cbind,AllRat2)
colnames(AllRat)<-c("OPEE.HR.mu","TPEE.HR.mu","PvsN.HR.mu","CvsN.HR.mu","Curr.HR.mu","Ever.HR.mu","trueEE.HR.mu")
rownames(AllRat)<-side

MedRat<-tapply(fullres$Ratio,list(fullres$scen,fullres$estalgo),median)
MedRat<-round(MedRat[,!(colnames(MedRat) %in% c("1paramBin","2paramBin","FixHalf:1","FixHalf:10","FixHalf:100","FixHalf:1000"))],4)
top<-colnames(MedRat)
side<-rownames(MedRat)
MedRat2<-lapply(1:length(MedRat[1,]), function(q) sapply(1:length(MedRat[,q]), function(c) fmtconvert(MedRat[c,q],2)))
MedRat<-do.call(cbind,MedRat2)
colnames(MedRat)<-c("OPEE.HR.med","TPEE.HR.med","PvsN.HR.med","CvsN.HR.med","Curr.HR.med","Ever.HR.med","trueEE.HR.med")
rownames(MedRat)<-side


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


MedRatb<-tapply(fullres$Ratio[fullres$excl!=1],list(fullres$scen[fullres$excl!=1],fullres$estalgo[fullres$excl!=1]),median)
MedRatb<-round(MedRatb[,!(colnames(MedRatb) %in% c("1paramBin","2paramBin","FixHalf:1","FixHalf:10","FixHalf:100","FixHalf:1000"))],4)
top<-colnames(MedRatb)
side<-rownames(MedRatb)
MedRatb2<-lapply(1:length(MedRatb[1,]), function(q) sapply(1:length(MedRatb[,q]), function(c) fmtconvert(MedRatb[c,q],2)))
MedRatb<-do.call(cbind,MedRatb2)
colnames(MedRatb)<-c("OPEE.HR.nfmed","TPEE.HR.nfmed","PvsN.HR.nfmed","CvsN.HR.nfmed","Curr.HR.nfmed","Ever.HR.nfmed","trueEE.HR.nfmed")
rownames(MedRatb)<-side

rm(AllRatb,AllRat2b,side,top)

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

## - Incline TPEE Across 1000 sims vs. Non-failed ####
in2.cp<-100*round(tapply(fullres$CP.inh[fullres$estalgo=="2param"],fullres$scen[fullres$estalgo=="2param"],mean),3)
nof2.in2.cp<-100*round(tapply(fullres$CP.inh[fullres$estalgo=="2param" & fullres$excl!=1],fullres$scen[fullres$estalgo=="2param" & fullres$excl!=1],mean),3)

## - Decline TPEE Across 1000 sims vs. Non-failed ####
out2.cp<-100*round(tapply(fullres$CP.outh[fullres$estalgo=="2param"],fullres$scen[fullres$estalgo=="2param"],mean),3)
nof2.out2.cp<-100*round(tapply(fullres$CP.outh[fullres$estalgo=="2param" & fullres$excl!=1],fullres$scen[fullres$estalgo=="2param" & fullres$excl!=1],mean),3)


## FINALIZE COVERAGE PROBABILITY TABLES - TPEE ###########

TPEE.CPtab<-cbind(in2.cp,out2.cp,rat2.cp,ntpee,nof2.in2.cp,nof2.out2.cp,nof2.rat2.cp)
colnames(TPEE.CPtab)<-c("Incline","Decline","Risk Ratio","\\# Failed","NF Incline","NF Decline","NF Risk Ratio")

## MINIMUM AIC FOR EXPOSURE METRICS ESTIMATED ####################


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

rat1.cp2<-cbind(rat1.cp,TrueIn,TrueOut,TrueN,TrueTraj,InputRatio,TrueHalf,metric="OPEE")
rat2.cp2<-cbind(rat2.cp,TrueIn,TrueOut,TrueN,TrueTraj,InputRatio,TrueHalf,metric="TPEE")
PvN.CP2<-cbind(PvN.CP,TrueIn,TrueOut,TrueN,TrueTraj,InputRatio,TrueHalf,metric="PvN")
CvN.CP2<-cbind(CvN.CP,TrueIn,TrueOut,TrueN,TrueTraj,InputRatio,TrueHalf,metric="CvN")
curr.CP2<-cbind(curr.CP,TrueIn,TrueOut,TrueN,TrueTraj,InputRatio,TrueHalf,metric="Curr")
ever.CP2<-cbind(ever.CP,TrueIn,TrueOut,TrueN,TrueTraj,InputRatio,TrueHalf,metric="Ever")
nof1.rat1.cp2<-cbind(nof1.rat1.cp,TrueIn,TrueOut,TrueN,TrueTraj,InputRatio,TrueHalf,metric="nfOPEE")
nof2.rat2.cp2<-cbind(nof2.rat2.cp,TrueIn,TrueOut,TrueN,TrueTraj,InputRatio,TrueHalf,metric="nfTPEE")
HRresb<-rbind(rat1.cp2,rat2.cp2,PvN.CP2,CvN.CP2,curr.CP2,ever.CP2,nof1.rat1.cp2,nof2.rat2.cp2)

HRresb2<-cbind(Scen=rownames(HRresb),HRresb)
rownames(HRresb2)<-NULL
HRresb2<-data.frame(HRresb2)
HRresb2$TrueN<-as.numeric(as.character(HRresb2$TrueN))
HRresb2$TrueIn<-as.numeric(as.character(HRresb2$TrueIn))
HRresb2$TrueOut<-as.numeric(as.character(HRresb2$TrueOut))
HRresb2$rat1.cp<-as.numeric(as.character(HRresb2$rat1.cp))
HRresb2$metric<-factor(HRresb2$metric)

unames2<-c("Param","Scen","TrueIn","TrueOut","TrueN","TrueTraj","InputRatio","OPEE.CP","OPEE.bias","OPEE.nfCP","OPEE.nfbias","OPEE.nfail","TPEE.CP","TPEE.bias","TPEE.nfCP","TPEE.nfbias","TPEE.nfail")

simtaba<-simtab[,unames2]
rownames(simtaba)<-NULL
simtaba<-data.frame(simtaba)
simtaba$TrueN<-as.numeric(as.character(simtaba$TrueN))
simtaba$TrueIn<-as.numeric(as.character(simtaba$TrueIn))
simtaba$TrueOut<-as.numeric(as.character(simtaba$TrueOut))
simtaba$OPEE.CP<-as.numeric(as.character(simtaba$OPEE.CP))
simtaba$TPEE.CP<-as.numeric(as.character(simtaba$TPEE.CP))
simtaba$OPEE.bias<-as.numeric(as.character(simtaba$OPEE.bias))
simtaba$TPEE.bias<-as.numeric(as.character(simtaba$TPEE.bias))
simtaba$OPEE.nfCP<-as.numeric(as.character(simtaba$OPEE.nfCP))
simtaba$TPEE.nfCP<-as.numeric(as.character(simtaba$TPEE.nfCP))
simtaba$OPEE.nfbias<-as.numeric(as.character(simtaba$OPEE.nfbias))
simtaba$TPEE.nfbias<-as.numeric(as.character(simtaba$TPEE.nfbias))


# OPEE Coverage by Sample Size ####################
byn<-simtaba[simtaba$Scen %in% c("N1k","N10k","BC1","N100k"),]
byn

opeecp.byn<-ggplot(byn[byn$Param!="Decline",], aes(x = TrueN, group=Param)) +
  geom_line(aes(y = OPEE.nfCP,group=Param,colour=Param))+
  geom_hline(aes(yintercept = 95),color="black")+
  geom_point(aes(y = OPEE.nfCP,group=Param,colour=Param))+
  geom_line(aes(y = TPEE.nfCP,group=Param,colour=Param),linetype=2)+
  geom_point(aes(y = TPEE.nfCP,group=Param,colour=Param))+  
  labs(y = "OPEE Coverage (solid)",x = "Sample Size",colour = "") + 
  scale_y_continuous(limits=c(80,100),expand=c(0,0),
                     sec.axis=sec_axis(~.,name="TPEE Coverage (dashed)"))+
  scale_x_continuous(limits=c(0,101000),breaks=c(1000,30000,100000),expand=c(0,0))+
  theme_bw()+
  theme(legend.position = "top",
        axis.text = element_text(size=rel(0.7)),
        axis.title.y = element_text(vjust=0), 
        axis.title.y.right = element_text(vjust=1), 
        axis.title.x = element_text(vjust=2),
        axis.title= element_text(size=rel(1)),
        legend.text=element_text(size=rel(0.8),vjust=2),
        legend.margin = margin(0, 0, -10, 0))

tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/EEAlgoByN.tex",height=2.4,width=2.4)
opeecp.byn
dev.off()

## OPEE and TPEE Coverage - By Single Half-Life Scenarios ########
byhalf<-simtaba[simtaba$Scen %in% c("Half1","Half10","Half10.4G","Half30.4G","BC1","FourG","Half450.4G","Half1k","Half1k4G"),]
byhalf$TrueTraj<-factor(byhalf$TrueTraj,labels=c("3-Groups","4-Groups"))

byhalf4<-byhalf[byhalf$TrueTraj=="4-Groups",]

eealgo.by4ghalf<-ggplot(byhalf4, aes(x = TrueIn, group=Param)) +  
  geom_line(aes(y = OPEE.nfCP,group=Param,colour=Param))+
  geom_point(aes(y = OPEE.nfCP,group=Param,colour=Param))+
  geom_hline(aes(yintercept = 95),color="black")+
  geom_line(aes(y = TPEE.nfCP,group=Param,colour=Param),linetype=2)+
  geom_point(aes(y = TPEE.nfCP,group=Param,colour=Param))+  
  scale_x_continuous(limit=c(0,1010),expand=c(0,0))+
  labs(x = "True Half-Life (in days)",
       y = "OPEE Coverage (solid)",colour = "") +
  scale_y_continuous(limits=c(80,100),expand=c(0,0),
                     sec.axis=sec_axis(~.,name="TPEE Coverage (dashed)"))+
  theme_bw()+
  theme(legend.position = "top",
        axis.text = element_text(size=rel(0.7)),
        axis.title.y = element_text(vjust=0), 
        axis.title.y.right = element_text(vjust=1), 
        axis.title.x = element_text(vjust=2),
        axis.title= element_text(size=rel(1)),
        legend.text=element_text(size=rel(0.8),vjust=2),
        legend.margin = margin(0, 0, -10, 0))

tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/EEAlgoBy4GHalf.tex",height=2.4,width=2.4)
eealgo.by4ghalf
dev.off()
# jpeg("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/EEAlgoBy4GHalf.jpeg")
# eealgo.by4ghalf
# dev.off()


## OPEE and TPEE Coverage - By Two Half-Lives Scenarios ########
byout<-simtaba[simtaba$Scen %in% c("Out10","Out10.4G","Out30.4G","BC1","FourG","Out450.4G","Out1k","Out1k4G"),]
byout$TrueTraj<-factor(byout$TrueTraj,labels=c("3-Groups","4-Groups"))

byout4<-byout[byout$TrueTraj=="4-Groups",]
byout4$OPEE.nfCP[byout4$Scen=="FourG" & byout4$Param=="Decline"]<-92.3

eealgo.by4gout<-ggplot(byout4, aes(x = TrueOut, group=Param)) + 
  geom_line(aes(y = OPEE.nfCP,group=Param,colour=Param))+
  geom_point(aes(y = OPEE.nfCP,group=Param,colour=Param))+
  geom_line(aes(y = TPEE.nfCP,group=Param,colour=Param),linetype=2)+
  geom_point(aes(y = TPEE.nfCP,group=Param,colour=Param))+  
  geom_hline(aes(yintercept = 95),color="black")+
  labs(x = "True Decline (in days, Incline=90 days)",
       y = "OPEE Coverage (solid)",colour = "") +
  scale_y_continuous(limits=c(0,100),expand=c(0,0),
                     sec.axis=sec_axis(~.,name="TPEE Coverage (dashed)"))+
  theme_bw()+
  theme(legend.position = "top",
        axis.text = element_text(size=rel(0.7)),
        axis.title.y = element_text(vjust=0), 
        axis.title.y.right = element_text(vjust=1), 
        axis.title.x = element_text(vjust=2),
        axis.title= element_text(size=rel(1)),
        legend.text=element_text(size=rel(0.8),vjust=2),
        legend.margin = margin(0, 0, -10, 0))

tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/EEAlgoBy4GOut.tex",height=2.4,width=2.4)
eealgo.by4gout
dev.off()

# Combine HR Coverage by Conventional Metrics Results ###############
rat1.cp2<-cbind(rat1.cp,TrueIn,TrueOut,TrueN,TrueTraj,InputRatio,TrueHalf,metric=7)  
rat2.cp2<-cbind(rat2.cp,TrueIn,TrueOut,TrueN,TrueTraj,InputRatio,TrueHalf,metric=8)
PvN.CP2<-cbind(PvN.CP,TrueIn,TrueOut,TrueN,TrueTraj,InputRatio,TrueHalf,metric=6)
CvN.CP2<-cbind(CvN.CP,TrueIn,TrueOut,TrueN,TrueTraj,InputRatio,TrueHalf,metric=3)
curr.CP2<-cbind(curr.CP,TrueIn,TrueOut,TrueN,TrueTraj,InputRatio,TrueHalf,metric=4)
ever.CP2<-cbind(ever.CP,TrueIn,TrueOut,TrueN,TrueTraj,InputRatio,TrueHalf,metric=5)
nof1.rat1.cp2<-cbind(nof1.rat1.cp,TrueIn,TrueOut,TrueN,TrueTraj,InputRatio,TrueHalf,metric=1)
nof2.rat2.cp2<-cbind(nof2.rat2.cp,TrueIn,TrueOut,TrueN,TrueTraj,InputRatio,TrueHalf,metric=2)
HRresb<-rbind(CvN.CP2,curr.CP2,ever.CP2,nof1.rat1.cp2,nof2.rat2.cp2)

HRresb2<-cbind(Scen=rownames(HRresb),HRresb)
rownames(HRresb2)<-NULL
HRresb2<-data.frame(HRresb2)
colnames(HRresb2)[2]<-"RatCP"
HRresb2$TrueN<-as.numeric(as.character(HRresb2$TrueN))
HRresb2$TrueIn<-as.numeric(as.character(HRresb2$TrueIn))
HRresb2$TrueOut<-as.numeric(as.character(HRresb2$TrueOut))
HRresb2$RatCP<-as.numeric(as.character(HRresb2$RatCP))
HRresb2$metric<-factor(HRresb2$metric,labels=c("OPEE","TPEE","CvN","Curr","Ever"))

# Coverage by Conventional Metrics - Two Half-Lives Scenarios ###########

byout2<-HRresb2[HRresb2$Scen %in% c("Out10","Out10.4G","Out30.4G","BC1","FourG","Out450.4G","Out1k","Out1k4G"),]
byout2$TrueTraj<-factor(byout2$TrueTraj,labels=c("3-Groups","4-Groups"))

byout4b<-byout2[byout2$TrueTraj=="4-Groups",]
HR.CP.byhf4g<-ggplot(byout4b, aes(x = TrueOut, group=metric)) +  
  geom_line(aes(y = RatCP,group=metric,colour=metric))+
  geom_point(aes(y = RatCP,group=metric,colour=metric))+
  geom_hline(aes(yintercept = 95),color="black")+
  labs(y = "Coverage Probability",
       x = "True Decline (in days, Incline=90 days)",
       colour = "") + 
  scale_y_continuous(limits=c(0,100))+
  # scale_colour_manual(values=c("darkorchid","goldenrod4","red","green3","orangered","blue"))+
  theme_bw()+
  theme(axis.text = element_text(size=rel(0.8)),
        axis.title.y = element_text(vjust=0), 
        axis.title.y.right = element_text(vjust=1), 
        axis.title.x = element_text(vjust=2),
        axis.title= element_text(size=rel(1)),
        legend.text=element_text(size=rel(0.8),vjust=2),
        legend.margin = margin(0, 0, 0, -10))

tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/MetricCPBy4GOut.tex",width=2.4,height=2.4)
HR.CP.byhf4g
dev.off()

# Coverage by Conventional Metrics - Single Half-Life Scenarios ###########

byhalfb<-HRresb2[HRresb2$Scen %in% c("Half1","Half10","Half10.4G","Half30.4G","BC1","FourG","Half450.4G","Half1k","Half1k4G"),]
byhalfb$TrueTraj<-factor(byhalfb$TrueTraj,labels=c("3-Groups","4-Groups"))
byhalfb4<-byhalfb[byhalfb$TrueTraj=="4-Groups",]
eealgo.by4ghalfb<-ggplot(byhalfb4, aes(x = TrueIn, group=metric)) +  
  geom_line(aes(y = RatCP,group=metric,colour=metric))+
  geom_point(aes(y = RatCP,group=metric,colour=metric))+ 
  geom_hline(aes(yintercept = 95),color="black")+
  labs(y = "Coverage Probability",
       x = "True Half-Life (in days)",
       colour = "") + 
  scale_y_continuous(limits=c(0,100))+
  theme_bw()+
  theme(axis.text = element_text(size=rel(0.8)),
        axis.title.y = element_text(vjust=0), 
        axis.title.y.right = element_text(vjust=1), 
        axis.title.x = element_text(vjust=2),
        axis.title= element_text(size=rel(1)),
        legend.text=element_text(size=rel(0.8),vjust=2),
        legend.margin = margin(0, 0, 0, -10))

tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/MetricCPBy4GHalf.tex",height = 2.4,width = 2.4)
eealgo.by4ghalfb
dev.off()

# # Coverage by Conventional Metrics - by Sample Size Scenario ###########
# byn2<-HRresb2[HRresb2$Scen %in% c("N1k","N10k","BC1","N100k"),]
# 
# hrcp.byn<-ggplot(byn2, aes(x = TrueN, group=metric)) +  geom_line(aes(y = rat1.cp,group=metric,colour=metric))+geom_point(aes(y = rat1.cp,group=metric,colour=metric))+ labs(y = "Coverage Probability",x = "Sample Size",colour = "Exposure \nMeasure") + scale_y_continuous(limits=c(0,100))+theme_minimal()+theme(axis.title.y = element_text(size=14), axis.title.x = element_text(size=14),legend.text=element_text(size=14))
# 
# tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/MetricCPByN.tex")
# hrcp.byn
# dev.off()


### SHOW EXPOSURE TRAJECTORIES FOR SIMULATIONS #######################

hf10set4g$scen2<-1
fourgrp$scen2<-2
hf450set4g$scen2<-3
hf1kset4g$scen2<-4
out10set4g$scen2<-5
out1kset4g$scen2<-6

subset9<-bind_rows(hf10set4g,fourgrp,hf450set4g,hf1kset4g,out10set4g,out1kset4g)
subset9$scen<-factor(subset9$scen2,labels=c("OPEE - 10","OPEE - 90","OPEE - 450","OPEE - 1,000","Decline - 10","Decline - 1,000"))
subset9$traj<-factor(subset9$traj)

p9 <- ggplot(subset9, aes(x = time, group=traj)) + 
  geom_line(aes(y = currC,group=traj,colour=traj)) + 
  geom_line(aes(y = odds-1,group=traj,colour=traj),linetype=2) + 
  scale_y_continuous(sec.axis = sec_axis(~.+1, name = "Hazard Ratio (dashed lines)")) + 
  scale_colour_manual(values = c("darkgreen","black","darkviolet","red")) + 
  labs(y = "Effective Exposure (solid lines)", x = "Time (in days)", colour = "Basecase Type") + theme_minimal() +
  theme(legend.position ="none", legend.title = element_blank(), strip.text = element_text(size=12), axis.title.y = element_text(size=14), axis.title.y.right = element_text(size=14),  axis.title.x = element_text(size=14)) + 
  facet_wrap(~scen,ncol=2)
p9

tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/UnivarPlots.tex")
p9
dev.off()

### DIFFERENT HALF-LIFE ASSUMPTIONS COMPLEX AND SIMPLE TIME-VARYING PLOTS ####################################

complex<-makeEEplot(h=5.85,Cv=c(2,1,2,1,0.5),sv=c(0,20,27,30,32,45),fv=c(20,25,29,32,45,60),studyt=60,or=2.63,unit="p/d",lpos=c(0.88,0.55))
simple<-makeEEplot(h=5.85,Cv=c(1,2,0.5),sv=c(0,20,30),fv=c(20,30,50),studyt=60,or=2.63,unit="p/d",lpos=c(0.15,0.6))

standard.bwhs<-makeEEplot(h=5.85,Cv=c(2,1,2),sv=c(0,20,60),fv=c(20,60,80),studyt=80,or=2.63,unit="packs/day",lpos=c(0.55,0.6))
tpee.bwhs<-makeEEplot(h=c(5.75,5.85),Cv=c(2,1,2),sv=c(0,20,60),fv=c(20,60,80),studyt=80,or=2.63,unit="packs/day",lpos=c(0.5,0.6))
standard3<-makeEEplot(h=3,Cv=c(2,1,2),sv=c(0,20,60),fv=c(20,60,80),studyt=80,or=2.63,unit="packs/day",lpos="none")
standard1<-makeEEplot(h=1,Cv=c(2,1,2),sv=c(0,20,60),fv=c(20,60,80),studyt=80,or=2.63,unit="packs/day",lpos="none")
standard10<-makeEEplot(h=10,Cv=c(2,1,2),sv=c(0,20,60),fv=c(20,60,80),studyt=80,or=2.63,unit="packs/day",lpos="none")

mylegend<-g_legend(aplot)

aplot+theme(legend.position = "none")


tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/ComplexPlot.tex")
complex
dev.off()
tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/SimplePlot.tex")
simple
dev.off()
tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/MultiDPlot.tex")
standard.bwhs
dev.off()
tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/MultiDPlot1.tex",width=2.5,height=3)
standard1
dev.off()
tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/MultiDPlot3.tex")
standard3
dev.off()
tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/MultiDPlot10.tex")
standard10
dev.off()

jpeg("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/ComplexPlot.jpeg")
complex
dev.off()
jpeg("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/SimplePlot.jpeg")
simple
dev.off()
jpeg("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/MultiDosePlot.jpeg")
standard
dev.off()

