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
        axis.title = element_text(size = rel(1)),
        axis.text = element_text(size = rel(0.8)),
        plot.title=element_text(size = rel(1),vjust=0,hjust=0.5),
        legend.position = "top")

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

tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/MultiDosePacks.tex")
p5
dev.off()

tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/EEonly.tex")
print(p6)
dev.off()
tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/EEindividual.tex")
print(p4)
dev.off()
tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/StandardMultiD.tex")
print(p7)
dev.off()

standard.bwhs<-makeEEplot(h=5.85,Cv=c(2,1,2),sv=c(0,20,60),fv=c(20,60,80),studyt=80,or=2.63,unit="packs/day",lpos=c(0.55,0.6))
tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/BuildEE.tex")
print(standard.bwhs)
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
        axis.title = element_text(size=rel(1)),
        axis.text = element_text(size=rel(0.8))) + 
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
  annotate("text", x = 3.5, y = 6.6,
           label = "HR=6.5, time=0") +
  annotate("text", x = 7, y = 3.8, 
           label = "HR=3.78, time=2.93")+
  annotate("text", x = 3.8, y = 1.2, 
           label = "HR=1.78, time=4.13")+
  annotate("text", x = 9, y = 2.8, 
           label = "HR=2.6, time=5.85")+
  annotate("segment", x = 2.5,xend=4, y = 1.4,yend=1.7)

p

tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/InterpretationPlot2.tex")
p
dev.off()

jpeg("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/InterpretationPlot2.jpeg")
p
dev.off()

### OPEE vs TPEE ################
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
        axis.text = element_text(size=rel(0.8)),
        axis.title = element_text(size = rel(1),face="bold"),
        legend.text=element_text(size=rel(1)))
p
tikz("C:/Users/Hanna/Dropbox/BU Grad/Thesis/DefensePrep/Plots/OPEEvsTPEE.tex")
p
dev.off()

