# Data Analysis from Respirometer

setwd("C:/Users/darkt/OneDrive - Washington State University (email.wsu.edu)/Zhu, Kuang's files - Kuang Lab Shared Folder/data/Full Test")
# install.packages("lsr")
library(openxlsx)
library(lsr)
library(effects)
library(car)
library(emmeans)
library(multcomp)
library (Hmisc)



#### RAW RESPIROMETER DATA ####

# Extract just the respirometer data
Data.Respirometer.EX1 <- read.csv("Experiment 1 (Sludge)/Experiment 1 Raw Data for R/Experiment 1 Respirometer Corrected.csv")
Data.Respirometer.EX1$Timestamp <- openxlsx::convertToDateTime(Data.Respirometer.EX1$Timestamp, origin = "1899-12-30")

Data.Respirometer.EX2 <- read.csv("Experiment 2 (Rumen)/Experiment 2 Raw Data for R/Experiment 2 Respirometer Corrected.csv")
Data.Respirometer.EX2$Timestamp <- openxlsx::convertToDateTime(Data.Respirometer.EX2$Timestamp, origin = "1899-12-30")

# Now extract and average by condition
Gas.Production.EX1.PC <-data.frame(Data.Respirometer.EX1$V1,Data.Respirometer.EX1$V2,Data.Respirometer.EX1$V3)
Gas.Prod.EX1.PC.AVE <-data.frame(rowMeans(Gas.Production.EX1.PC))
Gas.Prod.EX1.PC.SD <-data.frame(apply(Gas.Production.EX1.PC,1,sd))

Gas.Production.EX1.MA400 <-data.frame(Data.Respirometer.EX1$V4,Data.Respirometer.EX1$V6)
# No V5 because it's an outlier due to excessive O2 dosing
Gas.Prod.EX1.MA400.AVE <-data.frame(rowMeans(Gas.Production.EX1.MA400))
Gas.Prod.EX1.MA400.SD <-data.frame(apply(Gas.Production.EX1.MA400,1,sd))

Gas.Production.EX1.MA425 <-data.frame(Data.Respirometer.EX1$V7,Data.Respirometer.EX1$V8,Data.Respirometer.EX1$V9)
Gas.Prod.EX1.MA425.AVE <-data.frame(rowMeans(Gas.Production.EX1.MA425))
Gas.Prod.EX1.MA425.SD <-data.frame(apply(Gas.Production.EX1.MA425,1,sd))

Gas.Production.EX1.ANA <-data.frame(Data.Respirometer.EX1$V10,Data.Respirometer.EX1$V12)
# No V11 because it's an outlier due to leaks
Gas.Prod.EX1.ANA.AVE <-data.frame(rowMeans(Gas.Production.EX1.ANA))
Gas.Prod.EX1.ANA.SD <-data.frame(apply(Gas.Production.EX1.ANA,1,sd))

Gas.Production.EX1.NC <-data.frame(Data.Respirometer.EX1$V13,Data.Respirometer.EX1$V14,Data.Respirometer.EX1$V15)
Gas.Prod.EX1.NC.AVE <-data.frame(rowMeans(Gas.Production.EX1.NC))
Gas.Prod.EX1.NC.SD <-data.frame(apply(Gas.Production.EX1.NC,1,sd))

Gas.Production.EX1 <- data.frame(Data.Respirometer.EX1$Timestamp,
                                 Gas.Prod.EX1.PC.AVE,Gas.Prod.EX1.PC.SD,
                                 Gas.Prod.EX1.MA400.AVE,Gas.Prod.EX1.MA400.SD,
                                 Gas.Prod.EX1.MA425.AVE,Gas.Prod.EX1.MA425.SD,
                                 Gas.Prod.EX1.ANA.AVE,Gas.Prod.EX1.ANA.SD,
                                 Gas.Prod.EX1.NC.AVE,Gas.Prod.EX1.NC.SD)
# Add Column names
colnames(Gas.Production.EX1) <- c("Timestamp",
                                  "PC.AVE","PC.SD","MA400.AVE","MA400.SD",
                                  "MA425.AVE","MA425.SD","ANA.AVE","ANA.SD",
                                  "NC.AVE","NC.SD")


# Now for experiment 2
Gas.Production.EX2.MA400 <-data.frame(Data.Respirometer.EX2$V1,Data.Respirometer.EX2$V2)
# Reactor 3 had a leak
# Reactor 2 leaks after row 562:
Gas.Production.EX2.MA400[563:942,2] <- NA
Gas.Prod.EX2.MA400.AVE <-data.frame(rowMeans(Gas.Production.EX2.MA400,na.rm=TRUE))
Gas.Prod.EX2.MA400.SD <-data.frame(apply(Gas.Production.EX2.MA400,1,sd,na.rm=TRUE))
# But removing that segment of Reactor 2 causes a little jump in the data, we can smooth that out nicely:
Gas.Prod.EX2.MA400.AVE[563:942,] <- Gas.Prod.EX2.MA400.AVE[563:942,] - (Gas.Production.EX2.MA400$Data.Respirometer.EX2.V1[562]-Gas.Production.EX2.MA400$Data.Respirometer.EX2.V2[562])

Gas.Production.EX2.MA425 <-data.frame(Data.Respirometer.EX2$V4,Data.Respirometer.EX2$V5,Data.Respirometer.EX2$V6)
Gas.Prod.EX2.MA425.AVE <-data.frame(rowMeans(Gas.Production.EX2.MA425))
Gas.Prod.EX2.MA425.SD <-data.frame(apply(Gas.Production.EX2.MA425,1,sd))

Gas.Production.EX2.ANA <-data.frame(Data.Respirometer.EX2$V7,Data.Respirometer.EX2$V8)
# Reactor 9 had a leak
Gas.Prod.EX2.ANA.AVE <-data.frame(rowMeans(Gas.Production.EX2.ANA))
Gas.Prod.EX2.ANA.SD <-data.frame(apply(Gas.Production.EX2.ANA,1,sd))

Gas.Production.EX2.NC <-data.frame(Data.Respirometer.EX2$V10,Data.Respirometer.EX2$V11)
# Reactor 11 had a leak
Gas.Prod.EX2.NC.AVE <-data.frame(rowMeans(Gas.Production.EX2.NC))
Gas.Prod.EX2.NC.SD <-data.frame(apply(Gas.Production.EX2.NC,1,sd))

Gas.Production.EX2 <- data.frame(Data.Respirometer.EX2$Timestamp,
                                 Gas.Prod.EX2.MA400.AVE,Gas.Prod.EX2.MA400.SD,
                                 Gas.Prod.EX2.MA425.AVE,Gas.Prod.EX2.MA425.SD,
                                 Gas.Prod.EX2.ANA.AVE,Gas.Prod.EX2.ANA.SD,
                                 Gas.Prod.EX2.NC.AVE,Gas.Prod.EX2.NC.SD)
# Add Column names
colnames(Gas.Production.EX2) <- c("Timestamp",
                                  "MA400.AVE","MA400.SD","MA425.AVE","MA425.SD",
                                  "ANA.AVE","ANA.SD","NC.AVE","NC.SD")

# Create graphs of gas volume and flow rate
par(mfrow = c(1, 2),mar = c(9.1, 4.1, 4.1, 2.1))
# Left plot is experiment 1
plot(x=Gas.Production.EX1$Timestamp,y=Gas.Production.EX1$ANA.AVE,
     col="gold",
     lwd=2,lty=1,main="A: Sludge Gas Collected Volume",
     xlab="Experiment Day",ylab="Gas Volume (NmL)",
     type='l', ylim=c(0,2600),xaxt="n")
lines(x=Gas.Production.EX1$Timestamp,y=Gas.Production.EX1$MA400.AVE,
      col="red",lwd=2,lty=3)
lines(x=Gas.Production.EX1$Timestamp,y=Gas.Production.EX1$MA425.AVE,
      col="dodgerblue",lwd=2,lty=2)
lines(x=Gas.Production.EX1$Timestamp,y=Gas.Production.EX1$NC.AVE,
      col="green",lwd=2,lty=4)
lines(x=Gas.Production.EX1$Timestamp,y=Gas.Production.EX1$PC.AVE,
      col="orchid",lwd=2,lty=5)
#legend(x="topleft",inset=c(0,0),legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic","Negative Control","Positive Control"),lty=c(1,2,3,4,5),col=c("red","gold","green","dodgerblue","orchid"),title="Experiment 1 Conditions",title.font=2,lwd=2,ncol=1,xpd=TRUE)
axis(1, at = c(Gas.Production.EX1[40,1],Gas.Production.EX1[136,1],
               Gas.Production.EX1[232,1],Gas.Production.EX1[328,1],
               Gas.Production.EX1[424,1],Gas.Production.EX1[520,1],
               Gas.Production.EX1[616,1],Gas.Production.EX1[712,1],
               Gas.Production.EX1[808,1],Gas.Production.EX1[904,1]),
     labels = c("1","2", "3","4","5","6","7","8","9","10"))
# And the right plot is experiment 2
plot(x=Gas.Production.EX2$Timestamp,y=Gas.Production.EX2$ANA.AVE,
     col="gold",
     lwd=2,lty=1,main="B: Rumen Gas Collected Volume",
     xlab="Experiment Day",ylab="Gas Volume (NmL)",
     type='l', ylim=c(0,700),xaxt="n")
lines(x=Gas.Production.EX2$Timestamp,y=Gas.Production.EX2$MA400.AVE,
      col="red",lwd=2,lty=3)
lines(x=Gas.Production.EX2$Timestamp,y=Gas.Production.EX2$MA425.AVE,
      col="dodgerblue",lwd=2,lty=2)
lines(x=Gas.Production.EX2$Timestamp,y=Gas.Production.EX2$NC.AVE,
      col="green",lwd=2,lty=4)
#legend(x="topleft",inset=c(0,0),legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic","Negative Control"),lty=c(1,2,3,4,5),col=c("red","gold","green","dodgerblue"),title="Experiment 2 Conditions",title.font=2,lwd=2,ncol=1,xpd=TRUE)
axis(1, at = c(Gas.Production.EX2[28,1],Gas.Production.EX2[124,1],
               Gas.Production.EX2[220,1],Gas.Production.EX2[316,1],
               Gas.Production.EX2[412,1],Gas.Production.EX2[508,1],
               Gas.Production.EX2[604,1],Gas.Production.EX2[700,1],
               Gas.Production.EX2[796,1],Gas.Production.EX2[892,1]),
     labels = c("1","2", "3","4","5","6","7","8","9","10"))

# Back to the original graphics device
par(mfrow = c(1, 1))

legend(x="bottom",inset=c(0,-0.5),
       legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic",
                "Negative Control","Positive Control"),
       lty=c(3,2,1,4,5),col=c("red","dodgerblue","gold","green","orchid"),,
       title="Reactor Conditions",title.font=2,lwd=2,ncol=3,xpd=TRUE,bty = "n")


# And make a graph without MA400 and MA425


# Create graphs of gas volume and flow rate
par(mfrow = c(1, 2),mar = c(9.1, 4.1, 4.1, 2.1))
# Left plot is experiment 1
plot(x=Gas.Production.EX1$Timestamp,y=Gas.Production.EX1$ANA.AVE,
     col="gold",
     lwd=2,lty=1,main="A: Sludge Gas Production Volume",
     xlab="Experiment Day",ylab="Gas Volume (NmL)",
     type='l', ylim=c(0,2600),xaxt="n")
lines(x=Gas.Production.EX1$Timestamp,y=Gas.Production.EX1$NC.AVE,
      col="green",lwd=2,lty=4)
lines(x=Gas.Production.EX1$Timestamp,y=Gas.Production.EX1$PC.AVE,
      col="orchid",lwd=2,lty=5)
#legend(x="topleft",inset=c(0,0),legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic","Negative Control","Positive Control"),lty=c(1,2,3,4,5),col=c("red","gold","green","dodgerblue","orchid"),title="Experiment 1 Conditions",title.font=2,lwd=2,ncol=1,xpd=TRUE)
axis(1, at = c(Gas.Production.EX1[40,1],Gas.Production.EX1[136,1],
               Gas.Production.EX1[232,1],Gas.Production.EX1[328,1],
               Gas.Production.EX1[424,1],Gas.Production.EX1[520,1],
               Gas.Production.EX1[616,1],Gas.Production.EX1[712,1],
               Gas.Production.EX1[808,1],Gas.Production.EX1[904,1]),
     labels = c("1","2", "3","4","5","6","7","8","9","10"))
# And the right plot is experiment 2
plot(x=Gas.Production.EX2$Timestamp,y=Gas.Production.EX2$ANA.AVE,
     col="gold",
     lwd=2,lty=1,main="B: Rumen Gas Production Volume",
     xlab="Experiment Day",ylab="Gas Volume (NmL)",
     type='l', ylim=c(0,700),xaxt="n")
lines(x=Gas.Production.EX2$Timestamp,y=Gas.Production.EX2$NC.AVE,
      col="green",lwd=2,lty=4)
#legend(x="topleft",inset=c(0,0),legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic","Negative Control"),lty=c(1,2,3,4,5),col=c("red","gold","green","dodgerblue"),title="Experiment 2 Conditions",title.font=2,lwd=2,ncol=1,xpd=TRUE)
axis(1, at = c(Gas.Production.EX2[28,1],Gas.Production.EX2[124,1],
               Gas.Production.EX2[220,1],Gas.Production.EX2[316,1],
               Gas.Production.EX2[412,1],Gas.Production.EX2[508,1],
               Gas.Production.EX2[604,1],Gas.Production.EX2[700,1],
               Gas.Production.EX2[796,1],Gas.Production.EX2[892,1]),
     labels = c("1","2", "3","4","5","6","7","8","9","10"))

# Back to the original graphics device
par(mfrow = c(1, 1))

legend(x="bottom",inset=c(0,-0.5),
       legend=c("Anaerobic","Negative Control","Positive Control"),
       lty=c(1,4,5),col=c("gold","green","orchid"),,
       title="Reactor Conditions",title.font=2,lwd=2,ncol=3,xpd=TRUE,bty = "n")



#### COD DATA ####
Data.Rxtr <- read.csv("Data For R/DATA Hydrolysis Rate.csv")
COD <- read.csv("Data For R/DATA COD AVE.csv")
COD.SD <- read.csv("Data For R/DATA COD SD.csv")

par(mfrow=c(2,3),mar = c(4.1, 4.1, 2.1, 1.1))
# EX1 MA400
plot(x=COD$Day,y=COD$COD_1_MA400,
     col="red",lwd=2,lty=1,type="b",pch=1,
     main="A: Sludge MA400 COD",
     xlab="Experiment Day",ylab="COD (mg O2/L)",
     ylim=c(0,37500))
errbar(x=COD$Day,y=COD$COD_1_MA400,
       yplus=COD$COD_1_MA400+COD.SD$COD_1_MA400,
       yminus=COD$COD_1_MA400-COD.SD$COD_1_MA400,
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="red")

# EX2 MA425
plot(x=COD$Day,y=COD$COD_1_MA425,
     col="dodgerblue",lwd=2,lty=1,type="b",pch=1,
     main="B: Sludge MA425 COD",
     xlab="Experiment Day",ylab="COD (mg O2/L)",
     ylim=c(0,37500))
errbar(x=COD$Day,y=COD$COD_1_MA425,
       yplus=COD$COD_1_MA425+COD.SD$COD_1_MA425,
       yminus=COD$COD_1_MA425-COD.SD$COD_1_MA425,
       add=T,pch=NA,cap=0.05,lwd=2,lty=1
       ,errbar.col="dodgerblue")

# EX2 ANA
plot(x=COD$Day,y=COD$COD_1_ANA,
     col="gold",lwd=2,lty=1,type="b",pch=1,
     main="C: Sludge ANA COD",
     xlab="Experiment Day",ylab="COD (mg O2/L)",
     ylim=c(0,37500))
errbar(x=COD$Day,y=COD$COD_1_ANA,
       yplus=COD$COD_1_ANA+COD.SD$COD_1_ANA,
       yminus=COD$COD_1_ANA-COD.SD$COD_1_ANA,
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="gold")

# EX2 MA400
plot(x=COD$Day[-2],y=COD$COD_2_MA400[-2],
     col="red",lwd=2,lty=1,type="b",pch=1,
     main="D: Rumen MA400 COD",
     xlab="Experiment Day",ylab="COD (mg O2/L)",
     ylim=c(0,50000))
errbar(x=COD$Day[-2],y=COD$COD_2_MA400[-2],
       yplus=COD$COD_2_MA400[-2]+COD.SD$COD_2_MA400[-2],
       yminus=COD$COD_2_MA400[-2]-COD.SD$COD_2_MA400[-2],
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="red")

# EX2 MA425
plot(x=COD$Day[-2],y=COD$COD_2_MA425[-2],
     col="dodgerblue",lwd=2,lty=1,type="b",pch=1,
     main="E: Rumen MA425 COD",
     xlab="Experiment Day",ylab="COD (mg O2/L)",
     ylim=c(0,50000))
errbar(x=COD$Day[-2],y=COD$COD_2_MA425[-2],
       yplus=COD$COD_2_MA425[-2]+COD.SD$COD_2_MA425[-2],
       yminus=COD$COD_2_MA425[-2]-COD.SD$COD_2_MA425[-2],
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="dodgerblue")

# EX2 ANA
plot(x=COD$Day[-2],y=COD$COD_2_ANA[-2],
     col="gold",lwd=2,lty=1,type="b",pch=1,
     main="F: Rumen ANA COD",
     xlab="Experiment Day",ylab="COD (mg O2/L)",
     ylim=c(0,50000))
errbar(x=COD$Day[-2],y=COD$COD_2_ANA[-2],
       yplus=COD$COD_2_ANA[-2]+COD.SD$COD_2_ANA[-2],
       yminus=COD$COD_2_ANA[-2]-COD.SD$COD_2_ANA[-2],
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="gold")


# Now, sCOD
par(mfrow=c(2,3),mar = c(4.1, 4.1, 2.1, 1.1))

# EX1 MA400
plot(x=COD$Day,y=COD$SCOD_1_MA400,
     col="red",lwd=2,lty=1,type="b",pch=1,
     main="A: Sludge MA400 sCOD",
     xlab="Experiment Day",ylab="sCOD (mg O2/L)",
     ylim=c(0,2000))
errbar(x=COD$Day,y=COD$SCOD_1_MA400,
       yplus=COD$SCOD_1_MA400+COD.SD$sCOD_1_MA400,
       yminus=COD$SCOD_1_MA400-COD.SD$sCOD_1_MA400,
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="red")

# EX2 MA425
plot(x=COD$Day,y=COD$SCOD_1_MA425,
     col="dodgerblue",lwd=2,lty=1,type="b",pch=1,
     main="B: Sludge MA425 sCOD",
     xlab="Experiment Day",ylab="sCOD (mg O2/L)",
     ylim=c(0,2000))
errbar(x=COD$Day,y=COD$SCOD_1_MA425,
       yplus=COD$SCOD_1_MA425+COD.SD$sCOD_1_MA425,
       yminus=COD$SCOD_1_MA425-COD.SD$sCOD_1_MA425,
       add=T,pch=NA,cap=0.05,lwd=2,lty=1
       ,errbar.col="dodgerblue")

# EX2 ANA
plot(x=COD$Day,y=COD$SCOD_1_ANA,
     col="gold",lwd=2,lty=1,type="b",pch=1,
     main="C: Sludge ANA sCOD",
     xlab="Experiment Day",ylab="sCOD (mg O2/L)",
     ylim=c(0,2000))
errbar(x=COD$Day,y=COD$SCOD_1_ANA,
       yplus=COD$SCOD_1_ANA+COD.SD$sCOD_1_ANA,
       yminus=COD$SCOD_1_ANA-COD.SD$sCOD_1_ANA,
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="gold")

# EX2 MA400
plot(x=COD$Day,y=COD$SCOD_2_MA400,
     col="red",lwd=2,lty=1,type="b",pch=1,
     main="D: Rumen MA400 sCOD",
     xlab="Experiment Day",ylab="sCOD (mg O2/L)",
     ylim=c(0,15000))
errbar(x=COD$Day,y=COD$SCOD_2_MA400,
       yplus=COD$SCOD_2_MA400+COD.SD$sCOD_2_MA400,
       yminus=COD$SCOD_2_MA400-COD.SD$sCOD_2_MA400,
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="red")

# EX2 MA425
plot(x=COD$Day[-6],y=COD$SCOD_2_MA425[-6],
     col="dodgerblue",lwd=2,lty=1,type="b",pch=1,
     main="E: Rumen MA425 sCOD",
     xlab="Experiment Day",ylab="sCOD (mg O2/L)",
     ylim=c(0,15000))
errbar(x=COD$Day[-6],y=COD$SCOD_2_MA425[-6],
       yplus=COD$SCOD_2_MA425[-6]+COD.SD$sCOD_2_MA425[-6],
       yminus=COD$SCOD_2_MA425[-6]-COD.SD$sCOD_2_MA425[-6],
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="dodgerblue")

# EX2 ANA
plot(x=COD$Day[-6],y=COD$SCOD_2_ANA[-6],
     col="gold",lwd=2,lty=1,type="b",pch=1,
     main="F: Rumen ANA sCOD",
     xlab="Experiment Day",ylab="sCOD (mg O2/L)",
     ylim=c(0,15000))
errbar(x=COD$Day[-6],y=COD$SCOD_2_ANA[-6],
       yplus=COD$SCOD_2_ANA[-6]+COD.SD$sCOD_2_ANA[-6],
       yminus=COD$SCOD_2_ANA[-6]-COD.SD$sCOD_2_ANA[-6],
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="gold")



# Now sCOD with VFAs as COD
VFA.AS.COD <- read.csv("Data For R/DATA VFA as COD AVE.csv")
VFA.AS.COD.SD <- read.csv("Data For R/DATA VFA as COD SD.csv")

# Now, sCOD
par(mfrow=c(2,3),mar = c(4.1, 4.1, 2.1, 1.1))

# EX1 MA400
plot(x=COD$Day,y=COD$SCOD_1_MA400,
     col="red",lwd=2,lty=1,type="b",pch=1,
     main="A: Sludge MA400 sCOD and tVFA",
     xlab="Experiment Day",ylab="sCOD and tVFA (mg O2/L)",
     ylim=c(0,2000))
errbar(x=COD$Day,y=COD$SCOD_1_MA400,
       yplus=COD$SCOD_1_MA400+COD.SD$sCOD_1_MA400,
       yminus=COD$SCOD_1_MA400-COD.SD$sCOD_1_MA400,
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="red")
lines(x=VFA.AS.COD$Day[-1],y=VFA.AS.COD$EX1.VFA.MA1.AVE[-1],
      col="red",lwd=2,lty=2,type="b",pch=1)
errbar(x=VFA.AS.COD$Day[-1],y=VFA.AS.COD$EX1.VFA.MA1.AVE[-1],
       yplus=VFA.AS.COD$EX1.VFA.MA1.AVE[-1]+VFA.AS.COD.SD$EX1.VFA.MA1.SD[-1],
       yminus=VFA.AS.COD$EX1.VFA.MA1.AVE[-1]-VFA.AS.COD.SD$EX1.VFA.MA1.SD[-1],
       add=T,pch=NA,cap=0.05,lwd=2,lty=2,
       errbar.col="red")
legend(x="top",legend=c("sCOD","tVFA"),lty=c(1,2),col=c("red","red"),lwd=2)

# EX1 MA425
plot(x=COD$Day,y=COD$SCOD_1_MA425,
     col="dodgerblue",lwd=2,lty=1,type="b",pch=1,
     main="B: Sludge MA425 sCOD and tVF",
     xlab="Experiment Day",ylab="sCOD and tVFA (mg O2/L)",
     ylim=c(0,2000))
errbar(x=COD$Day,y=COD$SCOD_1_MA425,
       yplus=COD$SCOD_1_MA425+COD.SD$sCOD_1_MA425,
       yminus=COD$SCOD_1_MA425-COD.SD$sCOD_1_MA425,
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="dodgerblue")
lines(x=VFA.AS.COD$Day[-1],y=VFA.AS.COD$EX1.VFA.MA2.AVE[-1],
      col="dodgerblue",lwd=2,lty=2,type="b",pch=1)
errbar(x=VFA.AS.COD$Day[-1],y=VFA.AS.COD$EX1.VFA.MA2.AVE[-1],
       yplus=VFA.AS.COD$EX1.VFA.MA2.AVE[-1]+VFA.AS.COD.SD$EX1.VFA.MA2.SD[-1],
       yminus=VFA.AS.COD$EX1.VFA.MA2.AVE[-1]-VFA.AS.COD.SD$EX1.VFA.MA2.SD[-1],
       add=T,pch=NA,cap=0.05,lwd=2,lty=2,
       errbar.col="dodgerblue")
legend(x="top",legend=c("sCOD","tVFA"),lty=c(1,2),col=c("dodgerblue","dodgerblue"),lwd=2)

# EX1 ANA
plot(x=COD$Day,y=COD$SCOD_1_ANA,
     col="gold",lwd=2,lty=1,type="b",pch=1,
     main="C: Sludge ANA sCOD and tVF",
     xlab="Experiment Day",ylab="sCOD and tVFA (mg O2/L)",
     ylim=c(0,2000))
errbar(x=COD$Day,y=COD$SCOD_1_ANA,
       yplus=COD$SCOD_1_ANA+COD.SD$sCOD_1_ANA,
       yminus=COD$SCOD_1_ANA-COD.SD$sCOD_1_ANA,
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="gold")
lines(x=VFA.AS.COD$Day[-1],y=VFA.AS.COD$EX1.VFA.ANA.AVE[-1],
      col="gold",lwd=2,lty=2,type="b",pch=1)
errbar(x=VFA.AS.COD$Day[-1],y=VFA.AS.COD$EX1.VFA.ANA.AVE[-1],
       yplus=VFA.AS.COD$EX1.VFA.ANA.AVE[-1]+VFA.AS.COD.SD$EX1.VFA.ANA.SD[-1],
       yminus=VFA.AS.COD$EX1.VFA.ANA.AVE[-1]-VFA.AS.COD.SD$EX1.VFA.ANA.SD[-1],
       add=T,pch=NA,cap=0.05,lwd=2,lty=2,
       errbar.col="gold")
legend(x="top",legend=c("sCOD","tVFA"),lty=c(1,2),col=c("gold","gold"),lwd=2)

# EX2 MA400
plot(x=COD$Day,y=COD$SCOD_2_MA400,
     col="red",lwd=2,lty=1,type="b",pch=1,
     main="D: Rumen MA400 sCOD and tVFA",
     xlab="Experiment Day",ylab="sCOD and tVFA (mg O2/L)",
     ylim=c(0,20000))
errbar(x=COD$Day,y=COD$SCOD_2_MA400,
       yplus=COD$SCOD_2_MA400+COD.SD$sCOD_2_MA400,
       yminus=COD$SCOD_2_MA400-COD.SD$sCOD_2_MA400,
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="red")
lines(x=VFA.AS.COD$Day[-7],y=VFA.AS.COD$EX2.VFA.MA1.AVE[-7],
      col="red",lwd=2,lty=2,type="b",pch=1)
errbar(x=VFA.AS.COD$Day[-7],y=VFA.AS.COD$EX2.VFA.MA1.AVE[-7],
       yplus=VFA.AS.COD$EX2.VFA.MA1.AVE[-7]+VFA.AS.COD.SD$EX2.VFA.MA1.SD[-7],
       yminus=VFA.AS.COD$EX2.VFA.MA1.AVE[-7]-VFA.AS.COD.SD$EX2.VFA.MA1.SD[-7],
       add=T,pch=NA,cap=0.05,lwd=2,lty=2,
       errbar.col="red")
legend(x="top",legend=c("sCOD","tVFA"),lty=c(1,2),col=c("red","red"),lwd=2)

# EX2 MA425
plot(x=COD$Day[-6],y=COD$SCOD_2_MA425[-6],
     col="dodgerblue",lwd=2,lty=1,type="b",pch=1,
     main="E: Rumen MA425 sCOD and tVF",
     xlab="Experiment Day",ylab="sCOD and tVFA (mg O2/L)",
     ylim=c(0,20000))
errbar(x=COD$Day[-6],y=COD$SCOD_2_MA425[-6],
       yplus=COD$SCOD_2_MA425[-6]+COD.SD$sCOD_2_MA425[-6],
       yminus=COD$SCOD_2_MA425[-6]-COD.SD$sCOD_2_MA425[-6],
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="dodgerblue")
lines(x=VFA.AS.COD$Day[-7],y=VFA.AS.COD$EX2.VFA.MA2.AVE[-7],
      col="dodgerblue",lwd=2,lty=2,type="b",pch=1)
errbar(x=VFA.AS.COD$Day[-7],y=VFA.AS.COD$EX2.VFA.MA2.AVE[-7],
       yplus=VFA.AS.COD$EX2.VFA.MA2.AVE[-7]+VFA.AS.COD.SD$EX2.VFA.MA2.SD[-7],
       yminus=VFA.AS.COD$EX2.VFA.MA2.AVE[-7]-VFA.AS.COD.SD$EX2.VFA.MA2.SD[-7],
       add=T,pch=NA,cap=0.05,lwd=2,lty=2,
       errbar.col="dodgerblue")
legend(x="top",legend=c("sCOD","tVFA"),lty=c(1,2),col=c("dodgerblue","dodgerblue"),lwd=2)

# EX2 ANA
plot(x=COD$Day[-6],y=COD$SCOD_2_ANA[-6],
     col="gold",lwd=2,lty=1,type="b",pch=1,
     main="F: Rumen ANA sCOD and tVF",
     xlab="Experiment Day",ylab="sCOD and tVFA (mg O2/L)",
     ylim=c(0,20000))
errbar(x=COD$Day[-6],y=COD$SCOD_2_ANA[-6],
       yplus=COD$SCOD_2_ANA[-6]+COD.SD$sCOD_2_ANA[-6],
       yminus=COD$SCOD_2_ANA[-6]-COD.SD$sCOD_2_ANA[-6],
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="gold")
lines(x=VFA.AS.COD$Day[-7],y=VFA.AS.COD$EX2.VFA.ANA.AVE[-7],
      col="gold",lwd=2,lty=2,type="b",pch=1)
errbar(x=VFA.AS.COD$Day[-7],y=VFA.AS.COD$EX2.VFA.ANA.AVE[-7],
       yplus=VFA.AS.COD$EX2.VFA.ANA.AVE[-7]+VFA.AS.COD.SD$EX2.VFA.ANA.SD[-7],
       yminus=VFA.AS.COD$EX2.VFA.ANA.AVE[-7]-VFA.AS.COD.SD$EX2.VFA.ANA.SD[-7],
       add=T,pch=NA,cap=0.05,lwd=2,lty=2,
       errbar.col="gold")
legend(x="top",legend=c("sCOD","tVFA"),lty=c(1,2),col=c("gold","gold"),lwd=2)





# Now sCOD with VFAs as COD, using the old rumen data
VFA.EX2.OLD.AS.COD <- read.csv("Data For R/EX2 Old VFA Data/DATA VFA EX2 OLD as COD AVE.csv")
VFA.EX2.OLD.AS.COD.SD <- read.csv("Data For R/EX2 Old VFA Data/DATA VFA EX2 OLD as COD SD.csv")

# Now, sCOD
par(mfrow=c(2,3),mar = c(4.1, 4.1, 2.1, 1.1))


# EX1 MA400
plot(x=COD$Day,y=COD$SCOD_1_MA400,
     col="red",lwd=2,lty=1,type="b",pch=1,
     main="A: Sludge MA400 sCOD and tVFA",
     xlab="Experiment Day",ylab="sCOD and tVFA (mg O2/L)",
     ylim=c(0,2000))
errbar(x=COD$Day,y=COD$SCOD_1_MA400,
       yplus=COD$SCOD_1_MA400+COD.SD$sCOD_1_MA400,
       yminus=COD$SCOD_1_MA400-COD.SD$sCOD_1_MA400,
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="red")
lines(x=VFA.AS.COD$Day[-1],y=VFA.AS.COD$EX1.VFA.MA1.AVE[-1],
      col="red",lwd=2,lty=2,type="b",pch=1)
errbar(x=VFA.AS.COD$Day[-1],y=VFA.AS.COD$EX1.VFA.MA1.AVE[-1],
       yplus=VFA.AS.COD$EX1.VFA.MA1.AVE[-1]+VFA.AS.COD.SD$EX1.VFA.MA1.SD[-1],
       yminus=VFA.AS.COD$EX1.VFA.MA1.AVE[-1]-VFA.AS.COD.SD$EX1.VFA.MA1.SD[-1],
       add=T,pch=NA,cap=0.05,lwd=2,lty=2,
       errbar.col="red")
legend(x="top",legend=c("sCOD","tVFA"),lty=c(1,2),col=c("red","red"),lwd=2)

# EX1 MA425
plot(x=COD$Day,y=COD$SCOD_1_MA425,
     col="dodgerblue",lwd=2,lty=1,type="b",pch=1,
     main="B: Sludge MA425 sCOD and tVF",
     xlab="Experiment Day",ylab="sCOD and tVFA (mg O2/L)",
     ylim=c(0,2000))
errbar(x=COD$Day,y=COD$SCOD_1_MA425,
       yplus=COD$SCOD_1_MA425+COD.SD$sCOD_1_MA425,
       yminus=COD$SCOD_1_MA425-COD.SD$sCOD_1_MA425,
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="dodgerblue")
lines(x=VFA.AS.COD$Day[-1],y=VFA.AS.COD$EX1.VFA.MA2.AVE[-1],
      col="dodgerblue",lwd=2,lty=2,type="b",pch=1)
errbar(x=VFA.AS.COD$Day[-1],y=VFA.AS.COD$EX1.VFA.MA2.AVE[-1],
       yplus=VFA.AS.COD$EX1.VFA.MA2.AVE[-1]+VFA.AS.COD.SD$EX1.VFA.MA2.SD[-1],
       yminus=VFA.AS.COD$EX1.VFA.MA2.AVE[-1]-VFA.AS.COD.SD$EX1.VFA.MA2.SD[-1],
       add=T,pch=NA,cap=0.05,lwd=2,lty=2,
       errbar.col="dodgerblue")
legend(x="top",legend=c("sCOD","tVFA"),lty=c(1,2),col=c("dodgerblue","dodgerblue"),lwd=2)

# EX1 ANA
plot(x=COD$Day,y=COD$SCOD_1_ANA,
     col="gold",lwd=2,lty=1,type="b",pch=1,
     main="C: Sludge ANA sCOD and tVF",
     xlab="Experiment Day",ylab="sCOD and tVFA (mg O2/L)",
     ylim=c(0,2000))
errbar(x=COD$Day,y=COD$SCOD_1_ANA,
       yplus=COD$SCOD_1_ANA+COD.SD$sCOD_1_ANA,
       yminus=COD$SCOD_1_ANA-COD.SD$sCOD_1_ANA,
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="gold")
lines(x=VFA.AS.COD$Day[-1],y=VFA.AS.COD$EX1.VFA.ANA.AVE[-1],
      col="gold",lwd=2,lty=2,type="b",pch=1)
errbar(x=VFA.AS.COD$Day[-1],y=VFA.AS.COD$EX1.VFA.ANA.AVE[-1],
       yplus=VFA.AS.COD$EX1.VFA.ANA.AVE[-1]+VFA.AS.COD.SD$EX1.VFA.ANA.SD[-1],
       yminus=VFA.AS.COD$EX1.VFA.ANA.AVE[-1]-VFA.AS.COD.SD$EX1.VFA.ANA.SD[-1],
       add=T,pch=NA,cap=0.05,lwd=2,lty=2,
       errbar.col="gold")
legend(x="top",legend=c("sCOD","tVFA"),lty=c(1,2),col=c("gold","gold"),lwd=2)

# EX2 MA400
plot(x=COD$Day,y=COD$SCOD_2_MA400,
     col="red",lwd=2,lty=1,type="b",pch=1,
     main="D: Rumen MA400 sCOD and tVFA",
     xlab="Experiment Day",ylab="sCOD and tVFA (mg O2/L)",
     ylim=c(0,15000))
errbar(x=COD$Day,y=COD$SCOD_2_MA400,
       yplus=COD$SCOD_2_MA400+COD.SD$sCOD_2_MA400,
       yminus=COD$SCOD_2_MA400-COD.SD$sCOD_2_MA400,
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="red")
lines(x=VFA.EX2.OLD.AS.COD$Day,y=VFA.EX2.OLD.AS.COD$EX2.VFA.MA1.AVE,
      col="red",lwd=2,lty=2,type="b",pch=1)
errbar(x=VFA.EX2.OLD.AS.COD$Day,y=VFA.EX2.OLD.AS.COD$EX2.VFA.MA1.AVE,
       yplus=VFA.EX2.OLD.AS.COD$EX2.VFA.MA1.AVE+VFA.EX2.OLD.AS.COD.SD$EX2.VFA.MA1.SD,
       yminus=VFA.EX2.OLD.AS.COD$EX2.VFA.MA1.AVE-VFA.EX2.OLD.AS.COD.SD$EX2.VFA.MA1.SD,
       add=T,pch=NA,cap=0.05,lwd=2,lty=2,
       errbar.col="red")
legend(x="top",legend=c("sCOD","tVFA"),lty=c(1,2),col=c("red","red"),lwd=2)

# EX2 MA425
plot(x=COD$Day[-6],y=COD$SCOD_2_MA425[-6],
     col="dodgerblue",lwd=2,lty=1,type="b",pch=1,
     main="E: Rumen MA425 sCOD and tVF",
     xlab="Experiment Day",ylab="sCOD and tVFA (mg O2/L)",
     ylim=c(0,15000))
errbar(x=COD$Day[-6],y=COD$SCOD_2_MA425[-6],
       yplus=COD$SCOD_2_MA425[-6]+COD.SD$sCOD_2_MA425[-6],
       yminus=COD$SCOD_2_MA425[-6]-COD.SD$sCOD_2_MA425[-6],
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="dodgerblue")
lines(x=VFA.EX2.OLD.AS.COD$Day,y=VFA.EX2.OLD.AS.COD$EX2.VFA.MA2.AVE,
      col="dodgerblue",lwd=2,lty=2,type="b",pch=1)
errbar(x=VFA.EX2.OLD.AS.COD$Day,y=VFA.EX2.OLD.AS.COD$EX2.VFA.MA2.AVE,
       yplus=VFA.EX2.OLD.AS.COD$EX2.VFA.MA2.AVE+VFA.EX2.OLD.AS.COD.SD$EX2.VFA.MA2.SD,
       yminus=VFA.EX2.OLD.AS.COD$EX2.VFA.MA2.AVE-VFA.EX2.OLD.AS.COD.SD$EX2.VFA.MA2.SD,
       add=T,pch=NA,cap=0.05,lwd=2,lty=2,
       errbar.col="dodgerblue")
legend(x="top",legend=c("sCOD","tVFA"),lty=c(1,2),col=c("dodgerblue","dodgerblue"),lwd=2)

# EX2 ANA
plot(x=COD$Day[-6],y=COD$SCOD_2_ANA[-6],
     col="gold",lwd=2,lty=1,type="b",pch=1,
     main="F: Rumen ANA sCOD and tVF",
     xlab="Experiment Day",ylab="sCOD and tVFA (mg O2/L)",
     ylim=c(0,15000))
errbar(x=COD$Day[-6],y=COD$SCOD_2_ANA[-6],
       yplus=COD$SCOD_2_ANA[-6]+COD.SD$sCOD_2_ANA[-6],
       yminus=COD$SCOD_2_ANA[-6]-COD.SD$sCOD_2_ANA[-6],
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="gold")
lines(x=VFA.EX2.OLD.AS.COD$Day,y=VFA.EX2.OLD.AS.COD$EX2.VFA.ANA.AVE,
      col="gold",lwd=2,lty=2,type="b",pch=1)
errbar(x=VFA.EX2.OLD.AS.COD$Day,y=VFA.EX2.OLD.AS.COD$EX2.VFA.ANA.AVE,
       yplus=VFA.EX2.OLD.AS.COD$EX2.VFA.ANA.AVE+VFA.EX2.OLD.AS.COD.SD$EX2.VFA.ANA.SD,
       yminus=VFA.EX2.OLD.AS.COD$EX2.VFA.ANA.AVE-VFA.EX2.OLD.AS.COD.SD$EX2.VFA.ANA.SD,
       add=T,pch=NA,cap=0.05,lwd=2,lty=2,
       errbar.col="gold")
legend(x="top",legend=c("sCOD","tVFA"),lty=c(1,2),col=c("gold","gold"),lwd=2)

#### pCOD Nonlinear Regressions ####
# We're actually going to do linear regressions; we can linearilize nonlinear models easily!
Data.pCOD <- read.csv("Data For R/DATA ln(pCOD div pCOD0).csv")
  # So, this data file is the pCOD measurements in COD as ln(pCOD/pCOD0), thus making it linear:
# First-Order
# C=C0*e^(-kt)
# ln(C/C0)=-kt
# The only problem with this is that normally, this would force the y-intercept to be 0. But for sludge data, 
# because day 0 is an outlier that had to be removed, the x-intercept is going to be day 1.

# Once again, we need separate dataframes for each condition that removes day 0 FOR SLUDGE ONLY because it's composite and NAs. This time of COD and sCOD
# 1.MA400
pCOD.1.MA400 <- as.data.frame(cbind(Data.pCOD$Day,Data.pCOD$X1_MA400))
colnames(pCOD.1.MA400) <- c("Day","pCOD")
pCOD.1.MA400 <- subset(pCOD.1.MA400,is.na(pCOD)==FALSE)

# 1.MA425
pCOD.1.MA425 <- as.data.frame(cbind(Data.pCOD$Day,Data.pCOD$X1_MA425))
colnames(pCOD.1.MA425) <- c("Day","pCOD")
pCOD.1.MA425 <- subset(pCOD.1.MA425,is.na(pCOD)==FALSE)

# 1.ANA
pCOD.1.ANA <- as.data.frame(cbind(Data.pCOD$Day,Data.pCOD$X1_ANA))
colnames(pCOD.1.ANA) <- c("Day","pCOD")
pCOD.1.ANA <- subset(pCOD.1.ANA,is.na(pCOD)==FALSE)

# 2.MA400
pCOD.2.MA400 <- as.data.frame(cbind(Data.pCOD$Day,Data.pCOD$X2_MA400))
colnames(pCOD.2.MA400) <- c("Day","pCOD")
pCOD.2.MA400 <- subset(pCOD.2.MA400,is.na(pCOD)==FALSE)

# 2.MA425
pCOD.2.MA425 <- as.data.frame(cbind(Data.pCOD$Day,Data.pCOD$X2_MA425))
colnames(pCOD.2.MA425) <- c("Day","pCOD")
pCOD.2.MA425 <- subset(pCOD.2.MA425,is.na(pCOD)==FALSE)

# 2.ANA
pCOD.2.ANA <- as.data.frame(cbind(Data.pCOD$Day,Data.pCOD$X2_ANA))
colnames(pCOD.2.ANA) <- c("Day","pCOD")
pCOD.2.ANA <- subset(pCOD.2.ANA,is.na(pCOD)==FALSE)

## Linear Regression Time
# EX1 MA400
m.pCOD.1.MA400 <- lm(formula=pCOD~Day,data=pCOD.1.MA400)
summary(m.pCOD.1.MA400)
r.pCOD.1.MA400 <- as.numeric(coef(m.pCOD.1.MA400)[2])
R2.pCOD.1.MA400 <- summary(m.pCOD.1.MA400)$r.squared
df.r.pCOD.1.MA400 <- as.numeric(summary(m.pCOD.1.MA400)$df[2])

# EX1 MA425
m.pCOD.1.MA425 <- lm(formula=pCOD~Day,data=pCOD.1.MA425)
summary(m.pCOD.1.MA425)
r.pCOD.1.MA425 <- as.numeric(coef(m.pCOD.1.MA425)[2])
R2.pCOD.1.MA425 <- summary(m.pCOD.1.MA425)$r.squared
df.r.pCOD.1.MA425 <- as.numeric(summary(m.pCOD.1.MA425)$df[2])

# EX1 ANA
m.pCOD.1.ANA <- lm(formula=pCOD~Day,data=pCOD.1.ANA)
summary(m.pCOD.1.ANA)
r.pCOD.1.ANA <- as.numeric(coef(m.pCOD.1.ANA)[2])
R2.pCOD.1.ANA <- summary(m.pCOD.1.ANA)$r.squared
df.r.pCOD.1.ANA <- as.numeric(summary(m.pCOD.1.ANA)$df[2])


# EX2 MA400
m.pCOD.2.MA400 <- lm(formula=pCOD~Day,data=pCOD.2.MA400)
summary(m.pCOD.2.MA400)
r.pCOD.2.MA400 <- as.numeric(coef(m.pCOD.2.MA400)[2])
R2.pCOD.2.MA400 <- summary(m.pCOD.2.MA400)$r.squared
df.r.pCOD.2.MA400 <- as.numeric(summary(m.pCOD.2.MA400)$df[2])

# EX2 MA425
m.pCOD.2.MA425 <- lm(formula=pCOD~Day,data=pCOD.2.MA425)
summary(m.pCOD.2.MA425)
r.pCOD.2.MA425 <- as.numeric(coef(m.pCOD.2.MA425)[2])
R2.pCOD.2.MA425 <- summary(m.pCOD.2.MA425)$r.squared
df.r.pCOD.2.MA425 <- as.numeric(summary(m.pCOD.2.MA425)$df[2])

# EX2 ANA
m.pCOD.2.ANA <- lm(formula=pCOD~Day,data=pCOD.2.ANA)
summary(m.pCOD.2.ANA)
r.pCOD.2.ANA <- as.numeric(coef(m.pCOD.2.ANA)[2])
R2.pCOD.2.ANA <- summary(m.pCOD.2.ANA)$r.squared
df.r.pCOD.2.ANA <- as.numeric(summary(m.pCOD.2.ANA)$df[2])


# Graph pCOD
par(mfrow=c(2,3),mar = c(4.1, 4.1, 2.1, 1.1))
# EX1 MA400
plot(x=pCOD.1.MA400$Day,pCOD.1.MA400$pCOD,
     col="red",type="p",
     main="A: Sludge MA400 ln(pCOD/pCOD1)",
     xlab="Experiment Day",ylab="ln(pCOD/pCOD1)",
     ylim=c(-0.4,0),xlim=c(0,11))
abline(lm(pCOD.1.MA400$pCOD~pCOD.1.MA400$Day),lty=2,col="red",lwd=2)
text(x=2,y=-0.3,label=bquote(R^2 == .(R2.pCOD.1.MA400)))

# EX1 MA425
plot(x=pCOD.1.MA425$Day,pCOD.1.MA425$pCOD,
     col="dodgerblue",type="p",
     main="B: Sludge MA425 ln(pCOD/pCOD1)",
     xlab="Experiment Day",ylab="ln(pCOD/pCOD1)",
     ylim=c(-0.4,0),xlim=c(0,11))
abline(lm(pCOD.1.MA425$pCOD~pCOD.1.MA425$Day),lty=2,col="dodgerblue",lwd=2)
text(x=2,y=-0.3,label=bquote(R^2 == .(R2.pCOD.1.MA425)))

# EX1 ANA
plot(x=pCOD.1.ANA$Day,pCOD.1.ANA$pCOD,
     col="gold",type="p",
     main="C: Sludge ANA ln(pCOD/pCOD1)",
     xlab="Experiment Day",ylab="ln(pCOD/pCOD1)",
     ylim=c(-0.4,0),xlim=c(0,11))
abline(lm(pCOD.1.ANA$pCOD~pCOD.1.ANA$Day),lty=2,col="gold",lwd=2)
text(x=2,y=-0.3,label=bquote(R^2 == .(R2.pCOD.1.ANA)))


# EX2 MA400
plot(x=pCOD.2.MA400$Day,pCOD.2.MA400$pCOD,
     col="red",type="p",
     main="D: Rumen MA400 ln(pCOD/pCOD0)",
     xlab="Experiment Day",ylab="ln(pCOD/pCOD0)",
     ylim=c(-1,0),xlim=c(0,11))
abline(lm(pCOD.2.MA400$pCOD~pCOD.2.MA400$Day),lty=2,col="red",lwd=2)
text(x=2,y=-0.8,label=bquote(R^2 == .(R2.pCOD.2.MA400)))

# EX2 MA425
plot(x=pCOD.2.MA425$Day,pCOD.2.MA425$pCOD,
     col="dodgerblue",type="p",
     main="E: Rumen MA425 ln(pCOD/pCOD0)",
     xlab="Experiment Day",ylab="ln(pCOD/pCOD0)",
     ylim=c(-1,0),xlim=c(0,11))
abline(lm(pCOD.2.MA425$pCOD~pCOD.2.MA425$Day),lty=2,col="dodgerblue",lwd=2)
text(x=2,y=-0.8,label=bquote(R^2 == .(R2.pCOD.2.MA425)))

# EX2 ANA
plot(x=pCOD.2.ANA$Day,pCOD.2.ANA$pCOD,
     col="gold",type="p",
     main="C: Rumen ANA ln(pCOD/pCOD0)",
     xlab="Experiment Day",ylab="ln(pCOD/pCOD0)",
     ylim=c(-1,0),xlim=c(0,11))
abline(lm(pCOD.2.ANA$pCOD~pCOD.2.ANA$Day),lty=2,col="gold",lwd=2)
text(x=2,y=-0.8,label=bquote(R^2 == .(R2.pCOD.2.ANA)))


#### pCOD degradation Rate Stats ####
# Okay, so since we're comparing 6 means, we can't do an ANOVA with itneractions (you get NaN errors). So we instead need to make a confidence interval graph.
# ANOVA without interactions, just to be safe
k.condition.list <- as.numeric(c(k.1.MA400,k.1.MA425,k.1.ANA,k.2.MA400,k.2.MA425,k.2.ANA))
k.condition.inoculum <- c("Sludge","Sludge","Sludge","Rumen","Rumen","Rumen")
k.condition.aeration <- c("MA400","MA425","ANA","MA400","MA425","ANA")

Data.khyd <- as.data.frame(cbind(k.condition.inoculum,k.condition.aeration,k.condition.list))
colnames(Data.khyd) <- c("Inoculum","Aeration","khyd") # I called this khyd before I did extent analysis below, it should be rpCOD. Going back through and fixing all references to it would take a long time.
Data.khyd$khyd <- as.double(Data.khyd$khyd)

# To perform two-factor ANOVA, you could do this:
model.Data.khyd <- aov(khyd~Inoculum+Aeration,Data.khyd) # Two-Factor ANOVA without interaction
summary(model.Data.khyd) # Show the ANOVA table!
etaSquared(model.Data.khyd) # Effect Size. eta.sq is %, the remaining % is from residuals. The partials control for the other variables. See p. 514
eff.Data.khyd <- effect(term="Inoculum*Aeration",mod=model.Data.khyd)
summary(eff.Data.khyd) # effect here gives us the sample means and 95% confidence limits! ASSUMING HOMOGENITY OF VARIANCE UNDER ANOVA
# Also, if we have no interactions, we should use effects with a * term but a model that only has +, to eliminate interaction effects

# To Check Assumptions
# Homogenity of Variance: Levene Test
model.Data.khyd.INTERACTION <- aov(khyd~Inoculum*Aeration,Data.khyd) # Two-Factor ANOVA without interaction
leveneTest(model.Data.khyd.INTERACTION) # Must use a saturated model, meaning you need interaction effects. You gotta use a * formula, not ++: because of how leveneTest works!
# As long as it spits out an insignificant Pr(>F) value (>0.05) you can assume homogeneity of variance isn't violated.
# Normality of Residuals: shapiro-wilks test & QQplot + histogram
resid.Data.khyd <- residuals(model.Data.khyd)
hist(resid.Data.khyd) # This should be roughly normal
qqnorm(resid.Data.khyd) # This should be decently linear
shapiro.test(resid.Data.khyd) # This should have p-value > 0.05, as a significant result would mean normality is violated!
# Independence of Observations: We know they're independent, we took them!
# We cannot use the central limit theorem because our sample mean is not particularly large. Also, we want the CI for the *hydrolysis rates* which are derived from nonlinear regressions. Those have standard errors, is that what we want?

# I think we can use a t-confidence interval, Xbar +/- t_alpha/2,n-1 *s/sqrt(n).
# We have n, t_alpha/2,n-1 can be calculated, xbar and s, or the sample mean and sample standard deviation or standard error of the mean are the estimate and std. error given from the nls model.
# We can also do welch's t-test to compare each set of means, and use Benjamin Hochberg procedure.

# EX1 MA400
N.1.MA400 <- nrow(pCOD.1.MA400)
df.1.MA400 <- N.1.MA400-1
talpha2.1.MA400 <- qt(p=.975,df=df.1.MA400)
summary.1.MA400 <- summary(m.1.MA400)
SEM.1.MA400 <- summary.1.MA400$coefficients[2] # This is the standard error of the mean, or the sample standard error. This is ALREADY the standard deviation divided by the square root of N!
CI95.1.MA400 <- talpha2.1.MA400*SEM.1.MA400/sqrt(nrow(pCOD.1.MA400))

# EX1 MA425
N.1.MA425<- nrow(pCOD.1.MA425)
df.1.MA425 <- N.1.MA425-1
talpha2.1.MA425 <- qt(p=.975,df=df.1.MA425)
summary.1.MA425 <- summary(m.1.MA425)
SEM.1.MA425 <- summary.1.MA425$coefficients[2]
CI95.1.MA425 <- talpha2.1.MA425*SEM.1.MA425/sqrt(nrow(pCOD.1.MA425))

# EX1 ANA
N.1.ANA <- nrow(pCOD.1.ANA)
df.1.ANA <- N.1.ANA-1
talpha2.1.ANA <- qt(p=.975,df=df.1.ANA)
summary.1.ANA <- summary(m.1.ANA)
SEM.1.ANA <- summary.1.ANA$coefficients[2]
CI95.1.ANA <- talpha2.1.ANA*SEM.1.ANA/sqrt(nrow(pCOD.1.ANA))


# EX2 MA400
N.2.MA400 <- nrow(pCOD.2.MA400)
df.2.MA400 <- N.2.MA400-1
talpha2.2.MA400 <- qt(p=.975,df=df.2.MA400)
summary.2.MA400 <- summary(m.2.MA400)
SEM.2.MA400 <- summary.2.MA400$coefficients[2]
CI95.2.MA400 <- talpha2.2.MA400*SEM.2.MA400/sqrt(nrow(pCOD.2.MA400))

# EX2 MA425
N.2.MA425 <- nrow(pCOD.2.MA425)
df.2.MA425 <- N.2.MA425-1
talpha2.2.MA425 <- qt(p=.975,df=df.2.MA425)
summary.2.MA425 <- summary(m.2.MA425)
SEM.2.MA425 <- summary.2.MA425$coefficients[2]
CI95.2.MA425 <- talpha2.2.MA425*SEM.2.MA425/sqrt(nrow(pCOD.2.MA425))

# EX2 ANA
N.2.ANA <- nrow(pCOD.2.ANA)
df.2.ANA <- N.2.ANA-1
talpha2.2.ANA <- qt(p=.975,df=df.2.ANA)
summary.2.ANA <- summary(m.2.ANA)
SEM.2.ANA <- summary.2.ANA$coefficients[2]
CI95.2.ANA <- talpha2.2.ANA*SEM.2.ANA/sqrt(nrow(pCOD.2.ANA))


# Now, because we just have the estimated "means" (khyd rates), df, and SEs, not the raw data, we have to manually calculate this.
# If we had the raw data, we could just do an ANOVA.

# Within Experiment 1
  # 1.MA400 - 1.MA425
SE_1.MA400_1.MA425 <- ((SEM.1.MA400^2)+(SEM.1.MA425^2))^(1/2)
t.stat_1.MA400_1.MA425 <- (k.1.MA400-k.1.MA425)/SE_1.MA400_1.MA425
df_1.MA400_1.MA425 <- ((SEM.1.MA400+SEM.1.MA425)^2)/((SEM.1.MA400^2)/(df.1.MA400)+(SEM.1.MA425^2)/(df.1.MA425))
p_1.MA400_1.MA425 <- pt(q=t.stat_1.MA400_1.MA425,df=df_1.MA400_1.MA425)

  # 1.MA400 - 1.ANA
SE_1.MA400_1.ANA <- ((SEM.1.MA400^2)+(SEM.1.ANA^2))^(1/2)
t.stat_1.MA400_1.ANA <- (k.1.MA400-k.1.ANA)/SE_1.MA400_1.ANA
df_1.MA400_1.ANA <- ((SEM.1.MA400+SEM.1.ANA)^2)/((SEM.1.MA400^2)/(df.1.MA400)+(SEM.1.ANA^2)/(df.1.ANA))
p_1.MA400_1.ANA <- pt(q=t.stat_1.MA400_1.ANA,df=df_1.MA400_1.ANA)

  # 1.MA425 - 1.ANA
SE_1.MA425_1.ANA <- ((SEM.1.MA425^2)+(SEM.1.ANA^2))^(1/2)
t.stat_1.MA425_1.ANA <- (k.1.MA425-k.1.ANA)/SE_1.MA425_1.ANA
df_1.MA425_1.ANA <- ((SEM.1.MA425+SEM.1.ANA)^2)/((SEM.1.MA425^2)/(df.1.MA425)+(SEM.1.ANA^2)/(df.1.ANA))
p_1.MA425_1.ANA <- pt(q=t.stat_1.MA425_1.ANA,df=df_1.MA425_1.ANA)
  

# Within Experiment 2
  # 2.MA400 - 2.MA425
SE_2.MA400_2.MA425 <- ((SEM.2.MA400^2)+(SEM.2.MA425^2))^(1/2)
t.stat_2.MA400_2.MA425 <- (k.2.MA400-k.2.MA425)/SE_2.MA400_2.MA425
df_2.MA400_2.MA425 <- ((SEM.2.MA400+SEM.2.MA425)^2)/((SEM.2.MA400^2)/(df.2.MA400)+(SEM.2.MA425^2)/(df.2.MA425))
p_2.MA400_2.MA425 <- pt(q=t.stat_2.MA400_2.MA425,df=df_2.MA400_2.MA425)

  # 2.MA400 - 2.ANA
SE_2.MA400_2.ANA <- ((SEM.2.MA400^2)+(SEM.2.ANA^2))^(1/2)
t.stat_2.MA400_2.ANA <- (k.2.MA400-k.2.ANA)/SE_2.MA400_2.ANA
df_2.MA400_2.ANA <- ((SEM.2.MA400+SEM.2.ANA)^2)/((SEM.2.MA400^2)/(df.2.MA400)+(SEM.2.ANA^2)/(df.2.ANA))
p_2.MA400_2.ANA <- pt(q=t.stat_2.MA400_2.ANA,df=df_2.MA400_2.ANA)

# 2.MA425 - 2.ANA
SE_2.MA425_2.ANA <- ((SEM.2.MA425^2)+(SEM.2.ANA^2))^(1/2)
t.stat_2.MA425_2.ANA <- (k.2.MA425-k.2.ANA)/SE_2.MA425_2.ANA
df_2.MA425_2.ANA <- ((SEM.2.MA425+SEM.2.ANA)^2)/((SEM.2.MA425^2)/(df.2.MA425)+(SEM.2.ANA^2)/(df.2.ANA))
p_2.MA425_2.ANA <- pt(q=t.stat_2.MA425_2.ANA,df=df_2.MA425_2.ANA)


# Between experiments 1 and 2
  # 1.MA400 - 2.MA400
SE_1.MA400_2.MA400 <- ((SEM.1.MA400^2)+(SEM.2.MA400^2))^(1/2)
t.stat_1.MA400_2.MA400 <- (k.1.MA400-k.2.MA400)/SE_1.MA400_2.MA400
df_1.MA400_2.MA400 <- ((SEM.1.MA400+SEM.2.MA400)^2)/((SEM.1.MA400^2)/(df.1.MA400)+(SEM.2.MA400^2)/(df.2.MA400))
p_1.MA400_2.MA400 <- pt(q=t.stat_1.MA400_2.MA400,df=df_1.MA400_2.MA400)

  # 1.MA400 - 2.MA425
SE_1.MA400_2.MA425 <- ((SEM.1.MA400^2)+(SEM.2.MA425^2))^(1/2)
t.stat_1.MA400_2.MA425 <- (k.1.MA400-k.2.MA425)/SE_1.MA400_2.MA425
df_1.MA400_2.MA425 <- ((SEM.1.MA400+SEM.2.MA425)^2)/((SEM.1.MA400^2)/(df.1.MA400)+(SEM.2.MA425^2)/(df.2.MA425))
p_1.MA400_2.MA425 <- pt(q=t.stat_1.MA400_2.MA425,df=df_1.MA400_2.MA425)

  # 1.MA400 - 2.ANA
SE_1.MA400_2.ANA <- ((SEM.1.MA400^2)+(SEM.2.ANA^2))^(1/2)
t.stat_1.MA400_2.ANA <- (k.1.MA400-k.2.ANA)/SE_1.MA400_2.ANA
df_1.MA400_2.ANA <- ((SEM.1.MA400+SEM.2.ANA)^2)/((SEM.1.MA400^2)/(df.1.MA400)+(SEM.2.ANA^2)/(df.2.ANA))
p_1.MA400_2.ANA <- pt(q=t.stat_1.MA400_2.ANA,df=df_1.MA400_2.ANA)

  # 1.MA425 - 2.MA400
SE_1.MA425_2.MA400 <- ((SEM.1.MA425^2)+(SEM.2.MA400^2))^(1/2)
t.stat_1.MA425_2.MA400 <- (k.1.MA425-k.2.MA400)/SE_1.MA425_2.MA400
df_1.MA425_2.MA400 <- ((SEM.1.MA425+SEM.2.MA400)^2)/((SEM.1.MA425^2)/(df.1.MA425)+(SEM.2.MA400^2)/(df.2.MA400))
p_1.MA425_2.MA400 <- pt(q=t.stat_1.MA425_2.MA400,df=df_1.MA425_2.MA400)

  # 1.MA425 - 2.MA425
SE_1.MA425_2.MA425 <- ((SEM.1.MA425^2)+(SEM.2.MA425^2))^(1/2)
t.stat_1.MA425_2.MA425 <- (k.1.MA425-k.2.MA425)/SE_1.MA425_2.MA425
df_1.MA425_2.MA425 <- ((SEM.1.MA425+SEM.2.MA425)^2)/((SEM.1.MA425^2)/(df.1.MA425)+(SEM.2.MA425^2)/(df.2.MA425))
p_1.MA425_2.MA425 <- pt(q=t.stat_1.MA425_2.MA425,df=df_1.MA425_2.MA425)

  # 1.MA425 - 2.ANA
SE_1.MA425_2.ANA <- ((SEM.1.MA425^2)+(SEM.2.ANA^2))^(1/2)
t.stat_1.MA425_2.ANA <- (k.1.MA425-k.2.ANA)/SE_1.MA425_2.ANA
df_1.MA425_2.ANA <- ((SEM.1.MA425+SEM.2.ANA)^2)/((SEM.1.MA425^2)/(df.1.MA425)+(SEM.2.ANA^2)/(df.2.ANA))
p_1.MA425_2.ANA <- pt(q=t.stat_1.MA425_2.ANA,df=df_1.MA425_2.ANA)

  # 1.ANA - 2.MA400
SE_1.ANA_2.MA400 <- ((SEM.1.ANA^2)+(SEM.2.MA400^2))^(1/2)
t.stat_1.ANA_2.MA400 <- (k.1.ANA-k.2.MA400)/SE_1.ANA_2.MA400
df_1.ANA_2.MA400 <- ((SEM.1.ANA+SEM.2.MA400)^2)/((SEM.1.ANA^2)/(df.1.ANA)+(SEM.2.MA400^2)/(df.2.MA400))
p_1.ANA_2.MA400 <- pt(q=t.stat_1.ANA_2.MA400,df=df_1.ANA_2.MA400)

  # 1.ANA - 2.MA425
SE_1.ANA_2.MA425 <- ((SEM.1.ANA^2)+(SEM.2.MA425^2))^(1/2)
t.stat_1.ANA_2.MA425 <- (k.1.ANA-k.2.MA425)/SE_1.ANA_2.MA425
df_1.ANA_2.MA425 <- ((SEM.1.ANA+SEM.2.MA425)^2)/((SEM.1.ANA^2)/(df.1.ANA)+(SEM.2.MA425^2)/(df.2.MA425))
p_1.ANA_2.MA425 <- pt(q=t.stat_1.ANA_2.MA425,df=df_1.ANA_2.MA425)

  # 1.ANA - 2.ANA
SE_1.ANA_2.ANA <- ((SEM.1.ANA^2)+(SEM.2.ANA^2))^(1/2)
t.stat_1.ANA_2.ANA <- (k.1.ANA-k.2.ANA)/SE_1.ANA_2.ANA
df_1.ANA_2.ANA <- ((SEM.1.ANA+SEM.2.ANA)^2)/((SEM.1.ANA^2)/(df.1.ANA)+(SEM.2.ANA^2)/(df.2.ANA))
p_1.ANA_2.ANA <- pt(q=t.stat_1.ANA_2.ANA,df=df_1.ANA_2.ANA)


Compairison <- c("1.MA400-1.MA425","1.MA400-1.ANA","1.MA425-1.ANA",
                     "2.MA400-2.MA425","2.MA400-2.ANA","2.MA425-2.ANA",
                     "1.MA400-2.MA400","1.MA400-2.MA425","1.MA400-2.ANA",
                     "1.MA425-2.MA400","1.MA425-2.MA425","1.MA425-2.ANA",
                     "1.ANA-2.MA400","1.ANA-2.MA425","1.ANA-2.ANA")
p.value <- c(p_1.MA400_1.MA425,p_1.MA400_1.ANA,p_1.MA425_1.ANA,
                 p_2.MA400_2.MA425,p_2.MA400_2.ANA,p_2.MA425_2.ANA,
                 p_1.MA400_2.MA400,p_1.MA400_2.MA425,p_1.MA400_2.ANA,
                 p_1.MA425_2.MA400,p_1.MA425_2.MA425,p_1.MA425_2.ANA,
                 p_1.ANA_2.MA400,p_1.ANA_2.MA425,p_1.ANA_2.ANA)
khyd.t.tests <- as.data.frame(cbind(Compairison,p.value))

write.csv(khyd.t.tests, "rpcod t tests.csv")
# So, none of those end up significant.

#### Extent of Solubilization ####
# Dr. Kuang recommended I also do this. So we're fitting data to this equation:
# ln(1-sCOD/COD_initial)=-r_mass*t+c

Data.Extent <- read.csv("Data For R/DATA Extent.csv")

# Once again, we need separate dataframes for each condition that removes day 0 FOR SLUDGE ONLY because it's composite and NAs. This time of COD and sCOD
# 1.MA400
Extent.1.MA400 <- as.data.frame(cbind(Data.Extent$Day,Data.Extent$X1_MA400))
colnames(Extent.1.MA400) <- c("Day","Extent")
Extent.1.MA400 <- subset(Extent.1.MA400,is.na(Extent)==FALSE)

# 1.MA425
Extent.1.MA425 <- as.data.frame(cbind(Data.Extent$Day,Data.Extent$X1_MA425))
colnames(Extent.1.MA425) <- c("Day","Extent")
Extent.1.MA425 <- subset(Extent.1.MA425,is.na(Extent)==FALSE)

# 1.ANA
Extent.1.ANA <- as.data.frame(cbind(Data.Extent$Day,Data.Extent$X1_ANA))
colnames(Extent.1.ANA) <- c("Day","Extent")
Extent.1.ANA <- subset(Extent.1.ANA,is.na(Extent)==FALSE)

# 2.MA400
Extent.2.MA400 <- as.data.frame(cbind(Data.Extent$Day,Data.Extent$X2_MA400))
colnames(Extent.2.MA400) <- c("Day","Extent")
Extent.2.MA400 <- subset(Extent.2.MA400,is.na(Extent)==FALSE)

# 2.MA425
Extent.2.MA425 <- as.data.frame(cbind(Data.Extent$Day,Data.Extent$X2_MA425))
colnames(Extent.2.MA425) <- c("Day","Extent")
Extent.2.MA425 <- subset(Extent.2.MA425,is.na(Extent)==FALSE)

# 2.ANA
Extent.2.ANA <- as.data.frame(cbind(Data.Extent$Day,Data.Extent$X2_ANA))
colnames(Extent.2.ANA) <- c("Day","Extent")
Extent.2.ANA <- subset(Extent.2.ANA,is.na(Extent)==FALSE)

# nls time
# ln(1-sCOD/COD_initial)=-rt+c
# r=(ln(1-sCOD/COD_initial)-c)/-t
# In hindsight, I probably should've figured out how to make a custom function for this. Oh well.

# 1.MA400
E.AVE.1.MA400 <- mean(Extent.1.MA400$Extent)
T.E.1.MA400 <- Extent.1.MA400$Day[nrow(Extent.1.MA400)]-Extent.1.MA400$Day[1]
cguess.1.MA400 <- Extent.1.MA400$Extent[1]
rguess.1.MA400 <- (E.AVE.1.MA400-cguess.1.MA400)/(-T.E.1.MA400)

m.E.1.MA400 <- nls(E~-r*t+c,data=list(E=Extent.1.MA400$Extent,t=Extent.1.MA400$Day),start=list(r=rguess.1.MA400,c=cguess.1.MA400))
cor(Extent.1.MA400$Extent,predict(m.E.1.MA400))
summary(m.E.1.MA400)
r.1.MA400 <- as.numeric(coef(m.E.1.MA400)[1])
c.1.MA400 <- as.numeric(coef(m.E.1.MA400)[2])

# 1.MA425
E.AVE.1.MA425 <- mean(Extent.1.MA425$Extent)
T.E.1.MA425 <- Extent.1.MA425$Day[nrow(Extent.1.MA425)]-Extent.1.MA425$Day[1]
cguess.1.MA425 <- Extent.1.MA425$Extent[1]
rguess.1.MA425 <- (E.AVE.1.MA425-cguess.1.MA425)/(-T.E.1.MA425)

m.E.1.MA425 <- nls(E~-r*t+c,data=list(E=Extent.1.MA425$Extent,t=Extent.1.MA425$Day),start=list(r=rguess.1.MA425,c=cguess.1.MA425))
cor(Extent.1.MA425$Extent,predict(m.E.1.MA425))
summary(m.E.1.MA425)
r.1.MA425 <- as.numeric(coef(m.E.1.MA425)[1])
c.1.MA425 <- as.numeric(coef(m.E.1.MA425)[2])

# 1.ANA
E.AVE.1.ANA <- mean(Extent.1.ANA$Extent)
T.E.1.ANA <- Extent.1.ANA$Day[nrow(Extent.1.ANA)]-Extent.1.ANA$Day[1]
cguess.1.ANA <- Extent.1.ANA$Extent[1]
rguess.1.ANA <- (E.AVE.1.ANA-cguess.1.ANA)/(-T.E.1.ANA)

m.E.1.ANA <- nls(E~-r*t+c,data=list(E=Extent.1.ANA$Extent,t=Extent.1.ANA$Day),start=list(r=rguess.1.ANA,c=cguess.1.ANA))
cor(Extent.1.ANA$Extent,predict(m.E.1.ANA))
summary(m.E.1.ANA)
r.1.ANA <- as.numeric(coef(m.E.1.ANA)[1])
c.1.ANA <- as.numeric(coef(m.E.1.ANA)[2])


# 2.MA400
E.AVE.2.MA400 <- mean(Extent.2.MA400$Extent)
T.E.2.MA400 <- Extent.2.MA400$Day[nrow(Extent.2.MA400)]-Extent.2.MA400$Day[1]
cguess.2.MA400 <- Extent.2.MA400$Extent[1]
rguess.2.MA400 <- (E.AVE.2.MA400-cguess.2.MA400)/(-T.E.2.MA400)

m.E.2.MA400 <- nls(E~-r*t+c,data=list(E=Extent.2.MA400$Extent,t=Extent.2.MA400$Day),start=list(r=rguess.2.MA400,c=cguess.2.MA400))
cor(Extent.2.MA400$Extent,predict(m.E.2.MA400))
summary(m.E.2.MA400)
r.2.MA400 <- as.numeric(coef(m.E.2.MA400)[1])
c.2.MA400 <- as.numeric(coef(m.E.2.MA400)[2])

# 2.MA425
E.AVE.2.MA425 <- mean(Extent.2.MA425$Extent)
T.E.2.MA425 <- Extent.2.MA425$Day[nrow(Extent.2.MA425)]-Extent.2.MA425$Day[1]
cguess.2.MA425 <- Extent.2.MA425$Extent[1]
rguess.2.MA425 <- (E.AVE.2.MA425-cguess.2.MA425)/(-T.E.2.MA425)

m.E.2.MA425 <- nls(E~-r*t+c,data=list(E=Extent.2.MA425$Extent,t=Extent.2.MA425$Day),start=list(r=rguess.2.MA425,c=cguess.2.MA425))
cor(Extent.2.MA425$Extent,predict(m.E.2.MA425))
summary(m.E.2.MA425)
r.2.MA425 <- as.numeric(coef(m.E.2.MA425)[1])
c.2.MA425 <- as.numeric(coef(m.E.2.MA425)[2])

# 2.ANA
E.AVE.2.ANA <- mean(Extent.2.ANA$Extent)
T.E.2.ANA <- Extent.2.ANA$Day[nrow(Extent.2.ANA)]-Extent.2.ANA$Day[1]
cguess.2.ANA <- Extent.2.ANA$Extent[1]
rguess.2.ANA <- (E.AVE.2.ANA-cguess.2.ANA)/(-T.E.2.ANA)

m.E.2.ANA <- nls(E~-r*t+c,data=list(E=Extent.2.ANA$Extent,t=Extent.2.ANA$Day),start=list(r=rguess.2.ANA,c=cguess.2.ANA))
cor(Extent.2.ANA$Extent,predict(m.E.2.ANA))
summary(m.E.2.ANA)
r.2.ANA <- as.numeric(coef(m.E.2.ANA)[1])
c.2.ANA <- as.numeric(coef(m.E.1.MA400)[2])

# Graph Extent
par(mfrow=c(2,3),mar = c(4.1, 4.1, 2.1, 1.1))

# Experiment 1 on the top row
# MA400
plot(x=Extent.1.MA400$Day,Extent.1.MA400$Extent,
     col="red",type="p",
     main="A: Sludge MA400 ln(1-Extent)",
     xlab="Experiment Day",ylab="ln(1-Extent)",
     ylim=c(-0.5,0),xlim=c(0,11))
lines(Extent.1.MA400$Day,predict(m.E.1.MA400),lty=2,col="red",lwd=2)
# MA425
plot(x=Extent.1.MA425$Day,Extent.1.MA425$Extent,
     col="dodgerblue",type="p",
     main="B: Sludge MA425 ln(1-Extent)",
     xlab="Experiment Day",ylab="ln(1-Extent)",
     ylim=c(-0.5,0),xlim=c(0,11))
lines(Extent.1.MA425$Day,predict(m.E.1.MA425),lty=2,col="dodgerblue",lwd=2)
# ANA
plot(x=Extent.1.ANA$Day,Extent.1.ANA$Extent,
     col="gold",type="p",
     main="C: Sludge ANA ln(1-Extent)",
     xlab="Experiment Day",ylab="ln(1-Extent)",
     ylim=c(-0.5,0),xlim=c(0,11))
lines(Extent.1.ANA$Day,predict(m.E.1.ANA),lty=2,col="gold",lwd=2)

# Experiment 2 on the bottom row
# MA400
plot(x=Extent.2.MA400$Day,Extent.2.MA400$Extent,
     col="red",type="p",
     main="D: Rumen MA400 ln(1-Extent)",
     xlab="Experiment Day",ylab="ln(1-Extent)",
     ylim=c(-1.5,0),xlim=c(0,11))
lines(Extent.2.MA400$Day,predict(m.E.2.MA400),lty=2,col="red",lwd=2)
# MA425
plot(x=Extent.2.MA425$Day,Extent.2.MA425$Extent,
     col="dodgerblue",type="p",
     main="E: Rumen MA425 ln(1-Extent)",
     xlab="Experiment Day",ylab="ln(1-Extent)",
     ylim=c(-1.5,0),xlim=c(0,11))
lines(Extent.2.MA425$Day,predict(m.E.2.MA425),lty=2,col="dodgerblue",lwd=2)
# ANA
plot(x=Extent.2.ANA$Day,Extent.2.ANA$Extent,
     col="gold",type="p",
     main="F: Rumen ANA ln(1-Extent)",
     xlab="Experiment Day",ylab="ln(1-Extent)",
     ylim=c(-1.5,0),xlim=c(0,11))
lines(Extent.2.ANA$Day,predict(m.E.2.ANA),lty=2,col="gold",lwd=2)



#### rmass Rate Stats ####
# Okay, so since we're comparing 6 means, we can't do an ANOVA with itneractions (you get NaN errors). So we instead need to make a confidence interval graph.
# ANOVA without interactions, just to be safe
r.condition.list <- as.numeric(c(r.1.MA400,r.1.MA425,r.1.ANA,r.2.MA400,r.2.MA425,r.2.ANA))
r.condition.inoculum <- c("Sludge","Sludge","Sludge","Rumen","Rumen","Rumen")
r.condition.aeration <- c("MA400","MA425","ANA","MA400","MA425","ANA")

Data.rmass <- as.data.frame(cbind(r.condition.inoculum,r.condition.aeration,r.condition.list))
colnames(Data.rmass) <- c("Inoculum","Aeration","rmass")
Data.rmass$rmass <- as.double(Data.rmass$rmass)

# To perform two-factor ANOVA, you could do this:
model.Data.rmass <- aov(rmass~Inoculum+Aeration,Data.rmass) # Two-Factor ANOVA without interaction
summary(model.Data.rmass) # Show the ANOVA table!
etaSquared(model.Data.rmass) # Effect Size. eta.sq is %, the remaining % is from residuals. The partials control for the other variables. See p. 514
eff.Data.rmass <- effect(term="Inoculum*Aeration",mod=model.Data.rmass)
summary(eff.Data.rmass) # effect here gives us the sample means and 95% confidence limits! ASSUMING HOMOGENITY OF VARIANCE UNDER ANOVA
# Also, if we have no interactions, we should use effects with a * term but a model that only has +, to eliminate interaction effects

# To Check Assumptions
# Homogenity of Variance: Levene Test
model.Data.rmass.WI <- aov(rmass~Inoculum*Aeration,Data.rmass)
leveneTest(model.Data.rmass.WI) # Must use a saturated model, meaning you need interaction effects. You gotta use a * formula, not ++: because of how leveneTest works!
# As long as it spits out an insignificant Pr(>F) value (>0.05) you can assume homogeneity of variance isn't violated.
# Normality of Residuals: shapiro-wilks test & QQplot + histogram
resid.Data.rmass <- residuals(model.Data.rmass)
hist(resid.Data.rmass) # This should be roughly normal
qqnorm(resid.Data.rmass) # This should be decently linear
shapiro.test(resid.Data.rmass) # This should have p-value > 0.05, as a significant result would mean normality is violated!
# Independence of Observations: We know they're independent, we took them!
# We cannot use the central limit theorem because our sample mean is not particularly large. Also, we want the CI for the *hydrolysis rates* which are derived from nonlinear regressions. Those have standard errors, is that what we want?

# I think we can use a t-confidence interval, Xbar +/- t_alpha/2,n-1 *s/sqrt(n).
# We have n, t_alpha/2,n-1 can be calculated, xbar and s, or the sample mean and sample standard deviation or standard error of the mean are the estimate and std. error given from the nls model.
# We can also do welch's t-test to compare each set of means, and use Benjamin Hochberg procedure.
# df is N-2 here because we had to solve for r AND c!

# EX1 MA400
N.E.1.MA400 <- nrow(Extent.1.MA400)
df.E.1.MA400 <- N.E.1.MA400-2
talpha2.E.1.MA400 <- qt(p=.975,df=df.E.1.MA400)
summary.E.1.MA400 <- summary(m.E.1.MA400)
SEM.E.1.MA400 <- summary.E.1.MA400$coefficients[1,2] # This is the standard error of the mean, or the sample standard error. This is ALREADY the standard deviation divided by the square root of N!
CI95.E.1.MA400 <- talpha2.E.1.MA400*SEM.E.1.MA400/sqrt(N.E.1.MA400)

# EX1 MA425
N.E.1.MA425 <- nrow(Extent.1.MA425)
df.E.1.MA425 <- N.E.1.MA425-2
talpha2.E.1.MA425 <- qt(p=.975,df=df.E.1.MA425)
summary.E.1.MA425 <- summary(m.E.1.MA425)
SEM.E.1.MA425 <- summary.E.1.MA425$coefficients[1,2]
CI95.E.1.MA425 <- talpha2.E.1.MA425*SEM.E.1.MA425/sqrt(N.E.1.MA425)

# EX1 ANA
N.E.1.ANA <- nrow(Extent.1.ANA)
df.E.1.ANA <- N.E.1.ANA-2
talpha2.E.1.ANA <- qt(p=.975,df=df.E.1.ANA)
summary.E.1.ANA <- summary(m.E.1.ANA)
SEM.E.1.ANA <- summary.E.1.ANA$coefficients[1,2]
CI95.E.1.ANA <- talpha2.E.1.ANA*SEM.E.1.ANA/sqrt(N.E.1.ANA)


# EX2 MA400
N.E.2.MA400 <- nrow(Extent.2.MA400)
df.E.2.MA400 <- N.E.2.MA400-2
talpha2.E.2.MA400 <- qt(p=.975,df=df.E.2.MA400)
summary.E.2.MA400 <- summary(m.E.2.MA400)
SEM.E.2.MA400 <- summary.E.2.MA400$coefficients[1,2]
CI95.E.2.MA400 <- talpha2.E.2.MA400*SEM.E.2.MA400/sqrt(N.E.2.MA400)

# EX2 MA425
N.E.2.MA425 <- nrow(Extent.2.MA425)
df.E.2.MA425 <- N.E.2.MA425-2
talpha2.E.2.MA425 <- qt(p=.975,df=df.E.2.MA425)
summary.E.2.MA425 <- summary(m.E.2.MA425)
SEM.E.2.MA425 <- summary.E.2.MA425$coefficients[1,2]
CI95.E.2.MA425 <- talpha2.E.2.MA425*SEM.E.2.MA425/sqrt(N.E.2.MA425)

# EX2 ANA
N.E.2.ANA <- nrow(Extent.2.ANA)
df.E.2.ANA <- N.E.2.ANA-2
talpha2.E.2.ANA <- qt(p=.975,df=df.E.2.ANA)
summary.E.2.ANA <- summary(m.E.2.ANA)
SEM.E.2.ANA <- summary.E.2.ANA$coefficients[1,2]
CI95.E.2.ANA <- talpha2.E.2.ANA*SEM.E.2.ANA/sqrt(N.E.2.ANA)

Data.Groups.Names <- cbind("MA400","MA425","ANA")
Data.Groups <- cbind(1,2,3)

par(mfrow=c(2,2),mar = c(4.1, 5.1, 2.1, 1.1))

# Experiment 1 on the left, rpCOD on top
plot(x=1,y=k.1.MA400,type="n",
     main=expression("A: Sludge r"[pCOD]*" Values"),
     xlab="Condition",ylab=expression("r"[pCOD]*" (d"^"-1"*")"),
     ylim=c(0,0.05),xlim=c(0,4),xaxt="n")
errbar(x=1,y=k.1.MA400,
       yplus=k.1.MA400+CI95.1.MA400,
       yminus=k.1.MA400-CI95.1.MA400,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="red",col="red")
errbar(x=2,y=k.1.MA425,
       yplus=k.1.MA425+CI95.1.MA425,
       yminus=k.1.MA425-CI95.1.MA425,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="dodgerblue",col="dodgerblue")
errbar(x=3,y=k.1.ANA,
       yplus=k.1.ANA+CI95.1.ANA,
       yminus=k.1.ANA-CI95.1.ANA,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="gold",col="gold")
axis(1,at=Data.Groups,labels=Data.Groups.Names)

# Experiment 2 on the right, rpCOD on top
plot(x=1,y=k.2.MA400,type="n",
     main=expression("B: Rumen r"[pCOD]*" Values"),
     xlab="Condition",ylab=expression("r"[pCOD]*" (d"^"-1"*")"),
     ylim=c(0,0.2),xlim=c(0,4),xaxt="n")
errbar(x=1,y=k.2.MA400,
       yplus=k.2.MA400+CI95.2.MA400,
       yminus=k.2.MA400-CI95.2.MA400,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="red",col="red")
errbar(x=2,y=k.2.MA425,
       yplus=k.2.MA425+CI95.2.MA425,
       yminus=k.2.MA425-CI95.2.MA425,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="dodgerblue",col="dodgerblue")
errbar(x=3,y=k.2.ANA,
       yplus=k.2.ANA+CI95.2.ANA,
       yminus=k.2.ANA-CI95.2.ANA,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="gold",col="gold")
axis(1,at=Data.Groups,labels=Data.Groups.Names)


# Experiment 1 rmass
plot(x=1,y=r.1.MA400,type="n",
     main=expression("C: Sludge r"[mass]*" Values"),
     xlab="Condition",ylab=expression("r"[mass]*" (d"^"-1"*")"),
     ylim=c(0,0.05),xlim=c(0,4),xaxt="n")
errbar(x=1,y=r.1.MA400,
       yplus=r.1.MA400+CI95.E.1.MA400,
       yminus=r.1.MA400-CI95.E.1.MA400,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="red",col="red")
errbar(x=2,y=r.1.MA425,
       yplus=r.1.MA425+CI95.E.1.MA425,
       yminus=r.1.MA425-CI95.E.1.MA425,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="dodgerblue",col="dodgerblue")
errbar(x=3,y=r.1.ANA,
       yplus=r.1.ANA+CI95.E.1.ANA,
       yminus=r.1.ANA-CI95.E.1.ANA,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="gold",col="gold")
axis(1,at=Data.Groups,labels=Data.Groups.Names)

# Experiment 2 rmass
plot(x=1,y=r.2.MA400,type="n",
     main=expression("D: Rumen r"[mass]*" Values"),
     xlab="Condition",ylab=expression("r"[mass]*" (d"^"-1"*")"),
     ylim=c(0,0.15),xlim=c(0,4),xaxt="n")
errbar(x=1,y=r.2.MA400,
       yplus=r.2.MA400+CI95.E.2.MA400,
       yminus=r.2.MA400-CI95.E.2.MA400,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="red",col="red")
errbar(x=2,y=r.2.MA425,
       yplus=r.2.MA425+CI95.E.2.MA425,
       yminus=r.2.MA425-CI95.E.2.MA425,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="dodgerblue",col="dodgerblue")
errbar(x=3,y=r.2.ANA,
       yplus=r.2.ANA+CI95.E.2.ANA,
       yminus=r.2.ANA-CI95.E.2.ANA,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="gold",col="gold")
axis(1,at=Data.Groups,labels=Data.Groups.Names)


# Now each kind on their own

par(mfrow=c(1,2),mar = c(4.1, 5.1, 2.1, 1.1))

# Experiment 1 on the left, rpCOD on top
plot(x=1,y=k.1.MA400,type="n",
     main=expression("A: Sludge r"[pCOD]*" Values"),
     xlab="Condition",ylab=expression("r"[pCOD]*" (d"^"-1"*")"),
     ylim=c(0,0.05),xlim=c(0,4),xaxt="n")
errbar(x=1,y=k.1.MA400,
       yplus=k.1.MA400+CI95.1.MA400,
       yminus=k.1.MA400-CI95.1.MA400,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="red",col="red")
errbar(x=2,y=k.1.MA425,
       yplus=k.1.MA425+CI95.1.MA425,
       yminus=k.1.MA425-CI95.1.MA425,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="dodgerblue",col="dodgerblue")
errbar(x=3,y=k.1.ANA,
       yplus=k.1.ANA+CI95.1.ANA,
       yminus=k.1.ANA-CI95.1.ANA,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="gold",col="gold")
axis(1,at=Data.Groups,labels=Data.Groups.Names)

# Experiment 2 on the right, rpCOD on top
plot(x=1,y=k.2.MA400,type="n",
     main=expression("B: Rumen r"[pCOD]*" Values"),
     xlab="Condition",ylab=expression("r"[pCOD]*" (d"^"-1"*")"),
     ylim=c(0,0.2),xlim=c(0,4),xaxt="n")
errbar(x=1,y=k.2.MA400,
       yplus=k.2.MA400+CI95.2.MA400,
       yminus=k.2.MA400-CI95.2.MA400,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="red",col="red")
errbar(x=2,y=k.2.MA425,
       yplus=k.2.MA425+CI95.2.MA425,
       yminus=k.2.MA425-CI95.2.MA425,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="dodgerblue",col="dodgerblue")
errbar(x=3,y=k.2.ANA,
       yplus=k.2.ANA+CI95.2.ANA,
       yminus=k.2.ANA-CI95.2.ANA,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="gold",col="gold")
axis(1,at=Data.Groups,labels=Data.Groups.Names)


par(mfrow=c(1,2),mar = c(4.1, 5.1, 2.1, 1.1))
# Experiment 1 rmass
plot(x=1,y=r.1.MA400,type="n",
     main=expression("C: Sludge r"[mass]*" Values"),
     xlab="Condition",ylab=expression("r"[mass]*" (d"^"-1"*")"),
     ylim=c(0,0.05),xlim=c(0,4),xaxt="n")
errbar(x=1,y=r.1.MA400,
       yplus=r.1.MA400+CI95.E.1.MA400,
       yminus=r.1.MA400-CI95.E.1.MA400,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="red",col="red")
errbar(x=2,y=r.1.MA425,
       yplus=r.1.MA425+CI95.E.1.MA425,
       yminus=r.1.MA425-CI95.E.1.MA425,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="dodgerblue",col="dodgerblue")
errbar(x=3,y=r.1.ANA,
       yplus=r.1.ANA+CI95.E.1.ANA,
       yminus=r.1.ANA-CI95.E.1.ANA,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="gold",col="gold")
axis(1,at=Data.Groups,labels=Data.Groups.Names)

# Experiment 2 rmass
plot(x=1,y=r.2.MA400,type="n",
     main=expression("D: Rumen r"[mass]*" Values"),
     xlab="Condition",ylab=expression("r"[mass]*" (d"^"-1"*")"),
     ylim=c(0,0.15),xlim=c(0,4),xaxt="n")
errbar(x=1,y=r.2.MA400,
       yplus=r.2.MA400+CI95.E.2.MA400,
       yminus=r.2.MA400-CI95.E.2.MA400,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="red",col="red")
errbar(x=2,y=r.2.MA425,
       yplus=r.2.MA425+CI95.E.2.MA425,
       yminus=r.2.MA425-CI95.E.2.MA425,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="dodgerblue",col="dodgerblue")
errbar(x=3,y=r.2.ANA,
       yplus=r.2.ANA+CI95.E.2.ANA,
       yminus=r.2.ANA-CI95.E.2.ANA,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="gold",col="gold")
axis(1,at=Data.Groups,labels=Data.Groups.Names)



# Now, because we just have the estimated "means" (khyd rates), df, and SEs, not the raw data, we have to manually calculate this.
# If we had the raw data, we could just do an ANOVA.

# Within Experiment 1
# 1.MA400 - 1.MA425
SE.E_1.MA400_1.MA425 <- ((SEM.E.1.MA400^2)+(SEM.E.1.MA425^2))^(1/2)
t.stat.E_1.MA400_1.MA425 <- (r.1.MA400-r.1.MA425)/SE.E_1.MA400_1.MA425
df.E_1.MA400_1.MA425 <- ((SEM.E.1.MA400+SEM.E.1.MA425)^2)/((SEM.E.1.MA400^2)/(df.E.1.MA400)+(SEM.E.1.MA425^2)/(df.E.1.MA425))
p.E_1.MA400_1.MA425 <- pt(q=t.stat.E_1.MA400_1.MA425,df=df.E_1.MA400_1.MA425)

# 1.MA400 - 1.ANA
SE.E_1.MA400_1.ANA <- ((SEM.E.1.MA400^2)+(SEM.E.1.ANA^2))^(1/2)
t.stat.E_1.MA400_1.ANA <- (r.1.MA400-r.1.ANA)/SE.E_1.MA400_1.ANA
df.E_1.MA400_1.ANA <- ((SEM.E.1.MA400+SEM.E.1.ANA)^2)/((SEM.E.1.MA400^2)/(df.E.1.MA400)+(SEM.E.1.ANA^2)/(df.E.1.ANA))
p.E_1.MA400_1.ANA <- pt(q=t.stat.E_1.MA400_1.ANA,df=df.E_1.MA400_1.ANA)

# 1.MA425 - 1.ANA
SE.E_1.MA425_1.ANA <- ((SEM.E.1.MA425^2)+(SEM.E.1.ANA^2))^(1/2)
t.stat.E_1.MA425_1.ANA <- (r.1.MA425-r.1.ANA)/SE.E_1.MA425_1.ANA
df.E_1.MA425_1.ANA <- ((SEM.E.1.MA425+SEM.E.1.ANA)^2)/((SEM.E.1.MA425^2)/(df.E.1.MA425)+(SEM.E.1.ANA^2)/(df.E.1.ANA))
p.E_1.MA425_1.ANA <- pt(q=t.stat.E_1.MA425_1.ANA,df=df.E_1.MA425_1.ANA)


# Within Experiment 2
# 2.MA400 - 2.MA425
SE.E_2.MA400_2.MA425 <- ((SEM.E.2.MA400^2)+(SEM.E.2.MA425^2))^(1/2)
t.stat.E_2.MA400_2.MA425 <- (r.2.MA400-r.2.MA425)/SE.E_2.MA400_2.MA425
df.E_2.MA400_2.MA425 <- ((SEM.E.2.MA400+SEM.E.2.MA425)^2)/((SEM.E.2.MA400^2)/(df.E.2.MA400)+(SEM.E.2.MA425^2)/(df.E.2.MA425))
p.E_2.MA400_2.MA425 <- pt(q=t.stat.E_2.MA400_2.MA425,df=df.E_2.MA400_2.MA425)

# 2.MA400 - 2.ANA
SE.E_2.MA400_2.ANA <- ((SEM.E.2.MA400^2)+(SEM.E.2.ANA^2))^(1/2)
t.stat.E_2.MA400_2.ANA <- (r.2.MA400-r.2.ANA)/SE.E_2.MA400_2.ANA
df.E_2.MA400_2.ANA <- ((SEM.E.2.MA400+SEM.E.2.ANA)^2)/((SEM.E.2.MA400^2)/(df.E.2.MA400)+(SEM.E.2.ANA^2)/(df.E.2.ANA))
p.E_2.MA400_2.ANA <- pt(q=t.stat.E_2.MA400_2.ANA,df=df.E_2.MA400_2.ANA)

# 2.MA425 - 2.ANA
SE.E_2.MA425_2.ANA <- ((SEM.E.2.MA425^2)+(SEM.E.2.ANA^2))^(1/2)
t.stat.E_2.MA425_2.ANA <- (r.2.MA425-r.2.ANA)/SE.E_2.MA425_2.ANA
df.E_2.MA425_2.ANA <- ((SEM.E.2.MA425+SEM.E.2.ANA)^2)/((SEM.E.2.MA425^2)/(df.E.2.MA425)+(SEM.E.2.ANA^2)/(df.E.2.ANA))
p.E_2.MA425_2.ANA <- pt(q=t.stat.E_2.MA425_2.ANA,df=df.E_2.MA425_2.ANA)


# Between experiments 1 and 2
# 1.MA400 - 2.MA400
SE.E_1.MA400_2.MA400 <- ((SEM.E.1.MA400^2)+(SEM.E.2.MA400^2))^(1/2)
t.stat.E_1.MA400_2.MA400 <- (r.1.MA400-r.2.MA400)/SE.E_1.MA400_2.MA400
df.E_1.MA400_2.MA400 <- ((SEM.E.1.MA400+SEM.E.2.MA400)^2)/((SEM.E.1.MA400^2)/(df.E.1.MA400)+(SEM.E.2.MA400^2)/(df.E.2.MA400))
p.E_1.MA400_2.MA400 <- pt(q=t.stat.E_1.MA400_2.MA400,df=df.E_1.MA400_2.MA400)

# 1.MA400 - 2.MA425
SE.E_1.MA400_2.MA425 <- ((SEM.E.1.MA400^2)+(SEM.E.2.MA425^2))^(1/2)
t.stat.E_1.MA400_2.MA425 <- (r.1.MA400-r.2.MA425)/SE.E_1.MA400_2.MA425
df.E_1.MA400_2.MA425 <- ((SEM.E.1.MA400+SEM.E.2.MA425)^2)/((SEM.E.1.MA400^2)/(df.E.1.MA400)+(SEM.E.2.MA425^2)/(df.E.2.MA425))
p.E_1.MA400_2.MA425 <- pt(q=t.stat.E_1.MA400_2.MA425,df=df.E_1.MA400_2.MA425)

# 1.MA400 - 2.ANA
SE.E_1.MA400_2.ANA <- ((SEM.E.1.MA400^2)+(SEM.E.2.ANA^2))^(1/2)
t.stat.E_1.MA400_2.ANA <- (r.1.MA400-r.2.ANA)/SE.E_1.MA400_2.ANA
df.E_1.MA400_2.ANA <- ((SEM.E.1.MA400+SEM.E.2.ANA)^2)/((SEM.E.1.MA400^2)/(df.E.1.MA400)+(SEM.E.2.ANA^2)/(df.E.2.ANA))
p.E_1.MA400_2.ANA <- pt(q=t.stat.E_1.MA400_2.ANA,df=df.E_1.MA400_2.ANA)

# 1.MA425 - 2.MA400
SE.E_1.MA425_2.MA400 <- ((SEM.E.1.MA425^2)+(SEM.E.2.MA400^2))^(1/2)
t.stat.E_1.MA425_2.MA400 <- (r.1.MA425-r.2.MA400)/SE.E_1.MA425_2.MA400
df.E_1.MA425_2.MA400 <- ((SEM.E.1.MA425+SEM.E.2.MA400)^2)/((SEM.E.1.MA425^2)/(df.E.1.MA425)+(SEM.E.2.MA400^2)/(df.E.2.MA400))
p.E_1.MA425_2.MA400 <- pt(q=t.stat.E_1.MA425_2.MA400,df=df.E_1.MA425_2.MA400)

# 1.MA425 - 2.MA425
SE.E_1.MA425_2.MA425 <- ((SEM.E.1.MA425^2)+(SEM.E.2.MA425^2))^(1/2)
t.stat.E_1.MA425_2.MA425 <- (r.1.MA425-r.2.MA425)/SE.E_1.MA425_2.MA425
df.E_1.MA425_2.MA425 <- ((SEM.E.1.MA425+SEM.E.2.MA425)^2)/((SEM.E.1.MA425^2)/(df.E.1.MA425)+(SEM.E.2.MA425^2)/(df.E.2.MA425))
p.E_1.MA425_2.MA425 <- pt(q=t.stat.E_1.MA425_2.MA425,df=df.E_1.MA425_2.MA425)

# 1.MA425 - 2.ANA
SE.E_1.MA425_2.ANA <- ((SEM.E.1.MA425^2)+(SEM.E.2.ANA^2))^(1/2)
t.stat.E_1.MA425_2.ANA <- (r.1.MA425-r.2.ANA)/SE.E_1.MA425_2.ANA
df.E_1.MA425_2.ANA <- ((SEM.E.1.MA425+SEM.E.2.ANA)^2)/((SEM.E.1.MA425^2)/(df.E.1.MA425)+(SEM.E.2.ANA^2)/(df.E.2.ANA))
p.E_1.MA425_2.ANA <- pt(q=t.stat.E_1.MA425_2.ANA,df=df.E_1.MA425_2.ANA)

# 1.ANA - 2.MA400
SE.E_1.ANA_2.MA400 <- ((SEM.E.1.ANA^2)+(SEM.E.2.MA400^2))^(1/2)
t.stat.E_1.ANA_2.MA400 <- (r.1.ANA-r.2.MA400)/SE.E_1.ANA_2.MA400
df.E_1.ANA_2.MA400 <- ((SEM.E.1.ANA+SEM.E.2.MA400)^2)/((SEM.E.1.ANA^2)/(df.E.1.ANA-1)+(SEM.E.2.MA400^2)/(df.E.2.MA400))
p.E_1.ANA_2.MA400 <- pt(q=t.stat.E_1.ANA_2.MA400,df=df.E_1.ANA_2.MA400)

# 1.ANA - 2.MA425
SE.E_1.ANA_2.MA425 <- ((SEM.E.1.ANA^2)+(SEM.E.2.MA425^2))^(1/2)
t.stat.E_1.ANA_2.MA425 <- (r.1.ANA-r.2.MA425)/SE.E_1.ANA_2.MA425
df.E_1.ANA_2.MA425 <- ((SEM.E.1.ANA+SEM.E.2.MA425)^2)/((SEM.E.1.ANA^2)/(df.E.1.ANA)+(SEM.E.2.MA425^2)/(df.E.2.MA425))
p.E_1.ANA_2.MA425 <- pt(q=t.stat.E_1.ANA_2.MA425,df=df.E_1.ANA_2.MA425)

# 1.ANA - 2.ANA
SE.E_1.ANA_2.ANA <- ((SEM.E.1.ANA^2)+(SEM.E.2.ANA^2))^(1/2)
t.stat.E_1.ANA_2.ANA <- (r.1.ANA-r.2.ANA)/SE.E_1.ANA_2.ANA
df.E_1.ANA_2.ANA <- ((SEM.E.1.ANA+SEM.E.2.ANA)^2)/((SEM.E.1.ANA^2)/(df.E.1.ANA)+(SEM.E.2.ANA^2)/(df.E.2.ANA))
p.E_1.ANA_2.ANA <- pt(q=t.stat.E_1.ANA_2.ANA,df=df.E_1.ANA_2.ANA)


Compairison <- c("1.MA400-1.MA425","1.MA400-1.ANA","1.MA425-1.ANA",
                 "2.MA400-2.MA425","2.MA400-2.ANA","2.MA425-2.ANA",
                 "1.MA400-2.MA400","1.MA400-2.MA425","1.MA400-2.ANA",
                 "1.MA425-2.MA400","1.MA425-2.MA425","1.MA425-2.ANA",
                 "1.ANA-2.MA400","1.ANA-2.MA425","1.ANA-2.ANA")
p.value.E <- c(p.E_1.MA400_1.MA425,p.E_1.MA400_1.ANA,p.E_1.MA425_1.ANA,
             p.E_2.MA400_2.MA425,p.E_2.MA400_2.ANA,p.E_2.MA425_2.ANA,
             p.E_1.MA400_2.MA400,p.E_1.MA400_2.MA425,p.E_1.MA400_2.ANA,
             p.E_1.MA425_2.MA400,p.E_1.MA425_2.MA425,p.E_1.MA425_2.ANA,
             p.E_1.ANA_2.MA400,p.E_1.ANA_2.MA425,p.E_1.ANA_2.ANA)
rmass.t.tests <- as.data.frame(cbind(Compairison,p.value.E))

write.csv(rmass.t.tests, "rmass t tests.csv")
# So, none of those end up significant.

#### VFA Production ####
Data.VFA <- read.csv("Data For R/DATA VFA.csv")
Data.VFA.SD <- read.csv("Data For R/DATA VFA SD.csv")
Data.VFA.EX2.OLD <- read.csv("Data For R/EX2 Old VFA Data/DATA VFA EX2 OLD.csv")
Data.VFA.EX2.OLD.SD <- read.csv("Data For R/EX2 Old VFA Data/DATA VFA EX2 OLD SD.csv")

# Create graphs of VFA by condition
par(mfrow=c(2,3),mar = c(4.1, 4.1, 2.1, 1.1))
# Top row is experiment 1
plot(x=Data.VFA$Day[-1],y=Data.VFA$EX1.VFA.MA1.AVE[-1],
     col="red",
     type="b",lwd=2,lty=1,pch=1,
     main="A: Sludge MA400 tVFAs",xlab="Experiment Day",ylab="tVFAs (mg as acetate/L)",
     ylim=c(0,600),xlim=c(0,11))
errbar(x=Data.VFA$Day[-1],y=Data.VFA$EX1.VFA.MA1.AVE[-1],
       yplus=Data.VFA$EX1.VFA.MA1.AVE[-1]+Data.VFA.SD$EX1.VFA.MA1.SD[-1],
       yminus=Data.VFA$EX1.VFA.MA1.AVE[-1]-Data.VFA.SD$EX1.VFA.MA1.SD[-1],
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="red")

plot(x=Data.VFA$Day[-1],y=Data.VFA$EX1.VFA.MA2.AVE[-1],
     col="dodgerblue",
     type="b",lwd=2,lty=1,pch=1,
     main="B: Sludge MA425 tVFAs",xlab="Experiment Day",ylab="tVFAs (mg as acetate/L)",
     ylim=c(0,600),xlim=c(0,11))
errbar(x=Data.VFA$Day[-1],y=Data.VFA$EX1.VFA.MA2.AVE[-1],
       yplus=Data.VFA$EX1.VFA.MA2.AVE[-1]+Data.VFA.SD$EX1.VFA.MA2.SD[-1],
       yminus=Data.VFA$EX1.VFA.MA2.AVE[-1]-Data.VFA.SD$EX1.VFA.MA2.SD[-1],
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="dodgerblue")

plot(x=Data.VFA$Day[-1],y=Data.VFA$EX1.VFA.ANA.AVE[-1],
     col="gold",
     type="b",lwd=2,lty=1,pch=1,
     main="C: Sludge ANA tVFAs",xlab="Experiment Day",ylab="tVFAs (mg as acetate/L)",
     ylim=c(0,600),xlim=c(0,11))
errbar(x=Data.VFA$Day[-1],y=Data.VFA$EX1.VFA.ANA.AVE[-1],
       yplus=Data.VFA$EX1.VFA.ANA.AVE[-1]+Data.VFA.SD$EX1.VFA.ANA.SD[-1],
       yminus=Data.VFA$EX1.VFA.ANA.AVE[-1]-Data.VFA.SD$EX1.VFA.ANA.SD[-1],
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="gold")

# And the bottom row is experiment 2

plot(x=Data.VFA$Day[-7],y=Data.VFA$EX2.VFA.MA1.AVE[-7],
     col="red",
     type="b",lwd=2,lty=1,pch=1,
     main="D: Rumen MA400 tVFAs",xlab="Experiment Day",ylab="tVFAs (mg as acetate/L)",
     ylim=c(0,10000),xlim=c(0,11))
errbar(x=Data.VFA$Day[-7],y=Data.VFA$EX2.VFA.MA1.AVE[-7],
       yplus=Data.VFA$EX2.VFA.MA1.AVE[-7]+Data.VFA.SD$EX2.VFA.MA1.SD[-7],
       yminus=Data.VFA$EX2.VFA.MA1.AVE[-7]-Data.VFA.SD$EX2.VFA.MA1.SD[-7],
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="red")

plot(x=Data.VFA$Day[-7],y=Data.VFA$EX2.VFA.MA2.AVE[-7],
     col="dodgerblue",
     type="b",lwd=2,lty=1,pch=1,
     main="E: Rumen MA425 tVFAs",xlab="Experiment Day",ylab="tVFAs (mg as acetate/L)",
     ylim=c(0,10000),xlim=c(0,11))
errbar(x=Data.VFA$Day[-7],y=Data.VFA$EX2.VFA.MA2.AVE[-7],
       yplus=Data.VFA$EX2.VFA.MA2.AVE[-7]+Data.VFA.SD$EX2.VFA.MA2.SD[-7],
       yminus=Data.VFA$EX2.VFA.MA2.AVE[-7]-Data.VFA.SD$EX2.VFA.MA2.SD[-7],
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="dodgerblue")

plot(x=Data.VFA$Day[-7],y=Data.VFA$EX2.VFA.ANA.AVE[-7],
     col="gold",
     type="b",lwd=2,lty=1,pch=1,
     main="F: Rumen ANA tVFAs",xlab="Experiment Day",ylab="tVFAs (mg as acetate/L)",
     ylim=c(0,10000),xlim=c(0,11))
errbar(x=Data.VFA$Day[-7],y=Data.VFA$EX2.VFA.ANA.AVE[-7],
       yplus=Data.VFA$EX2.VFA.ANA.AVE[-7]+Data.VFA.SD$EX2.VFA.ANA.SD[-7],
       yminus=Data.VFA$EX2.VFA.ANA.AVE[-7]-Data.VFA.SD$EX2.VFA.ANA.SD[-7],
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="gold")



# Try using the old rumen VFA data

# Create graphs of VFA by condition
par(mfrow=c(2,3),mar = c(4.1, 4.1, 2.1, 1.1))
# Top row is experiment 1
plot(x=Data.VFA$Day[-1],y=Data.VFA$EX1.VFA.MA1.AVE[-1],
     col="red",
     type="b",lwd=2,lty=1,pch=1,
     main="A: Sludge MA400 tVFAs",xlab="Experiment Day",ylab="tVFAs (mg as acetate/L)",
     ylim=c(0,600),xlim=c(0,11))
errbar(x=Data.VFA$Day[-1],y=Data.VFA$EX1.VFA.MA1.AVE[-1],
       yplus=Data.VFA$EX1.VFA.MA1.AVE[-1]+Data.VFA.SD$EX1.VFA.MA1.SD[-1],
       yminus=Data.VFA$EX1.VFA.MA1.AVE[-1]-Data.VFA.SD$EX1.VFA.MA1.SD[-1],
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="red")

plot(x=Data.VFA$Day[-1],y=Data.VFA$EX1.VFA.MA2.AVE[-1],
     col="dodgerblue",
     type="b",lwd=2,lty=1,pch=1,
     main="B: Sludge MA425 tVFAs",xlab="Experiment Day",ylab="tVFAs (mg as acetate/L)",
     ylim=c(0,600),xlim=c(0,11))
errbar(x=Data.VFA$Day[-1],y=Data.VFA$EX1.VFA.MA2.AVE[-1],
       yplus=Data.VFA$EX1.VFA.MA2.AVE[-1]+Data.VFA.SD$EX1.VFA.MA2.SD[-1],
       yminus=Data.VFA$EX1.VFA.MA2.AVE[-1]-Data.VFA.SD$EX1.VFA.MA2.SD[-1],
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="dodgerblue")

plot(x=Data.VFA$Day[-1],y=Data.VFA$EX1.VFA.ANA.AVE[-1],
     col="gold",
     type="b",lwd=2,lty=1,pch=1,
     main="C: Sludge ANA tVFAs",xlab="Experiment Day",ylab="tVFAs (mg as acetate/L)",
     ylim=c(0,600),xlim=c(0,11))
errbar(x=Data.VFA$Day[-1],y=Data.VFA$EX1.VFA.ANA.AVE[-1],
       yplus=Data.VFA$EX1.VFA.ANA.AVE[-1]+Data.VFA.SD$EX1.VFA.ANA.SD[-1],
       yminus=Data.VFA$EX1.VFA.ANA.AVE[-1]-Data.VFA.SD$EX1.VFA.ANA.SD[-1],
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="gold")

# And the bottom row is experiment 2

plot(x=Data.VFA.EX2.OLD$Day,y=Data.VFA.EX2.OLD$EX2.VFA.MA1.AVE,
     col="red",
     type="b",lwd=2,lty=1,pch=1,
     main="D: Rumen MA400 tVFAs",xlab="Experiment Day",ylab="tVFAs (mg as acetate/L)",
     ylim=c(0,8000),xlim=c(0,11))
errbar(x=Data.VFA.EX2.OLD$Day,y=Data.VFA.EX2.OLD$EX2.VFA.MA1.AVE,
       yplus=Data.VFA.EX2.OLD$EX2.VFA.MA1.AVE+Data.VFA.EX2.OLD.SD$EX2.VFA.MA1.SD,
       yminus=Data.VFA.EX2.OLD$EX2.VFA.MA1.AVE-Data.VFA.EX2.OLD.SD$EX2.VFA.MA1.SD,
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="red")

plot(x=Data.VFA.EX2.OLD$Day,y=Data.VFA.EX2.OLD$EX2.VFA.MA2.AVE,
     col="dodgerblue",
     type="b",lwd=2,lty=1,pch=1,
     main="E: Rumen MA425 tVFAs",xlab="Experiment Day",ylab="tVFAs (mg as acetate/L)",
     ylim=c(0,8000),xlim=c(0,11))
errbar(x=Data.VFA.EX2.OLD$Day,y=Data.VFA.EX2.OLD$EX2.VFA.MA2.AVE,
       yplus=Data.VFA.EX2.OLD$EX2.VFA.MA2.AVE+Data.VFA.EX2.OLD.SD$EX2.VFA.MA2.SD,
       yminus=Data.VFA.EX2.OLD$EX2.VFA.MA2.AVE-Data.VFA.EX2.OLD.SD$EX2.VFA.MA2.SD,
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="dodgerblue")

plot(x=Data.VFA.EX2.OLD$Day,y=Data.VFA.EX2.OLD$EX2.VFA.ANA.AVE,
     col="gold",
     type="b",lwd=2,lty=1,pch=1,
     main="F: Rumen ANA tVFAs",xlab="Experiment Day",ylab="tVFAs (mg as acetate/L)",
     ylim=c(0,8000),xlim=c(0,11))
errbar(x=Data.VFA.EX2.OLD$Day,y=Data.VFA.EX2.OLD$EX2.VFA.ANA.AVE,
       yplus=Data.VFA.EX2.OLD$EX2.VFA.ANA.AVE+Data.VFA.EX2.OLD.SD$EX2.VFA.ANA.SD,
       yminus=Data.VFA.EX2.OLD$EX2.VFA.ANA.AVE-Data.VFA.EX2.OLD.SD$EX2.VFA.ANA.SD,
       add=T,pch=NA,cap=0.05,lwd=2,lty=1,
       errbar.col="gold")





# Now a nice bar graph!


Data.VFA.Detailed <- read.csv("Data For R/DATA VFA FULL.csv")

VFA.EX1.PC <- as.table(cbind(Data.VFA.Detailed$EX1.PC,Data.VFA.Detailed$EX1.PC.1))
VFA.EX1.MA400 <- as.table(cbind(Data.VFA.Detailed$EX1.MA400.1,
                       Data.VFA.Detailed$EX1.MA400.2,Data.VFA.Detailed$EX1.MA400.3,
                       Data.VFA.Detailed$EX1.MA400.4,Data.VFA.Detailed$EX1.MA400.5,
                       Data.VFA.Detailed$EX1.MA400.6))
VFA.EX1.MA425 <- as.table(cbind(Data.VFA.Detailed$EX1.MA425.1,
                       Data.VFA.Detailed$EX1.MA425.2,Data.VFA.Detailed$EX1.MA425.3,
                       Data.VFA.Detailed$EX1.MA425.4,Data.VFA.Detailed$EX1.MA425.5,
                       Data.VFA.Detailed$EX1.MA425.6))
VFA.EX1.ANA <- as.table(cbind(Data.VFA.Detailed$EX1.ANA.1,
                     Data.VFA.Detailed$EX1.ANA.2,Data.VFA.Detailed$EX1.ANA.3,
                     Data.VFA.Detailed$EX1.ANA.4,Data.VFA.Detailed$EX1.ANA.5,
                     Data.VFA.Detailed$EX1.ANA.6))
VFA.EX1.NC <- as.table(cbind(Data.VFA.Detailed$EX1.NC,Data.VFA.Detailed$EX1.NC.1))

VFA.EX2.MA400 <- as.table(cbind(Data.VFA.Detailed$EX2.MA400,Data.VFA.Detailed$EX2.MA400.1,
                       Data.VFA.Detailed$EX2.MA400.2,Data.VFA.Detailed$EX2.MA400.3,
                       Data.VFA.Detailed$EX2.MA400.4,Data.VFA.Detailed$EX2.MA400.5))
VFA.EX2.MA425 <- as.table(cbind(Data.VFA.Detailed$EX2.MA425,Data.VFA.Detailed$EX2.MA425.1,
                       Data.VFA.Detailed$EX2.MA425.2,Data.VFA.Detailed$EX2.MA425.3,
                       Data.VFA.Detailed$EX2.MA425.4,Data.VFA.Detailed$EX2.MA425.5))
VFA.EX2.ANA <- as.table(cbind(Data.VFA.Detailed$EX2.ANA,Data.VFA.Detailed$EX2.ANA.1,
                     Data.VFA.Detailed$EX2.ANA.2,Data.VFA.Detailed$EX2.ANA.3,
                     Data.VFA.Detailed$EX2.ANA.4,Data.VFA.Detailed$EX2.ANA.5))
VFA.EX2.NC <- as.table(cbind(Data.VFA.Detailed$EX2.NC,Data.VFA.Detailed$EX2.NC.1))



Data.VFA.EX2.OLD.Detailed <- read.csv("Data For R/EX2 Old VFA Data/DATA VFA EX2 OLD FULL.csv")

VFA.EX2.OLD.MA400 <- as.table(cbind(Data.VFA.EX2.OLD.Detailed$EX2.MA400,Data.VFA.EX2.OLD.Detailed$EX2.MA400.1,
                                    Data.VFA.EX2.OLD.Detailed$EX2.MA400.2,Data.VFA.EX2.OLD.Detailed$EX2.MA400.3,
                                    Data.VFA.EX2.OLD.Detailed$EX2.MA400.4,Data.VFA.EX2.OLD.Detailed$EX2.MA400.5,
                                    Data.VFA.EX2.OLD.Detailed$EX2.MA400.6))
VFA.EX2.OLD.MA425 <- as.table(cbind(Data.VFA.EX2.OLD.Detailed$EX2.MA425,Data.VFA.EX2.OLD.Detailed$EX2.MA425.1,
                                    Data.VFA.EX2.OLD.Detailed$EX2.MA425.2,Data.VFA.EX2.OLD.Detailed$EX2.MA425.3,
                                    Data.VFA.EX2.OLD.Detailed$EX2.MA425.4,Data.VFA.EX2.OLD.Detailed$EX2.MA425.5,
                                    Data.VFA.EX2.OLD.Detailed$EX2.MA425.6))
VFA.EX2.OLD.ANA <- as.table(cbind(Data.VFA.EX2.OLD.Detailed$EX2.ANA,Data.VFA.EX2.OLD.Detailed$EX2.ANA.1,
                                  Data.VFA.EX2.OLD.Detailed$EX2.ANA.2,Data.VFA.EX2.OLD.Detailed$EX2.ANA.3,
                                  Data.VFA.EX2.OLD.Detailed$EX2.ANA.4,Data.VFA.EX2.OLD.Detailed$EX2.ANA.5,
                                  Data.VFA.EX2.OLD.Detailed$EX2.ANA.6))
VFA.EX2.OLD.NC <- as.table(cbind(Data.VFA.EX2.OLD.Detailed$EX2.NC,Data.VFA.EX2.OLD.Detailed$EX2.NC.1))




Sample.Days <- c("0","1","2","4","6","8","10")
Sample.Days.Control <- c("0","0")
VFA.names <- c("Acetate","Propionate","Isobutyarate","Butyrate","Isovalerate","Valerate")


VFA.layout <- matrix(c(1, 2, 3,
                       4, 5, 6,
                       7, 7, 7),
                     nrow = 3,
                     ncol = 3,
                     byrow = TRUE
                     )

layout(mat=VFA.layout,heights=c(2,2,1))
par(mar = c(4.1, 4.1, 2.1, 1.1))
barplot(VFA.EX1.MA400,
        main = "A: Sludge MA400 VFA Composition",
        xlab = "Experiment Day",
        ylab = "VFAs (mg as acetate/L)",
        axes = TRUE,
        names.arg = Sample.Days[-1],
        col=c("red","orange","gold","green","blue","purple")
)
barplot(VFA.EX1.MA425,
        main = "B: Sludge MA425 VFA Composition",
        xlab = "Experiment Day",
        ylab = "VFAs (mg as acetate/L)",
        axes = TRUE,
        names.arg = Sample.Days[-1],
        col=c("red","orange","gold","green","blue","purple")
)
barplot(VFA.EX1.ANA,
        main = "C: Sludge ANA VFA Composition",
        xlab = "Experiment Day",
        ylab = "VFAs (mg as acetate/L)",
        axes = TRUE,
        names.arg = Sample.Days[-1],
        col=c("red","orange","gold","green","blue","purple")
)
barplot(VFA.EX2.MA400,
        main = "E: Rumen MA400 VFA Composition",
        xlab = "Experiment Day",
        ylab = "VFAs (mg as acetate/L)",
        axes = TRUE,
        names.arg = Sample.Days[-7],
        col=c("red","orange","gold","green","blue","purple")
)
barplot(VFA.EX2.MA425,
        main = "D: Rumen MA425 VFA Composition",
        xlab = "Experiment Day",
        ylab = "VFAs (mg as acetate/L)",
        axes = TRUE,
        names.arg = Sample.Days[-7],
        col=c("red","orange","gold","green","blue","purple")
)
barplot(VFA.EX2.ANA,
        main = "E: Rumen ANA VFA Composition",
        xlab = "Experiment Day",
        ylab = "VFAs (mg as acetate/L)",
        axes = TRUE,
        names.arg = Sample.Days[-7],
        col=c("red","orange","gold","green","blue","purple")
)
plot(x=c(1,2),y=c(1,1),
     type="n",
     ann=FALSE,
     axes=FALSE,
     xpd=TRUE)
legend(x="center",
       legend=VFA.names,
       fill=c("red","orange","gold","green","blue","purple"),
       title="VFAs",
       title.font=2,ncol=3,bty="n",xpd=TRUE)




# And with old VFA data for rumen

layout(mat=VFA.layout,heights=c(2,2,1))
par(mar = c(4.1, 4.1, 2.1, 1.1))
barplot(VFA.EX1.MA400,
        main = "A: Sludge MA400 VFA Composition",
        xlab = "Experiment Day",
        ylab = "VFAs (mg as acetate/L)",
        axes = TRUE,
        names.arg = Sample.Days[-1],
        col=c("red","orange","gold","green","blue","purple")
)
barplot(VFA.EX1.MA425,
        main = "B: Sludge MA425 VFA Composition",
        xlab = "Experiment Day",
        ylab = "VFAs (mg as acetate/L)",
        axes = TRUE,
        names.arg = Sample.Days[-1],
        col=c("red","orange","gold","green","blue","purple")
)
barplot(VFA.EX1.ANA,
        main = "C: Sludge ANA VFA Composition",
        xlab = "Experiment Day",
        ylab = "VFAs (mg as acetate/L)",
        axes = TRUE,
        names.arg = Sample.Days[-1],
        col=c("red","orange","gold","green","blue","purple")
)
barplot(VFA.EX2.OLD.MA400,
        main = "E: Rumen MA400 VFA Composition",
        xlab = "Experiment Day",
        ylab = "VFAs (mg as acetate/L)",
        axes = TRUE,
        names.arg = Sample.Days,
        col=c("red","orange","gold","green","blue","purple")
)
barplot(VFA.EX2.OLD.MA425,
        main = "D: Rumen MA425 VFA Composition",
        xlab = "Experiment Day",
        ylab = "VFAs (mg as acetate/L)",
        axes = TRUE,
        names.arg = Sample.Days,
        col=c("red","orange","gold","green","blue","purple")
)
barplot(VFA.EX2.OLD.ANA,
        main = "E: Rumen ANA VFA Composition",
        xlab = "Experiment Day",
        ylab = "VFAs (mg as acetate/L)",
        axes = TRUE,
        names.arg = Sample.Days,
        col=c("red","orange","gold","green","blue","purple")
)
plot(x=c(1,2),y=c(1,1),
     type="n",
     ann=FALSE,
     axes=FALSE,
     xpd=TRUE)
legend(x="center",
       legend=VFA.names,
       fill=c("red","orange","gold","green","blue","purple"),
       title="VFAs",
       title.font=2,ncol=3,bty="n",xpd=TRUE)




#### PROBE DATA (ORP & pH) ####

# Experiment 1
Probe.EX1.MA400.raw <- read.csv("Experiment 1 (Sludge)/Experiment 1 Raw Data for R/Experiment 1 System 2.csv")
Probe.EX1.MA400 <- Probe.EX1.MA400.raw[,-9] # Remove the messages column
Probe.EX1.MA400[Probe.EX1.MA400==0] <- NA # Change all 0s to NAs
Probe.EX1.MA400 <- na.omit(Probe.EX1.MA400) # Remove the rows messages were in
Probe.EX1.MA400$Timestamp <- openxlsx::convertToDateTime(Probe.EX1.MA400$Timestamp, origin = "1899-12-30")

pH.EX1.MA400 <-data.frame(Probe.EX1.MA400$Timestamp,rowMeans(cbind(Probe.EX1.MA400$pH4,Probe.EX1.MA400$pH6)))
colnames(pH.EX1.MA400) <- c("Timestamp","pH")
ORP.EX1.MA400 <-data.frame(Probe.EX1.MA400$Timestamp,rowMeans(cbind(Probe.EX1.MA400$ORP4,Probe.EX1.MA400$ORP6)))
colnames(ORP.EX1.MA400) <- c("Timestamp","ORP")

Probe.EX1.MA425.raw <- read.csv("Experiment 1 (Sludge)/Experiment 1 Raw Data for R/Experiment 1 System 3.csv")
Probe.EX1.MA425 <- Probe.EX1.MA425.raw[,-9] # Remove the messages column
Probe.EX1.MA425[Probe.EX1.MA425==0] <- NA # Change all 0s to NAs
Probe.EX1.MA425 <- na.omit(Probe.EX1.MA425) # Remove the rows messages were in
Probe.EX1.MA425$Timestamp <- openxlsx::convertToDateTime(Probe.EX1.MA425$Timestamp, origin = "1899-12-30")


pH.EX1.MA425 <-data.frame(Probe.EX1.MA425$Timestamp,rowMeans(cbind(Probe.EX1.MA425$pH7,Probe.EX1.MA425$pH8,Probe.EX1.MA425$pH9)))
colnames(pH.EX1.MA425) <- c("Timestamp","pH")

ORP.EX1.MA425 <-data.frame(Probe.EX1.MA425$Timestamp,rowMeans(cbind(Probe.EX1.MA425$ORP7,Probe.EX1.MA425$ORP8,Probe.EX1.MA425$ORP9)))
colnames(ORP.EX1.MA425) <- c("Timestamp","ORP")


Probe.EX1.ANA.raw <- read.csv("Experiment 1 (Sludge)/Experiment 1 Raw Data for R/Experiment 1 System 4.csv")
Probe.EX1.ANA <- Probe.EX1.ANA.raw[,-9] # Remove the messages column
Probe.EX1.ANA[Probe.EX1.ANA==0] <- NA # Change all 0s to NAs
Probe.EX1.ANA <- na.omit(Probe.EX1.ANA) # Remove the rows messages were in
Probe.EX1.ANA$Timestamp <- openxlsx::convertToDateTime(Probe.EX1.ANA$Timestamp, origin = "1899-12-30")

pH.EX1.ANA <-data.frame(Probe.EX1.ANA$Timestamp,rowMeans(cbind(Probe.EX1.ANA$pH10,Probe.EX1.ANA$pH11,Probe.EX1.ANA$pH12)))
colnames(pH.EX1.ANA) <- c("Timestamp","pH")

ORP.EX1.ANA <-data.frame(Probe.EX1.ANA$Timestamp,rowMeans(cbind(Probe.EX1.ANA$ORP10,Probe.EX1.ANA$ORP12)))
colnames(ORP.EX1.ANA) <- c("Timestamp","ORP")


# Experiment 2
Probe.EX2.MA400.raw <- read.csv("Experiment 2 (Rumen)/Experiment 2 Raw Data for R/Experiment 2 System 5.csv") ## Remember, System 5 was really System 1
Probe.EX2.MA400 <- Probe.EX2.MA400.raw[,-9] # Remove the messages column
Probe.EX2.MA400[Probe.EX2.MA400==0] <- NA # Change all 0s to NAs
Probe.EX2.MA400 <- na.omit(Probe.EX2.MA400) # Remove the rows messages were in
Probe.EX2.MA400$Timestamp <- openxlsx::convertToDateTime(Probe.EX2.MA400$Timestamp, origin = "1899-12-30")

pH.EX2.MA400 <-data.frame(Probe.EX2.MA400$Timestamp,rowMeans(cbind(Probe.EX2.MA400$pH1,Probe.EX2.MA400$pH2,Probe.EX2.MA400$pH3)))
colnames(pH.EX2.MA400) <- c("Timestamp","pH")
ORP.EX2.MA400 <-data.frame(Probe.EX2.MA400$Timestamp,rowMeans(cbind(Probe.EX2.MA400$ORP1,Probe.EX2.MA400$ORP2,Probe.EX2.MA400$ORP3)))
colnames(ORP.EX2.MA400) <- c("Timestamp","ORP")


Probe.EX2.MA425.raw <- read.csv("Experiment 2 (Rumen)/Experiment 2 Raw Data for R/Experiment 2 System 2.csv")
Probe.EX2.MA425 <- Probe.EX2.MA425.raw[,-9] # Remove the messages column
Probe.EX2.MA425[Probe.EX2.MA425==0] <- NA # Change all 0s to NAs
Probe.EX2.MA425 <- na.omit(Probe.EX2.MA425) # Remove the rows messages were in
Probe.EX2.MA425$Timestamp <- openxlsx::convertToDateTime(Probe.EX2.MA425$Timestamp, origin = "1899-12-30")

pH.EX2.MA425 <-data.frame(Probe.EX2.MA425$Timestamp,rowMeans(cbind(Probe.EX2.MA425$pH4,Probe.EX2.MA425$pH5,Probe.EX2.MA425$pH6)))
colnames(pH.EX2.MA425) <- c("Timestamp","pH")
ORP.EX2.MA425 <-data.frame(Probe.EX2.MA425$Timestamp,rowMeans(cbind(Probe.EX2.MA425$ORP4,Probe.EX2.MA425$ORP5,Probe.EX2.MA425$ORP6)))
colnames(ORP.EX2.MA425) <- c("Timestamp","ORP")


Probe.EX2.ANA.raw <- read.csv("Experiment 2 (Rumen)/Experiment 2 Raw Data for R/Experiment 2 System 3.csv")
Probe.EX2.ANA <- Probe.EX2.ANA.raw[,-9] # Remove the messages column
Probe.EX2.ANA[Probe.EX2.ANA==0] <- NA # Change all 0s to NAs
Probe.EX2.ANA <- na.omit(Probe.EX2.ANA) # Remove the rows messages were in
Probe.EX2.ANA$Timestamp <- openxlsx::convertToDateTime(Probe.EX2.ANA$Timestamp, origin = "1899-12-30")

pH.EX2.ANA <-data.frame(Probe.EX2.ANA$Timestamp,rowMeans(cbind(Probe.EX2.ANA$pH7,Probe.EX2.ANA$pH8,Probe.EX2.ANA$pH9)))
colnames(pH.EX2.ANA) <- c("Timestamp","pH")
ORP.EX2.ANA <-data.frame(Probe.EX2.ANA$Timestamp,rowMeans(cbind(Probe.EX2.ANA$ORP7,Probe.EX2.ANA$ORP8))) # R 9 had some kind of massive ORP spike. I removed it until I can figure out why
colnames(ORP.EX2.ANA) <- c("Timestamp","ORP")


Probe.EX2.NC.raw <- read.csv("Experiment 2 (Rumen)/Experiment 2 Raw Data for R/Experiment 2 System 4.csv")
Probe.EX2.NC <- Probe.EX2.NC.raw # Remove the messages column
Probe.EX2.NC[Probe.EX2.NC==0] <- NA # Change all 0s to NAs
Probe.EX2.NC <- na.omit(Probe.EX2.NC) # Remove the rows messages were in
Probe.EX2.NC$Timestamp <- openxlsx::convertToDateTime(Probe.EX2.NC$Timestamp, origin = "1899-12-30")

pH.EX2.NC <-data.frame(Probe.EX2.NC$Timestamp,rowMeans(cbind(Probe.EX2.NC$pH10,Probe.EX2.NC$pH11,Probe.EX2.NC$pH12)))
colnames(pH.EX2.NC) <- c("Timestamp","pH")
ORP.EX2.NC <-data.frame(Probe.EX2.NC$Timestamp,rowMeans(cbind(Probe.EX2.NC$ORP10,Probe.EX2.NC$ORP12)))
colnames(ORP.EX2.NC) <- c("Timestamp","ORP")



# First, pH graphs
par(mfrow = c(1, 2),mar = c(9.1, 4.1, 4.1, 2.1))

# Experiment 1 on the right
plot(x=pH.EX1.ANA$Timestamp,y=pH.EX1.ANA$pH,
     col="gold",lwd=2,lty=1,
     main="A: Sludge Reactors pH Over Time",xlab="Experiment Day",ylab="pH",
     type='l', ylim=c(6.5,7.5),xaxt="n")
lines(x=pH.EX1.MA400$Timestamp,y=pH.EX1.MA400$pH,
      col="red",lwd=2,lty=3,)
lines(x=pH.EX1.MA425$Timestamp,y=pH.EX1.MA425$pH,
      col="dodgerblue",lwd=2,lty=2)
axis(1, at = c(Gas.Production.EX1[40,1],Gas.Production.EX1[136,1],
               Gas.Production.EX1[232,1],Gas.Production.EX1[328,1],
               Gas.Production.EX1[424,1],Gas.Production.EX1[520,1],
               Gas.Production.EX1[616,1],Gas.Production.EX1[712,1],
               Gas.Production.EX1[808,1],Gas.Production.EX1[904,1]),
     labels = c("1","2", "3","4","5","6","7","8","9","10"))

# Experiment 2 on the left
plot(x=pH.EX2.ANA$Timestamp,y=pH.EX2.ANA$pH,
     col="gold",lwd=2,lty=1,
     main="B: Rumen Reactors pH Over Time",xlab="Experiment Day",ylab="pH",
     type='l', ylim=c(7,8),xaxt="n")
lines(x=pH.EX2.MA400$Timestamp,y=pH.EX2.MA400$pH,
      col="red",lwd=2,lty=3,)
lines(x=pH.EX2.MA425$Timestamp,y=pH.EX2.MA425$pH,
      col="dodgerblue",lwd=2,lty=2)
lines(x=pH.EX2.NC$Timestamp,y=pH.EX2.NC$pH,
      col="green",lwd=2,lty=4)
axis(1, at = c(Gas.Production.EX2[28,1],Gas.Production.EX2[124,1],
               Gas.Production.EX2[220,1],Gas.Production.EX2[316,1],
               Gas.Production.EX2[412,1],Gas.Production.EX2[508,1],
               Gas.Production.EX2[604,1],Gas.Production.EX2[700,1],
               Gas.Production.EX2[796,1],Gas.Production.EX2[892,1]),
     labels = c("1","2", "3","4","5","6","7","8","9","10"))

# Back to the original graphics device
par(mfrow = c(1, 1))
legend(x="bottom",inset=c(0,-0.5),
       legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic","Negative Control"),
       lty=c(3,2,1,4),col=c("red","dodgerblue","gold","green"),
       title="Reactor Conditions",
       title.font=2,lwd=2,ncol=2,xpd=TRUE,bty = "n")

# Second, ORP graphs
par(mfrow = c(1, 2),mar = c(9.1, 4.1, 4.1, 2.1))

# Experiment 1 on the right
plot(x=ORP.EX1.ANA$Timestamp,y=ORP.EX1.ANA$ORP,
     col="gold",lwd=2,lty=1,
     main="A: Sludge Reactors ORP Over Time",xlab="Experiment Day",ylab="ORP",
     type='l', ylim=c(-600,-200),xaxt="n")
lines(x=ORP.EX1.MA425$Timestamp,y=ORP.EX1.MA425$ORP,
      col="dodgerblue",lwd=2,lty=2)
lines(x=ORP.EX1.MA400$Timestamp,y=ORP.EX1.MA400$ORP,
      col="red",lwd=2,lty=3,)
axis(1, at = c(Gas.Production.EX1[40,1],Gas.Production.EX1[136,1],
               Gas.Production.EX1[232,1],Gas.Production.EX1[328,1],
               Gas.Production.EX1[424,1],Gas.Production.EX1[520,1],
               Gas.Production.EX1[616,1],Gas.Production.EX1[712,1],
               Gas.Production.EX1[808,1],Gas.Production.EX1[904,1]),
     labels = c("1","2", "3","4","5","6","7","8","9","10"))

# Experiment 2 on the left
plot(x=ORP.EX2.ANA$Timestamp,y=ORP.EX2.ANA$ORP,
     col="gold",lwd=2,lty=1,
     main="B: Rumen Reactors ORP Over Time",xlab="Experiment Day",ylab="ORP",
     type='l', ylim=c(-600,-200),xaxt="n")
lines(x=ORP.EX2.MA425$Timestamp,y=ORP.EX2.MA425$ORP,
      col="dodgerblue",lwd=2,lty=2)
lines(x=ORP.EX2.MA400$Timestamp,y=ORP.EX2.MA400$ORP,
      col="red",lwd=2,lty=3,)
lines(x=ORP.EX2.NC$Timestamp,y=ORP.EX2.NC$ORP,
      col="green",lwd=2,lty=4)
axis(1, at = c(Gas.Production.EX2[28,1],Gas.Production.EX2[124,1],
               Gas.Production.EX2[220,1],Gas.Production.EX2[316,1],
               Gas.Production.EX2[412,1],Gas.Production.EX2[508,1],
               Gas.Production.EX2[604,1],Gas.Production.EX2[700,1],
               Gas.Production.EX2[796,1],Gas.Production.EX2[892,1]),
     labels = c("1","2", "3","4","5","6","7","8","9","10"))

# Back to the original graphics device
par(mfrow = c(1, 1))
legend(x="bottom",inset=c(0,-0.5),
       legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic","Negative Control"),
       lty=c(3,2,1,4),col=c("red","dodgerblue","gold","green"),
       title="Reactor Conditions",
       title.font=2,lwd=2,ncol=2,xpd=TRUE,bty = "n")


#### O2 Dosing Rate ####

Pump1 <- data.frame(cbind(c(6,9,12),c(0.153591,0.26086,0.339352)))
colnames(Pump1) <- c("rpm","Q")
# Q is in mL/s NOT AT STANDARD CONDITIONS! Stays open for 10 seconds
R <- 0.082057366080960*1000 # in mL*atm/K*mol
P_lab <- 0.913890976 # atm
T_lab <- 298.15 # K
P_N <- 1 # atm
T_N <- 273.15 # K
Pump1$Q <- (Pump1$Q*P_lab)/(R*T_lab)*(R*T_N)/(P_N)

Pump1_V <- Pump1$Q*10
Pump1 <- data.frame(cbind(Pump1,Pump1_V))
colnames(Pump1) <- c("rpm","Q","V")
# V is in NmL for each trigger at each rpm

### Experiment 1 ###
Probe.EX1.MA400.Messages <- Probe.EX1.MA400.raw[,-(3:8)]
Probe.EX1.MA400.Messages$Timestamp <- openxlsx::convertToDateTime(Probe.EX1.MA400.Messages$Timestamp, origin = "1899-12-30")
EX1.MA400.ORP1 <- subset(Probe.EX1.MA400.Messages,Probe.EX1.MA400.Messages$message=="ORP1 valve triggered")
EX1.MA400.ORP2 <- subset(Probe.EX1.MA400.Messages,Probe.EX1.MA400.Messages$message=="ORP2 valve triggered")
EX1.MA400.ORP3 <- subset(Probe.EX1.MA400.Messages,Probe.EX1.MA400.Messages$message=="ORP3 valve triggered")

Probe.EX1.MA425.Messages <- Probe.EX1.MA425.raw[,-(3:8)]
Probe.EX1.MA425.Messages$Timestamp <- openxlsx::convertToDateTime(Probe.EX1.MA425.Messages$Timestamp, origin = "1899-12-30")
EX1.MA425.ORP1 <- subset(Probe.EX1.MA425.Messages,Probe.EX1.MA425.Messages$message=="ORP1 valve triggered")
EX1.MA425.ORP2 <- subset(Probe.EX1.MA425.Messages,Probe.EX1.MA425.Messages$message=="ORP2 valve triggered")
EX1.MA425.ORP3 <- subset(Probe.EX1.MA425.Messages,Probe.EX1.MA425.Messages$message=="ORP3 valve triggered")

### EX1 MA400 ###
# 7/14/2026 12:45 O2 rpm increased from 6 to 12
# 7/15/2026 14:40 System 2 O2 wasn't working before this time!
# 7/15/2026 14:50 O2 rpm decreased from 12 to 9
# 7/21/2026 20:15 O2 pump turned off
# 7/21/2026 20:42 O2 pump turned back on
EX1.MA400.ORP1 <- subset(EX1.MA400.ORP1,EX1.MA400.ORP1$Timestamp>"2026-07-15 14:40:00")
EX1.MA400.ORP1.12rpm <- subset(EX1.MA400.ORP1,EX1.MA400.ORP1$Timestamp<"2026-07-15 14:50:00")
EX1.MA400.ORP1.9rpm <- subset(EX1.MA400.ORP1,EX1.MA400.ORP1$Timestamp>"2026-07-15 14:50:00")
EX1.MA400.ORP1.9rpm <- na.omit(rbind(subset(EX1.MA400.ORP1.9rpm,EX1.MA400.ORP1$Timestamp<"2026-07-21 20:15:00"),subset(EX1.MA400.ORP1.9rpm,EX1.MA400.ORP1$Timestamp>"2026-07-21 20:42:00")))

EX1.MA400.ORP2 <- subset(EX1.MA400.ORP2,EX1.MA400.ORP2$Timestamp>"2026-07-15 14:40:00")
EX1.MA400.ORP2.12rpm <- subset(EX1.MA400.ORP2,EX1.MA400.ORP2$Timestamp<"2026-07-15 14:50:00")
EX1.MA400.ORP2.9rpm <- subset(EX1.MA400.ORP2,EX1.MA400.ORP2$Timestamp>"2026-07-15 14:50:00")
EX1.MA400.ORP2.9rpm <- na.omit(rbind(subset(EX1.MA400.ORP2.9rpm,EX1.MA400.ORP2$Timestamp<"2026-07-21 20:15:00"),subset(EX1.MA400.ORP2.9rpm,EX1.MA400.ORP2$Timestamp>"2026-07-21 20:42:00")))

EX1.MA400.ORP3 <- subset(EX1.MA400.ORP3,EX1.MA400.ORP3$Timestamp>"2026-07-15 14:40:00")
EX1.MA400.ORP3.12rpm <- subset(EX1.MA400.ORP3,EX1.MA400.ORP3$Timestamp<"2026-07-15 14:50:00")
EX1.MA400.ORP3.9rpm <- subset(EX1.MA400.ORP3,EX1.MA400.ORP3$Timestamp>"2026-07-15 14:50:00")
EX1.MA400.ORP3.9rpm <- na.omit(rbind(subset(EX1.MA400.ORP3.9rpm,EX1.MA400.ORP3$Timestamp<"2026-07-21 20:15:00"),subset(EX1.MA400.ORP3.9rpm,EX1.MA400.ORP3$Timestamp>"2026-07-21 20:42:00")))

# ORP1 turn message into volume
for (i in 1:nrow(EX1.MA400.ORP1.12rpm)) {
  EX1.MA400.ORP1.12rpm$message[i] <- as.numeric(i*Pump1$V[3])
}
for (i in 1:nrow(EX1.MA400.ORP1.9rpm)) {
  EX1.MA400.ORP1.9rpm$message[i] <- as.numeric(i*Pump1$V[2] + as.numeric(EX1.MA400.ORP1.12rpm$message[nrow(EX1.MA400.ORP1.12rpm)]))
}
# ORP2 turn message into volume
for (i in 1:nrow(EX1.MA400.ORP2.12rpm)) {
  EX1.MA400.ORP2.12rpm$message[i] <- as.numeric(i*Pump1$V[3])
}
for (i in 1:nrow(EX1.MA400.ORP2.9rpm)) {
  EX1.MA400.ORP2.9rpm$message[i] <- as.numeric(i*Pump1$V[2] + as.numeric(EX1.MA400.ORP2.12rpm$message[nrow(EX1.MA400.ORP2.12rpm)]))
}
# ORP3 turn message into volume
for (i in 1:nrow(EX1.MA400.ORP3.12rpm)) {
  EX1.MA400.ORP3.12rpm$message[i] <- as.numeric(i*Pump1$V[3])
}
for (i in 1:nrow(EX1.MA400.ORP3.9rpm)) {
  EX1.MA400.ORP3.9rpm$message[i] <- as.numeric(i*Pump1$V[2] + as.numeric(EX1.MA400.ORP3.12rpm$message[nrow(EX1.MA400.ORP3.12rpm)]))
}
EX1.MA400.ORP1 <- as.data.frame(rbind(EX1.MA400.ORP1.12rpm,EX1.MA400.ORP1.9rpm))
EX1.MA400.ORP2 <- as.data.frame(rbind(EX1.MA400.ORP2.12rpm,EX1.MA400.ORP2.9rpm))
EX1.MA400.ORP3 <- as.data.frame(rbind(EX1.MA400.ORP3.12rpm,EX1.MA400.ORP3.9rpm))



### EX1 MA425 ###
# 7/14/2026 12:45 O2 rpm increased from 6 to 12
# 7/15/2026 14:50 O2 rpm decreased from 12 to 9
# 7/21/2026 20:15 O2 pump turned off
# 7/21/2026 20:42 O2 pump turned back on
EX1.MA425.ORP1.6rpm <- subset(EX1.MA425.ORP1,EX1.MA425.ORP1$Timestamp<"2026-07-15 14:40:00")
EX1.MA425.ORP1.12rpm <- subset(EX1.MA425.ORP1,EX1.MA425.ORP1$Timestamp>"2026-07-15 14:40:00")
EX1.MA425.ORP1.12rpm <- subset(EX1.MA425.ORP1.12rpm,EX1.MA425.ORP1.12rpm$Timestamp<"2026-07-15 14:50:00")
EX1.MA425.ORP1.9rpm <- subset(EX1.MA425.ORP1,EX1.MA425.ORP1$Timestamp>"2026-07-15 14:50:00")
EX1.MA425.ORP1.9rpm <- na.omit(rbind(subset(EX1.MA425.ORP1.9rpm,EX1.MA425.ORP1$Timestamp<"2026-07-21 20:15:00"),subset(EX1.MA425.ORP1.9rpm,EX1.MA425.ORP1$Timestamp>"2026-07-21 20:42:00")))

EX1.MA425.ORP2.6rpm <- subset(EX1.MA425.ORP2,EX1.MA425.ORP2$Timestamp<"2026-07-15 14:40:00")
EX1.MA425.ORP2.12rpm <- subset(EX1.MA425.ORP2,EX1.MA425.ORP2$Timestamp>"2026-07-15 14:40:00")
EX1.MA425.ORP2.12rpm <- subset(EX1.MA425.ORP2.12rpm,EX1.MA425.ORP2.12rpm$Timestamp<"2026-07-15 14:50:00")
EX1.MA425.ORP2.9rpm <- subset(EX1.MA425.ORP2,EX1.MA425.ORP2$Timestamp>"2026-07-15 14:50:00")
EX1.MA425.ORP2.9rpm <- na.omit(rbind(subset(EX1.MA425.ORP2.9rpm,EX1.MA425.ORP2$Timestamp<"2026-07-21 20:15:00"),subset(EX1.MA425.ORP2.9rpm,EX1.MA425.ORP2$Timestamp>"2026-07-21 20:42:00")))

EX1.MA425.ORP3.6rpm <- subset(EX1.MA425.ORP3,EX1.MA425.ORP3$Timestamp<"2026-07-15 14:40:00")
EX1.MA425.ORP3.12rpm <- subset(EX1.MA425.ORP3,EX1.MA425.ORP3$Timestamp>"2026-07-15 14:40:00")
EX1.MA425.ORP3.12rpm <- subset(EX1.MA425.ORP3.12rpm,EX1.MA425.ORP3.12rpm$Timestamp<"2026-07-15 14:50:00")
EX1.MA425.ORP3.9rpm <- subset(EX1.MA425.ORP3,EX1.MA425.ORP3$Timestamp>"2026-07-15 14:50:00")
EX1.MA425.ORP3.9rpm <- na.omit(rbind(subset(EX1.MA425.ORP3.9rpm,EX1.MA425.ORP3$Timestamp<"2026-07-21 20:15:00"),subset(EX1.MA425.ORP3.9rpm,EX1.MA425.ORP3$Timestamp>"2026-07-21 20:42:00")))

# ORP1 turn message into volume
for (i in 1:nrow(EX1.MA425.ORP1.6rpm)) {
  EX1.MA425.ORP1.6rpm$message[i] <- as.numeric(i*Pump1$V[1])
}
for (i in 1:nrow(EX1.MA425.ORP1.12rpm)) {
  EX1.MA425.ORP1.12rpm$message[i] <- as.numeric(i*Pump1$V[3] + as.numeric(EX1.MA425.ORP1.6rpm$message[nrow(EX1.MA425.ORP1.6rpm)]))
}
for (i in 1:nrow(EX1.MA425.ORP1.9rpm)) {
  EX1.MA425.ORP1.9rpm$message[i] <- as.numeric(i*Pump1$V[2] + as.numeric(EX1.MA425.ORP1.12rpm$message[nrow(EX1.MA425.ORP1.12rpm)]))
}
# ORP2 turn message into volume
for (i in 1:nrow(EX1.MA425.ORP2.6rpm)) {
  EX1.MA425.ORP2.6rpm$message[i] <- as.numeric(i*Pump1$V[1])
}
for (i in 1:nrow(EX1.MA425.ORP2.12rpm)) {
  EX1.MA425.ORP2.12rpm$message[i] <- as.numeric(i*Pump1$V[3] + as.numeric(EX1.MA425.ORP2.6rpm$message[nrow(EX1.MA425.ORP2.6rpm)]))
}
for (i in 1:nrow(EX1.MA425.ORP2.9rpm)) {
  EX1.MA425.ORP2.9rpm$message[i] <- as.numeric(i*Pump1$V[2] + as.numeric(EX1.MA425.ORP2.12rpm$message[nrow(EX1.MA425.ORP2.12rpm)]))
}
# ORP3 turn message into volume
for (i in 1:nrow(EX1.MA425.ORP3.6rpm)) {
  EX1.MA425.ORP3.6rpm$message[i] <- as.numeric(i*Pump1$V[1])
}
for (i in 1:nrow(EX1.MA425.ORP3.12rpm)) {
  EX1.MA425.ORP3.12rpm$message[i] <- as.numeric(i*Pump1$V[3] + as.numeric(EX1.MA425.ORP3.6rpm$message[nrow(EX1.MA425.ORP3.6rpm)]))
}
for (i in 1:nrow(EX1.MA425.ORP3.9rpm)) {
  EX1.MA425.ORP3.9rpm$message[i] <- as.numeric(i*Pump1$V[2] + as.numeric(EX1.MA425.ORP3.12rpm$message[nrow(EX1.MA425.ORP3.12rpm)]))
}
EX1.MA425.ORP1 <- as.data.frame(rbind(EX1.MA425.ORP1.6rpm,EX1.MA425.ORP1.12rpm,EX1.MA425.ORP1.9rpm))
EX1.MA425.ORP2 <- as.data.frame(rbind(EX1.MA425.ORP2.6rpm,EX1.MA425.ORP2.12rpm,EX1.MA425.ORP2.9rpm))
EX1.MA425.ORP3 <- as.data.frame(rbind(EX1.MA425.ORP3.6rpm,EX1.MA425.ORP3.12rpm,EX1.MA425.ORP3.9rpm))




### Experiment 2 ###
Probe.EX2.MA400.Messages <- Probe.EX2.MA400.raw[,-(3:8)]
Probe.EX2.MA400.Messages$Timestamp <- openxlsx::convertToDateTime(Probe.EX2.MA400.Messages$Timestamp, origin = "1899-12-30")
EX2.MA400.ORP1 <- subset(Probe.EX2.MA400.Messages,Probe.EX2.MA400.Messages$message=="ORP1 valve triggered")
EX2.MA400.ORP2 <- subset(Probe.EX2.MA400.Messages,Probe.EX2.MA400.Messages$message=="ORP2 valve triggered")
EX2.MA400.ORP3 <- subset(Probe.EX2.MA400.Messages,Probe.EX2.MA400.Messages$message=="ORP3 valve triggered")

Probe.EX2.MA425.Messages <- Probe.EX2.MA425.raw[,-(3:8)]
Probe.EX2.MA425.Messages$Timestamp <- openxlsx::convertToDateTime(Probe.EX2.MA425.Messages$Timestamp, origin = "1899-12-30")
EX2.MA425.ORP1 <- subset(Probe.EX2.MA425.Messages,Probe.EX2.MA425.Messages$message=="ORP1 valve triggered")
EX2.MA425.ORP2 <- subset(Probe.EX2.MA425.Messages,Probe.EX2.MA425.Messages$message=="ORP2 valve triggered")
EX2.MA425.ORP3 <- subset(Probe.EX2.MA425.Messages,Probe.EX2.MA425.Messages$message=="ORP3 valve triggered")




### EX2 MA400 ###
# 7/29/2026 18:00 O2 lines were collapsed, they're fixed after his.
# 7/31/2026 11:54 O2 rpm decreased from 12 to 9
EX2.MA400.ORP1 <- subset(EX2.MA400.ORP1,EX2.MA400.ORP1$Timestamp>"2026-07-29 18:00:00")
EX2.MA400.ORP1.12rpm <- subset(EX2.MA400.ORP1,EX2.MA400.ORP1$Timestamp<"2026-07-31 11:54:00")
EX2.MA400.ORP1.9rpm <- subset(EX2.MA400.ORP1,EX2.MA400.ORP1$Timestamp>"2026-07-31 11:54:00")

EX2.MA400.ORP2 <- subset(EX2.MA400.ORP2,EX2.MA400.ORP2$Timestamp>"2026-07-29 18:00:00")
EX2.MA400.ORP2.12rpm <- subset(EX2.MA400.ORP2,EX2.MA400.ORP2$Timestamp<"2026-07-31 11:54:00")
EX2.MA400.ORP2.9rpm <- subset(EX2.MA400.ORP2,EX2.MA400.ORP2$Timestamp>"2026-07-31 11:54:00")

EX2.MA400.ORP3 <- subset(EX2.MA400.ORP3,EX2.MA400.ORP3$Timestamp>"2026-07-29 18:00:00")
EX2.MA400.ORP3.12rpm <- subset(EX2.MA400.ORP3,EX2.MA400.ORP3$Timestamp<"2026-07-31 11:54:00")
EX2.MA400.ORP3.9rpm <- subset(EX2.MA400.ORP3,EX2.MA400.ORP3$Timestamp>"2026-07-31 11:54:00")

# ORP1 turn message into volume
for (i in 1:nrow(EX2.MA400.ORP1.12rpm)) {
  EX2.MA400.ORP1.12rpm$message[i] <- as.numeric(i*Pump1$V[3])
}
for (i in 1:nrow(EX2.MA400.ORP1.9rpm)) {
  EX2.MA400.ORP1.9rpm$message[i] <- as.numeric(i*Pump1$V[2] + as.numeric(EX2.MA400.ORP1.12rpm$message[nrow(EX2.MA400.ORP1.12rpm)]))
}
# ORP2 turn message into volume
for (i in 1:nrow(EX2.MA400.ORP2.12rpm)) {
  EX2.MA400.ORP2.12rpm$message[i] <- as.numeric(i*Pump1$V[3])
}
for (i in 1:nrow(EX2.MA400.ORP2.9rpm)) {
  EX2.MA400.ORP2.9rpm$message[i] <- as.numeric(i*Pump1$V[2] + as.numeric(EX2.MA400.ORP2.12rpm$message[nrow(EX2.MA400.ORP2.12rpm)]))
}
# ORP3 turn message into volume
for (i in 1:nrow(EX2.MA400.ORP3.12rpm)) {
  EX2.MA400.ORP3.12rpm$message[i] <- as.numeric(i*Pump1$V[3])
}
for (i in 1:nrow(EX2.MA400.ORP3.9rpm)) {
  EX2.MA400.ORP3.9rpm$message[i] <- as.numeric(i*Pump1$V[2] + as.numeric(EX2.MA400.ORP3.12rpm$message[nrow(EX2.MA400.ORP3.12rpm)]))
}
EX2.MA400.ORP1 <- as.data.frame(rbind(EX2.MA400.ORP1.12rpm,EX2.MA400.ORP1.9rpm))
EX2.MA400.ORP2 <- as.data.frame(rbind(EX2.MA400.ORP2.12rpm,EX2.MA400.ORP2.9rpm))
EX2.MA400.ORP3 <- as.data.frame(rbind(EX2.MA400.ORP3.12rpm,EX2.MA400.ORP3.9rpm))



### EX2 MA425 ###
# 7/29/2026 18:00 O2 lines were collapsed, they're fixed after his.
# 7/31/2026 11:54 O2 rpm decreased from 12 to 9
EX2.MA425.ORP1 <- subset(EX2.MA425.ORP1,EX2.MA425.ORP1$Timestamp>"2026-07-29 18:00:00")
EX2.MA425.ORP1.12rpm <- subset(EX2.MA425.ORP1,EX2.MA425.ORP1$Timestamp<"2026-07-31 11:54:00")
EX2.MA425.ORP1.9rpm <- subset(EX2.MA425.ORP1,EX2.MA425.ORP1$Timestamp>"2026-07-31 11:54:00")

EX2.MA425.ORP2 <- subset(EX2.MA425.ORP2,EX2.MA425.ORP2$Timestamp>"2026-07-29 18:00:00")
EX2.MA425.ORP2.12rpm <- subset(EX2.MA425.ORP2,EX2.MA425.ORP2$Timestamp<"2026-07-31 11:54:00")
EX2.MA425.ORP2.9rpm <- subset(EX2.MA425.ORP2,EX2.MA425.ORP2$Timestamp>"2026-07-31 11:54:00")

EX2.MA425.ORP3 <- subset(EX2.MA425.ORP3,EX2.MA425.ORP3$Timestamp>"2026-07-29 18:00:00")
EX2.MA425.ORP3.12rpm <- subset(EX2.MA425.ORP3,EX2.MA425.ORP3$Timestamp<"2026-07-31 11:54:00")
EX2.MA425.ORP3.9rpm <- subset(EX2.MA425.ORP3,EX2.MA425.ORP3$Timestamp>"2026-07-31 11:54:00")

# ORP2 turn message into volume
for (i in 1:nrow(EX2.MA425.ORP1.12rpm)) {
  EX2.MA425.ORP1.12rpm$message[i] <- as.numeric(i*Pump1$V[3])
}
for (i in 1:nrow(EX2.MA425.ORP1.9rpm)) {
  EX2.MA425.ORP1.9rpm$message[i] <- as.numeric(i*Pump1$V[2] + as.numeric(EX2.MA425.ORP1.12rpm$message[nrow(EX2.MA425.ORP1.12rpm)]))
}
# ORP2 turn message into volume
for (i in 1:nrow(EX2.MA425.ORP2.12rpm)) {
  EX2.MA425.ORP2.12rpm$message[i] <- as.numeric(i*Pump1$V[3])
}
for (i in 1:nrow(EX2.MA425.ORP2.9rpm)) {
  EX2.MA425.ORP2.9rpm$message[i] <- as.numeric(i*Pump1$V[2] + as.numeric(EX2.MA425.ORP2.12rpm$message[nrow(EX2.MA425.ORP2.12rpm)]))
}
# ORP3 turn message into volume
for (i in 1:nrow(EX2.MA425.ORP3.12rpm)) {
  EX2.MA425.ORP3.12rpm$message[i] <- as.numeric(i*Pump1$V[3])
}
for (i in 1:nrow(EX2.MA425.ORP3.9rpm)) {
  EX2.MA425.ORP3.9rpm$message[i] <- as.numeric(i*Pump1$V[2] + as.numeric(EX2.MA425.ORP3.12rpm$message[nrow(EX2.MA425.ORP3.12rpm)]))
}
EX2.MA425.ORP1 <- as.data.frame(rbind(EX2.MA425.ORP1.12rpm,EX2.MA425.ORP1.9rpm))
EX2.MA425.ORP2 <- as.data.frame(rbind(EX2.MA425.ORP2.12rpm,EX2.MA425.ORP2.9rpm))
EX2.MA425.ORP3 <- as.data.frame(rbind(EX2.MA425.ORP3.12rpm,EX2.MA425.ORP3.9rpm))


# Now, graph them!
par(mfrow=c(2,2),mar = c(5.1, 4.1, 2.1, 1.1))

EX1.Day <- Gas.Production.EX1[136,1] - Gas.Production.EX1[40,1]
EX1.DayZero <- Gas.Production.EX1[40,1] - EX1.Day/2
EX1.DayEleven <- Gas.Production.EX1[904,1] + EX1.Day/2
# EX1 MA400
plot(x=EX1.MA400.ORP1$Timestamp,y=EX1.MA400.ORP1$message,
     col="cyan3",lwd=2,lty=1,type="l",
     main=expression("A: Sludge MA400 O"[2]*" Dosed"),
     xlab="Experiment Day",ylab=expression("Cumulative O"[2]*" dosed (mL)"),
     ylim=c(0,3100),xlim=c(EX1.DayZero,EX1.DayEleven),xaxt="n")
lines(x=EX1.MA400.ORP3$Timestamp,y=EX1.MA400.ORP3$message,,
      col="deeppink3",lwd=2,lty=3)
legend(x="topleft",inset=c(0,0),
       legend=c("Reactor 4","Reactor 6"),lty=c(1,3),
       col=c("cyan3","deeppink3"),lwd=2,ncol=2,xpd=TRUE)
axis(1, at = c(Gas.Production.EX1[40,1],Gas.Production.EX1[136,1],
               Gas.Production.EX1[232,1],Gas.Production.EX1[328,1],
               Gas.Production.EX1[424,1],Gas.Production.EX1[520,1],
               Gas.Production.EX1[616,1],Gas.Production.EX1[712,1],
               Gas.Production.EX1[808,1],Gas.Production.EX1[904,1]),
     labels = c("1","2", "3","4","5","6","7","8","9","10"))

# EX2 MA425
plot(x=EX1.MA425.ORP1$Timestamp,y=EX1.MA425.ORP1$message,
     col="cyan3",lwd=2,lty=1,type="l",
     main=expression("B: Sludge MA425 O"[2]*" Dosed"),
     xlab="Experiment Day",ylab=expression("Cumulative O"[2]*" dosed (mL)"),
     ylim=c(0,3100),xlim=c(EX1.DayZero,EX1.DayEleven),xaxt="n")
lines(x=EX1.MA425.ORP2$Timestamp,y=EX1.MA425.ORP2$message,,
      col="chartreuse3",lwd=2,lty=2)
lines(x=EX1.MA425.ORP3$Timestamp,y=EX1.MA425.ORP3$message,,
      col="deeppink3",lwd=2,lty=3)
legend(x="topleft",inset=c(0,0),
       legend=c("Reactor 7","Reactor 8","Reactor 9"),lty=c(1,2,3),
       col=c("cyan3","chartreuse3","deeppink3"),lwd=2,ncol=3,xpd=TRUE)
axis(1, at = c(Gas.Production.EX1[40,1],Gas.Production.EX1[136,1],
               Gas.Production.EX1[232,1],Gas.Production.EX1[328,1],
               Gas.Production.EX1[424,1],Gas.Production.EX1[520,1],
               Gas.Production.EX1[616,1],Gas.Production.EX1[712,1],
               Gas.Production.EX1[808,1],Gas.Production.EX1[904,1]),
     labels = c("1","2", "3","4","5","6","7","8","9","10"))

EX2.Day <- Gas.Production.EX2[124,1] - Gas.Production.EX2[28,1]
EX2.DayZero <- Gas.Production.EX2[28,1] - EX2.Day/2
EX2.DayEleven <- Gas.Production.EX2[892,1] + EX2.Day/2
# EX2 MA400
plot(x=EX2.MA400.ORP1$Timestamp,y=EX2.MA400.ORP1$message,
     col="cyan3",lwd=2,lty=1,type="l",
     main=expression("C: Rumen MA400 O"[2]*" Dosed"),
     xlab="Experiment Day",ylab=expression("Cumulative O"[2]*" dosed (mL)"),
     ylim=c(0,1500),xlim=c(EX2.DayZero,EX2.DayEleven),xaxt="n")
lines(x=EX2.MA400.ORP2$Timestamp,y=EX2.MA400.ORP2$message,,
      col="chartreuse3",lwd=2,lty=2)
lines(x=EX2.MA400.ORP3$Timestamp,y=EX2.MA400.ORP3$message,,
      col="deeppink3",lwd=2,lty=3)
legend(x="topleft",inset=c(0,0),
       legend=c("Reactor 1","Reactor 2","Reactor 3"),lty=c(1,2,3),
       col=c("cyan3","chartreuse3","deeppink3"),lwd=2,ncol=3,xpd=TRUE)
axis(1, at = c(Gas.Production.EX2[28,1],Gas.Production.EX2[124,1],
               Gas.Production.EX2[220,1],Gas.Production.EX2[316,1],
               Gas.Production.EX2[412,1],Gas.Production.EX2[508,1],
               Gas.Production.EX2[604,1],Gas.Production.EX2[700,1],
               Gas.Production.EX2[796,1],Gas.Production.EX2[892,1]),
     labels = c("1","2", "3","4","5","6","7","8","9","10"))

# EX2 MA425
plot(x=EX2.MA425.ORP1$Timestamp,y=EX2.MA425.ORP1$message,
     col="cyan3",lwd=2,lty=1,type="l",
     main=expression("D: Rumen MA425 O"[2]*" Dosed"),
     xlab="Experiment Day",ylab=expression("Cumulative O"[2]*" dosed (mL)"),
     ylim=c(0,12000),xlim=c(EX2.DayZero,EX2.DayEleven),xaxt="n")
lines(x=EX2.MA425.ORP2$Timestamp,y=EX2.MA425.ORP2$message,,
      col="chartreuse3",lwd=2,lty=2)
lines(x=EX2.MA425.ORP3$Timestamp,y=EX2.MA425.ORP3$message,,
      col="deeppink3",lwd=2,lty=3)
legend(x="topleft",inset=c(0,0),
       legend=c("Reactor 4","Reactor 5","Reactor 6"),lty=c(1,2,3),
       col=c("cyan3","chartreuse3","deeppink3"),lwd=2,ncol=3,xpd=TRUE)
axis(1, at = c(Gas.Production.EX2[28,1],Gas.Production.EX2[124,1],
               Gas.Production.EX2[220,1],Gas.Production.EX2[316,1],
               Gas.Production.EX2[412,1],Gas.Production.EX2[508,1],
               Gas.Production.EX2[604,1],Gas.Production.EX2[700,1],
               Gas.Production.EX2[796,1],Gas.Production.EX2[892,1]),
     labels = c("1","2", "3","4","5","6","7","8","9","10"))

# Now let's calculate oxygen loading rates
# EX 1 MA400
V.E1.400.R1 <- as.numeric(EX1.MA400.ORP1$message[nrow(EX1.MA400.ORP1)]) # Total O2 volume
Time.E1.400.R1 <- as.numeric(EX1.MA400.ORP1$Timestamp[nrow(EX1.MA400.ORP1)]-EX1.MA400.ORP1$Timestamp[1]) # Time microaerated in days
O2R.E1.400.R1 <- V.E1.400.R1/1000/Time.E1.400.R1 # LO2 dosed/L reactor/d

V.E1.400.R3 <- as.numeric(EX1.MA400.ORP3$message[nrow(EX1.MA400.ORP3)]) # Total O2 volume
Time.E1.400.R3 <- as.numeric(EX1.MA400.ORP3$Timestamp[nrow(EX1.MA400.ORP3)]-EX1.MA400.ORP3$Timestamp[1]) # Time microaerated in days
O2R.E1.400.R3 <- V.E1.400.R3/1000/Time.E1.400.R3 # LO2 dosed/L reactor/d

O2R.E1.400 <- c(O2R.E1.400.R1,O2R.E1.400.R3)
O2R.E1.400.AVE <- mean(O2R.E1.400)
O2R.E1.400.SD <- sd(O2R.E1.400)

# EX 1 MA425
V.E1.425.R1 <- as.numeric(EX1.MA425.ORP1$message[nrow(EX1.MA425.ORP1)]) # Total O2 volume
Time.E1.425.R1 <- as.numeric(EX1.MA425.ORP1$Timestamp[nrow(EX1.MA425.ORP1)]-EX1.MA425.ORP1$Timestamp[1]) # Time microaerated in days
O2R.E1.425.R1 <- V.E1.425.R1/1000/Time.E1.425.R1 # LO2 dosed/L reactor/d

V.E1.425.R2 <- as.numeric(EX1.MA425.ORP2$message[nrow(EX1.MA425.ORP2)]) # Total O2 volume
Time.E1.425.R2 <- as.numeric(EX1.MA425.ORP2$Timestamp[nrow(EX1.MA425.ORP2)]-EX1.MA425.ORP2$Timestamp[1]) # Time microaerated in days
O2R.E1.425.R2 <- V.E1.425.R2/1000/Time.E1.425.R2 # LO2 dosed/L reactor/d

V.E1.425.R3 <- as.numeric(EX1.MA425.ORP3$message[nrow(EX1.MA425.ORP3)]) # Total O2 volume
Time.E1.425.R3 <- as.numeric(EX1.MA425.ORP3$Timestamp[nrow(EX1.MA425.ORP3)]-EX1.MA425.ORP3$Timestamp[1]) # Time microaerated in days
O2R.E1.425.R3 <- V.E1.425.R3/1000/Time.E1.425.R3 # LO2 dosed/L reactor/d

O2R.E1.425 <- c(O2R.E1.425.R1,O2R.E1.425.R2,O2R.E1.425.R3)
O2R.E1.425.AVE <- mean(O2R.E1.425)
O2R.E1.425.SD <- sd(O2R.E1.425)


# EX 2 MA400
V.E2.400.R1 <- as.numeric(EX2.MA400.ORP1$message[nrow(EX2.MA400.ORP1)]) # Total O2 volume
Time.E2.400.R1 <- as.numeric(EX2.MA400.ORP1$Timestamp[nrow(EX2.MA400.ORP1)]-EX2.MA400.ORP1$Timestamp[1]) # Time microaerated in days
O2R.E2.400.R1 <- V.E2.400.R1/1000/Time.E2.400.R1 # LO2 dosed/L reactor/d

V.E2.400.R2 <- as.numeric(EX2.MA400.ORP2$message[nrow(EX2.MA400.ORP2)]) # Total O2 volume
Time.E2.400.R2 <- as.numeric(EX2.MA400.ORP2$Timestamp[nrow(EX2.MA400.ORP2)]-EX2.MA400.ORP2$Timestamp[1]) # Time microaerated in days
O2R.E2.400.R2 <- V.E2.400.R2/1000/Time.E2.400.R2 # LO2 dosed/L reactor/d

V.E2.400.R3 <- as.numeric(EX2.MA400.ORP3$message[nrow(EX2.MA400.ORP3)]) # Total O2 volume
Time.E2.400.R3 <- as.numeric(EX2.MA400.ORP3$Timestamp[nrow(EX2.MA400.ORP3)]-EX2.MA400.ORP3$Timestamp[1]) # Time microaerated in days
O2R.E2.400.R3 <- V.E2.400.R3/1000/Time.E2.400.R3 # LO2 dosed/L reactor/d

O2R.E2.400 <- c(O2R.E2.400.R1,O2R.E2.400.R2,O2R.E2.400.R3)
O2R.E2.400.AVE <- mean(O2R.E2.400)
O2R.E2.400.SD <- sd(O2R.E2.400)

# EX 1 MA425
V.E2.425.R1 <- as.numeric(EX2.MA425.ORP1$message[nrow(EX2.MA425.ORP1)]) # Total O2 volume
Time.E2.425.R1 <- as.numeric(EX2.MA425.ORP1$Timestamp[nrow(EX2.MA425.ORP1)]-EX2.MA425.ORP1$Timestamp[1]) # Time microaerated in days
O2R.E2.425.R1 <- V.E2.425.R1/1000/Time.E2.425.R1 # LO2 dosed/L reactor/d

V.E2.425.R2 <- as.numeric(EX2.MA425.ORP2$message[nrow(EX2.MA425.ORP2)]) # Total O2 volume
Time.E2.425.R2 <- as.numeric(EX2.MA425.ORP2$Timestamp[nrow(EX2.MA425.ORP2)]-EX2.MA425.ORP2$Timestamp[1]) # Time microaerated in days
O2R.E2.425.R2 <- V.E2.425.R2/1000/Time.E2.425.R2 # LO2 dosed/L reactor/d

V.E2.425.R3 <- as.numeric(EX2.MA425.ORP3$message[nrow(EX2.MA425.ORP3)]) # Total O2 volume
Time.E2.425.R3 <- as.numeric(EX2.MA425.ORP3$Timestamp[nrow(EX2.MA425.ORP3)]-EX2.MA425.ORP3$Timestamp[1]) # Time microaerated in days
O2R.E2.425.R3 <- V.E2.425.R3/1000/Time.E2.425.R3 # LO2 dosed/L reactor/d

O2R.E2.425 <- c(O2R.E2.425.R1,O2R.E2.425.R2,O2R.E2.425.R3)
O2R.E2.425.AVE <- mean(O2R.E2.425)
O2R.E2.425.SD <- sd(O2R.E2.425)



#### Gas Composition ####
Data.GC.AVE <- read.csv("Data For R/DATA Gas Comp AVE.csv")
Data.GC.SD <- read.csv("Data For R/DATA Gas Comp SD.csv")

Data.GC.AVE.EX1 <- as.table(cbind(Data.GC.AVE$EX1.GAS.MA1.AVE,Data.GC.AVE$EX1.GAS.MA2.AVE,
                                  Data.GC.AVE$EX1.GAS.ANA.AVE,Data.GC.AVE$EX1.GAS.PC.AVE))
Conditions.GC.EX1 <- c("MA425","MA400","ANA","PC")

Data.GC.AVE.EX2 <- as.table(cbind(Data.GC.AVE$EX2.GAS.MA1.AVE,Data.GC.AVE$EX2.GAS.MA2.AVE,
                                  Data.GC.AVE$EX2.GAS.ANA.AVE))
Conditions.GC.EX2 <- c("MA425","MA400","ANA")


Gas.layout <- matrix(c(1,2,
                       3,3),
                     nrow = 2,
                     ncol = 2,
                     byrow = TRUE)

layout(mat=Gas.layout,heights=c(2,0.5))
par(mar=c(4.1, 4.1, 2.1, 1.1))
barplot(Data.GC.AVE.EX1,
        main=expression("Sludge non N"[2]*" Gas Composition"),
        xlab="Aeration Condition",
        ylab="Concentration (%)",
        axes=TRUE,
        names.arg=Conditions.GC.EX1,
        col=c("red","gold","dodgerblue"),
        beside=FALSE)
barplot(Data.GC.AVE.EX2,
        main=expression("Rumen non N"[2]*" Gas Composition"),
        xlab="Aeration Condition",
        ylab="Concentration (%)",
        axes=TRUE,
        names.arg=Conditions.GC.EX2,
        col=c("red","gold","dodgerblue"),
        beside=FALSE)
plot(x=c(1,2),y=c(1,1),
     type="n",
     ann=FALSE,
     axes=FALSE,
     xpd=TRUE)
legend(x="center",
       legend=c(expression("O"[2]),expression("CH"[4]),expression("CO"[2])),
       fill=c("red","gold","dodgerblue"),
       title=expression("Non N"[2]*" Gas"),
       title.font=2,ncol=3,bty="n",xpd=TRUE)



#### khyd calculated by fitting pCOD degradation for each REACTOR ####
pCOD <- read.csv("Data For R/DATA pCOD by Reactor.csv")
# Outliers are already removed from that data, *except* day 0, which needs to be removed because it is a composite of influent data for sludge only
pCOD.1 <- subset(subset(subset(pCOD,Experiment==1),Reactor!=5),Day!=0)
pCOD.2 <- subset(subset(pCOD,Experiment==2),is.na(pCOD)==FALSE)

pCOD.1.04 <- subset(pCOD.1,Reactor==4)
pCOD.1.06 <- subset(pCOD.1,Reactor==6)
pCOD.1.07 <- subset(pCOD.1,Reactor==7)
pCOD.1.08 <- subset(pCOD.1,Reactor==8)
pCOD.1.09 <- subset(pCOD.1,Reactor==9)
pCOD.1.10 <- subset(pCOD.1,Reactor==10)
pCOD.1.11 <- subset(pCOD.1,Reactor==11)
pCOD.1.12 <- subset(pCOD.1,Reactor==12)

pCOD.2.01 <- subset(pCOD.2,Reactor==1)
pCOD.2.02 <- subset(pCOD.2,Reactor==2)
pCOD.2.03 <- subset(pCOD.2,Reactor==3)
pCOD.2.04 <- subset(pCOD.2,Reactor==4)
pCOD.2.05 <- subset(pCOD.2,Reactor==5)
pCOD.2.06 <- subset(pCOD.2,Reactor==6)
pCOD.2.07 <- subset(pCOD.2,Reactor==7)
pCOD.2.08 <- subset(pCOD.2,Reactor==8)
pCOD.2.09 <- subset(pCOD.2,Reactor==9)

# Find Initial Guesses
C0.1.04 <- pCOD.1.04[1,4]
C.1.04 <- pCOD.1.04[nrow(pCOD.1.04),4]
t.1.04 <- pCOD.1.04$Day[nrow(pCOD.1.04)]-pCOD.1.04$Day[1]
kguess.1.04 <- log(C.1.04/C0.1.04)/(-t.1.04) # By the way, all of these need to be refit because 10 isn't right!

C0.1.06 <- pCOD.1.06[1,4]
C.1.06 <- pCOD.1.06[nrow(pCOD.1.06),4]
t.1.06 <- pCOD.1.06$Day[nrow(pCOD.1.06)]-pCOD.1.06$Day[1]
kguess.1.06 <- log(C.1.06/C0.1.06)/(-t.1.06)

C0.1.07 <- pCOD.1.07[1,4]
C.1.07 <- pCOD.1.07[nrow(pCOD.1.07),4]
t.1.07 <- pCOD.1.07$Day[nrow(pCOD.1.07)]-pCOD.1.07$Day[1]
kguess.1.07 <- log(C.1.07/C0.1.07)/(-t.1.07)

C0.1.08 <- pCOD.1.08[1,4]
C.1.08 <- pCOD.1.08[nrow(pCOD.1.08),4]
t.1.08 <- pCOD.1.08$Day[nrow(pCOD.1.08)]-pCOD.1.08$Day[1]
kguess.1.08 <- log(C.1.08/C0.1.08)/(-t.1.08)

C0.1.09 <- pCOD.1.09[1,4]
C.1.09 <- pCOD.1.09[nrow(pCOD.1.09),4]
t.1.09 <- pCOD.1.09$Day[nrow(pCOD.1.09)]-pCOD.1.09$Day[1]
kguess.1.09 <- log(C.1.09/C0.1.09)/(-t.1.09)

C0.1.10 <- pCOD.1.10[1,4]
C.1.10 <- pCOD.1.10[nrow(pCOD.1.10),4]
t.1.10 <- pCOD.1.10$Day[nrow(pCOD.1.10)]-pCOD.1.10$Day[1]
kguess.1.10 <- log(C.1.10/C0.1.10)/(-t.1.10)

C0.1.11 <- pCOD.1.11[1,4]
C.1.11 <- pCOD.1.11[nrow(pCOD.1.11),4]
t.1.11 <- pCOD.1.11$Day[nrow(pCOD.1.11)]-pCOD.1.11$Day[1]
kguess.1.11 <- log(C.1.11/C0.1.11)/(-t.1.11)

C0.1.12 <- pCOD.1.12[1,4]
C.1.12 <- pCOD.1.12[nrow(pCOD.1.12),4]
t.1.12 <- pCOD.1.12$Day[nrow(pCOD.1.12)]-pCOD.1.12$Day[1]
kguess.1.12 <- log(C.1.12/C0.1.12)/(-t.1.12)


C0.2.01 <- pCOD.2.01[1,4]
C.2.01 <- pCOD.2.01[nrow(pCOD.2.01),4]
t.2.01 <- pCOD.2.01$Day[nrow(pCOD.2.01)]-pCOD.2.01$Day[1]
kguess.2.01 <- log(C.2.01/C0.2.01)/(-t.2.01)

C0.2.02 <- pCOD.2.02[1,4]
C.2.02 <- pCOD.2.02[nrow(pCOD.2.02),4]
t.2.02 <- pCOD.2.02$Day[nrow(pCOD.2.02)]-pCOD.2.02$Day[1]
kguess.2.02 <- log(C.2.02/C0.2.02)/(-t.2.02)

C0.2.03 <- pCOD.2.03[1,4]
C.2.03 <- pCOD.2.03[nrow(pCOD.2.03),4]
t.2.03 <- pCOD.2.03$Day[nrow(pCOD.2.03)]-pCOD.2.03$Day[1]
kguess.2.03 <- log(C.2.03/C0.2.03)/(-t.2.03)

C0.2.04 <- pCOD.2.04[1,4]
C.2.04 <- pCOD.2.04[nrow(pCOD.2.04),4]
t.2.04 <- pCOD.2.04$Day[nrow(pCOD.2.04)]-pCOD.2.04$Day[1]
kguess.2.04 <- log(C.2.04/C0.2.04)/(-t.2.04)

C0.2.05 <- pCOD.2.05[1,4]
C.2.05 <- pCOD.2.05[nrow(pCOD.2.05),4]
t.2.05 <- pCOD.2.05$Day[nrow(pCOD.2.05)]-pCOD.2.05$Day[1]
kguess.2.05 <- log(C.2.05/C0.2.05)/(-t.2.05)

C0.2.06 <- pCOD.2.06[1,4]
C.2.06 <- pCOD.2.06[nrow(pCOD.2.06),4]
t.2.06 <- pCOD.2.06$Day[nrow(pCOD.2.06)]-pCOD.2.06$Day[1]
kguess.2.06 <- log(C.2.06/C0.2.06)/(-t.2.06)

C0.2.07 <- pCOD.2.07[1,4]
C.2.07 <- pCOD.2.07[nrow(pCOD.2.07),4]
t.2.07 <- pCOD.2.07$Day[nrow(pCOD.2.07)]-pCOD.2.07$Day[1]
kguess.2.07 <- log(C.2.07/C0.2.07)/(-t.2.07)

C0.2.08 <- pCOD.2.08[1,4]
C.2.08 <- pCOD.2.08[nrow(pCOD.2.08),4]
t.2.08 <- pCOD.2.08$Day[nrow(pCOD.2.08)]-pCOD.2.08$Day[1]
kguess.2.08 <- log(C.2.08/C0.2.08)/(-t.2.08)

C0.2.09 <- pCOD.2.09[1,4]
C.2.09 <- pCOD.2.09[nrow(pCOD.2.09),4]
t.2.09 <- pCOD.2.09$Day[nrow(pCOD.2.09)]-pCOD.2.09$Day[1]
kguess.2.09 <- log(C.2.09/C0.2.09)/(-t.2.09)

# Make models


m.1.04 <- nls(C~C0*exp(-k*t),data=list(C=pCOD.1.04$pCOD,t=pCOD.1.04$Day,C0=C0.1.04),start=list(k=kguess.1.04))
cor(pCOD.1.04$pCOD,predict(m.1.04))
summary(m.1.04)
k.1.04 <- coef(m.1.04)

m.1.06 <- nls(C~C0*exp(-k*t),data=list(C=pCOD.1.06$pCOD,t=pCOD.1.06$Day,C0=C0.1.06),start=list(k=kguess.1.06))
cor(pCOD.1.06$pCOD,predict(m.1.06))
summary(m.1.06)
k.1.06 <- coef(m.1.06)

m.1.07 <- nls(C~C0*exp(-k*t),data=list(C=pCOD.1.07$pCOD,t=pCOD.1.07$Day,C0=C0.1.07),start=list(k=kguess.1.07))
cor(pCOD.1.07$pCOD,predict(m.1.07))
summary(m.1.07)
k.1.07 <- coef(m.1.07)

m.1.08 <- nls(C~C0*exp(-k*t),data=list(C=pCOD.1.08$pCOD,t=pCOD.1.08$Day,C0=C0.1.08),start=list(k=kguess.1.08))
cor(pCOD.1.08$pCOD,predict(m.1.08))
summary(m.1.08)
k.1.08 <- coef(m.1.08)

m.1.09 <- nls(C~C0*exp(-k*t),data=list(C=pCOD.1.09$pCOD,t=pCOD.1.09$Day,C0=C0.1.09),start=list(k=kguess.1.09))
cor(pCOD.1.09$pCOD,predict(m.1.09))
summary(m.1.09)
k.1.09 <- coef(m.1.09)

m.1.10 <- nls(C~C0*exp(-k*t),data=list(C=pCOD.1.10$pCOD,t=pCOD.1.10$Day,C0=C0.1.10),start=list(k=kguess.1.10))
cor(pCOD.1.10$pCOD,predict(m.1.10))
summary(m.1.10)
k.1.10 <- coef(m.1.10)

m.1.11 <- nls(C~C0*exp(-k*t),data=list(C=pCOD.1.11$pCOD,t=pCOD.1.11$Day,C0=C0.1.11),start=list(k=kguess.1.11))
cor(pCOD.1.11$pCOD,predict(m.1.11))
summary(m.1.11)
k.1.11 <- coef(m.1.11)

m.1.12 <- nls(C~C0*exp(-k*t),data=list(C=pCOD.1.12$pCOD,t=pCOD.1.12$Day,C0=C0.1.12),start=list(k=kguess.1.12))
cor(pCOD.1.12$pCOD,predict(m.1.12))
summary(m.1.12)
k.1.12 <- coef(m.1.12)

m.2.01 <- nls(C~C0*exp(-k*t),data=list(C=pCOD.2.01$pCOD,t=pCOD.2.01$Day,C0=C0.2.01),start=list(k=kguess.2.01))
cor(pCOD.2.01$pCOD,predict(m.2.01))
summary(m.2.01)
k.2.01 <- coef(m.2.01)

m.2.02 <- nls(C~C0*exp(-k*t),data=list(C=pCOD.2.02$pCOD,t=pCOD.2.02$Day,C0=C0.2.02),start=list(k=kguess.2.02))
cor(pCOD.2.02$pCOD,predict(m.2.02))
summary(m.2.02)
k.2.02 <- coef(m.2.02)

m.2.03 <- nls(C~C0*exp(-k*t),data=list(C=pCOD.2.03$pCOD,t=pCOD.2.03$Day,C0=C0.2.03),start=list(k=kguess.2.03))
cor(pCOD.2.03$pCOD,predict(m.2.03))
summary(m.2.03)
k.2.03 <- coef(m.2.03)

m.2.04 <- nls(C~C0*exp(-k*t),data=list(C=pCOD.2.04$pCOD,t=pCOD.2.04$Day,C0=C0.2.04),start=list(k=kguess.2.04))
cor(pCOD.2.04$pCOD,predict(m.2.04))
summary(m.2.04)
k.2.04 <- coef(m.2.04)

m.2.05 <- nls(C~C0*exp(-k*t),data=list(C=pCOD.2.05$pCOD,t=pCOD.2.05$Day,C0=C0.2.05),start=list(k=kguess.2.05))
cor(pCOD.2.05$pCOD,predict(m.2.05))
summary(m.2.05)
k.2.05 <- coef(m.2.05)

m.2.06 <- nls(C~C0*exp(-k*t),data=list(C=pCOD.2.06$pCOD,t=pCOD.2.06$Day,C0=C0.2.06),start=list(k=kguess.2.06))
cor(pCOD.2.06$pCOD,predict(m.2.06))
summary(m.2.06)
k.2.06 <- coef(m.2.06)

m.2.07 <- nls(C~C0*exp(-k*t),data=list(C=pCOD.2.07$pCOD,t=pCOD.2.07$Day,C0=C0.2.07),start=list(k=kguess.2.07))
cor(pCOD.2.07$pCOD,predict(m.2.07))
summary(m.2.07)
k.2.07 <- coef(m.2.07)

m.2.08 <- nls(C~C0*exp(-k*t),data=list(C=pCOD.2.08$pCOD,t=pCOD.2.08$Day,C0=C0.2.08),start=list(k=kguess.2.08))
cor(pCOD.2.08$pCOD,predict(m.2.08))
summary(m.2.08)
k.2.08 <- coef(m.2.08)

m.2.09 <- nls(C~C0*exp(-k*t),data=list(C=pCOD.2.09$pCOD,t=pCOD.2.09$Day,C0=C0.2.09),start=list(k=kguess.2.09))
cor(pCOD.2.09$pCOD,predict(m.2.09))
summary(m.2.09)
k.2.09 <- coef(m.2.09)



# Create graphs of pCOD by condition
par(mfrow=c(3,3),mar = c(4.1, 4.1, 2.1, 1.1))
# Row 1: EX1 MA400
plot(x=pCOD.1.04$Day,pCOD.1.04$pCOD,
     col="cyan3",type="n",
     main="A: Sludge MA400 pCOD Reactor 4",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,35000),xlim=c(0,11))
errbar(x=pCOD.1.04$Day,y=pCOD.1.04$pCOD,
       yplus=pCOD.1.04$pCOD+pCOD.1.04$SD,
       yminus=pCOD.1.04$pCOD-pCOD.1.04$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="cyan3",col="cyan3")
lines(pCOD.1.04$Day,predict(m.1.04),lty=2,col="cyan3",lwd=2)
plot(x=1,y=1,type="n",axes=FALSE,ann=FALSE)
plot(x=pCOD.1.06$Day,pCOD.1.06$pCOD,
     col="deeppink3",type="n",
     main="C: Sludge MA400 pCOD Reactor 6",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,35000),xlim=c(0,11))
errbar(x=pCOD.1.06$Day,y=pCOD.1.06$pCOD,
       yplus=pCOD.1.06$pCOD+pCOD.1.06$SD,
       yminus=pCOD.1.06$pCOD-pCOD.1.06$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="deeppink3",col="deeppink3")
lines(pCOD.1.06$Day,predict(m.1.06),lty=2,col="deeppink3",lwd=2)


# EX1 MA425
plot(x=pCOD.1.07$Day,pCOD.1.07$pCOD,
     col="cyan3",type="n",
     main="D: Sludge MA425 pCOD Reactor 7",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,35000),xlim=c(0,11))
errbar(x=pCOD.1.07$Day,y=pCOD.1.07$pCOD,
       yplus=pCOD.1.07$pCOD+pCOD.1.07$SD,
       yminus=pCOD.1.07$pCOD-pCOD.1.07$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="cyan3",col="cyan3")
lines(pCOD.1.07$Day,predict(m.1.07),lty=2,col="cyan3",lwd=2)
plot(x=pCOD.1.08$Day,pCOD.1.08$pCOD,
     col="chartreuse3",type="n",
     main="E: Sludge MA425 pCOD Reactor 8",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,35000),xlim=c(0,11))
errbar(x=pCOD.1.08$Day,y=pCOD.1.08$pCOD,
       yplus=pCOD.1.08$pCOD+pCOD.1.08$SD,
       yminus=pCOD.1.08$pCOD-pCOD.1.08$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="chartreuse3",col="chartreuse3")
lines(pCOD.1.08$Day,predict(m.1.08),lty=2,col="chartreuse3",lwd=2)
plot(x=pCOD.1.09$Day,pCOD.1.09$pCOD,
     col="deeppink3",type="n",
     main="F: Sludge MA425 pCOD Reactor 9",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,35000),xlim=c(0,11))
errbar(x=pCOD.1.09$Day,y=pCOD.1.09$pCOD,
       yplus=pCOD.1.09$pCOD+pCOD.1.09$SD,
       yminus=pCOD.1.09$pCOD-pCOD.1.09$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="deeppink3",col="deeppink3")
lines(pCOD.1.09$Day,predict(m.1.09),lty=2,col="deeppink3",lwd=2)


# EX1 ANA
plot(x=pCOD.1.10$Day,pCOD.1.10$pCOD,
     col="cyan3",type="n",
     main="G: Sludge ANA pCOD Reactor 10",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,35000),xlim=c(0,11))
errbar(x=pCOD.1.10$Day,y=pCOD.1.10$pCOD,
       yplus=pCOD.1.10$pCOD+pCOD.1.10$SD,
       yminus=pCOD.1.10$pCOD-pCOD.1.10$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="cyan3",col="cyan3")
lines(pCOD.1.10$Day,predict(m.1.10),lty=2,col="cyan3",lwd=2)
plot(x=pCOD.1.11$Day,pCOD.1.11$pCOD,
     col="chartreuse3",type="n",
     main="H: Sludge ANA pCOD Reactor 11",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,35000),xlim=c(0,11))
errbar(x=pCOD.1.11$Day,y=pCOD.1.11$pCOD,
       yplus=pCOD.1.11$pCOD+pCOD.1.11$SD,
       yminus=pCOD.1.11$pCOD-pCOD.1.11$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="chartreuse3",col="chartreuse3")
lines(pCOD.1.11$Day,predict(m.1.11),lty=2,col="chartreuse3",lwd=2)
plot(x=pCOD.1.12$Day,pCOD.1.12$pCOD,
     col="deeppink3",type="n",
     main="I: Sludge ANA pCOD Reactor 12",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,35000),xlim=c(0,11))
errbar(x=pCOD.1.12$Day,y=pCOD.1.12$pCOD,
       yplus=pCOD.1.12$pCOD+pCOD.1.12$SD,
       yminus=pCOD.1.12$pCOD-pCOD.1.12$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="deeppink3",col="deeppink3")
lines(pCOD.1.12$Day,predict(m.1.12),lty=2,col="deeppink3",lwd=2)



# Create graphs of pCOD by condition Experiment 2
par(mfrow=c(3,3),mar = c(4.1, 4.1, 2.1, 1.1))
# Row 1: EX2 MA400
plot(x=pCOD.2.01$Day,pCOD.2.01$pCOD,
     col="cyan3",type="n",
     main="A: Rumen MA400 pCOD Reactor 1",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,40000),xlim=c(0,11))
errbar(x=pCOD.2.01$Day,y=pCOD.2.01$pCOD,
       yplus=pCOD.2.01$pCOD+pCOD.2.01$SD,
       yminus=pCOD.2.01$pCOD-pCOD.2.01$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="cyan3",col="cyan3")
lines(pCOD.2.01$Day,predict(m.2.01),lty=2,col="cyan3",lwd=2)
plot(x=pCOD.2.02$Day,pCOD.2.02$pCOD,
     col="chartreuse3",type="n",
     main="B: Rumen MA400 pCOD Reactor 2",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,40000),xlim=c(0,11))
errbar(x=pCOD.2.02$Day,y=pCOD.2.02$pCOD,
       yplus=pCOD.2.02$pCOD+pCOD.2.02$SD,
       yminus=pCOD.2.02$pCOD-pCOD.2.02$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="chartreuse3",col="chartreuse3")
lines(pCOD.2.02$Day,predict(m.2.02),lty=2,col="chartreuse3",lwd=2)
plot(x=pCOD.2.03$Day,pCOD.2.03$pCOD,
     col="deeppink3",type="n",
     main="C: Sludge MA400 pCOD Reactor 3",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,40000),xlim=c(0,11))
errbar(x=pCOD.2.03$Day,y=pCOD.2.03$pCOD,
       yplus=pCOD.2.03$pCOD+pCOD.2.03$SD,
       yminus=pCOD.2.03$pCOD-pCOD.2.03$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="deeppink3",col="deeppink3")
lines(pCOD.2.03$Day,predict(m.2.03),lty=2,col="deeppink3",lwd=2)


# EX1 MA425
plot(x=pCOD.2.04$Day,pCOD.2.04$pCOD,
     col="cyan3",type="n",
     main="D: Rumen MA425 pCOD Reactor 4",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,40000),xlim=c(0,11))
errbar(x=pCOD.2.04$Day,y=pCOD.2.04$pCOD,
       yplus=pCOD.2.04$pCOD+pCOD.2.04$SD,
       yminus=pCOD.2.04$pCOD-pCOD.2.04$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="cyan3",col="cyan3")
lines(pCOD.2.04$Day,predict(m.2.04),lty=2,col="cyan3",lwd=2)
plot(x=pCOD.2.05$Day,pCOD.2.05$pCOD,
     col="chartreuse3",type="n",
     main="E: Rumen MA425 pCOD Reactor 5",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,40000),xlim=c(0,11))
errbar(x=pCOD.2.05$Day,y=pCOD.2.05$pCOD,
       yplus=pCOD.2.05$pCOD+pCOD.2.05$SD,
       yminus=pCOD.2.05$pCOD-pCOD.2.05$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="chartreuse3",col="chartreuse3")
lines(pCOD.2.05$Day,predict(m.2.05),lty=2,col="chartreuse3",lwd=2)
plot(x=pCOD.2.06$Day,pCOD.2.06$pCOD,
     col="deeppink3",type="n",
     main="F: Sludge MA425 pCOD Reactor 6",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,40000),xlim=c(0,11))
errbar(x=pCOD.2.06$Day,y=pCOD.2.06$pCOD,
       yplus=pCOD.2.06$pCOD+pCOD.2.06$SD,
       yminus=pCOD.2.06$pCOD-pCOD.2.06$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="deeppink3",col="deeppink3")
lines(pCOD.2.06$Day,predict(m.2.06),lty=2,col="deeppink3",lwd=2)


# EX1 ANA
plot(x=pCOD.2.07$Day,pCOD.2.07$pCOD,
     col="cyan3",type="n",
     main="G: Rumen ANA pCOD Reactor 7",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,40000),xlim=c(0,11))
errbar(x=pCOD.2.07$Day,y=pCOD.2.07$pCOD,
       yplus=pCOD.2.07$pCOD+pCOD.2.07$SD,
       yminus=pCOD.2.07$pCOD-pCOD.2.07$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="cyan3",col="cyan3")
lines(pCOD.2.07$Day,predict(m.2.07),lty=2,col="cyan3",lwd=2)
plot(x=pCOD.2.08$Day,pCOD.2.08$pCOD,
     col="chartreuse3",type="n",
     main="H: Rumen ANA pCOD Reactor 8",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,40000),xlim=c(0,11))
errbar(x=pCOD.2.08$Day,y=pCOD.2.08$pCOD,
       yplus=pCOD.2.08$pCOD+pCOD.2.08$SD,
       yminus=pCOD.2.08$pCOD-pCOD.2.08$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="chartreuse3",col="chartreuse3")
lines(pCOD.2.08$Day,predict(m.2.08),lty=2,col="chartreuse3",lwd=2)
plot(x=pCOD.2.09$Day,pCOD.2.09$pCOD,
     col="deeppink3",type="n",
     main="I: Sludge ANA pCOD Reactor 9",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,40000),xlim=c(0,11))
errbar(x=pCOD.2.09$Day,y=pCOD.2.09$pCOD,
       yplus=pCOD.2.09$pCOD+pCOD.2.09$SD,
       yminus=pCOD.2.09$pCOD-pCOD.2.09$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="deeppink3",col="deeppink3")
lines(pCOD.2.09$Day,predict(m.2.09),lty=2,col="deeppink3",lwd=2)

par(mar = c(4.1, 4.1, 2.1, 1.1))
# We are going to have to omit data on a per-case basis, lest we lose all of rumen MA1.
# Incoulum and Aeration are crossed and balanced conditions*. Both are fixed.
#*Not accounting for missing data! When we omit that, we get unbalanced conditions.
# So two-factor ANOVA, both fixed, with replication.
# I am using the methods from my STAT 511 textbook, Learning Statistics with R: A tutorial for psychology students and others (Version 6.0) by Danielle Navarro. On page 541 in footnote 17 she says "this book only covers fixed-effect models" so we should be good!


# To perform two-factor ANOVA, you could do this:
# model.Data <- aov(response~A*B,data) # Two-Factor ANOVA with interaction
# A*B is the same as A+B+A:B
# summary(model.Data) # Show the ANOVA table!
# etaSquared(model.Data) # Effect Size. eta.sq is %, the remaining % is from residuals. The partials control for the other variables. See p. 514
# eff.Data <- effect(term="A*B",mod=model.Data)
# summary(eff.Data) # effect here gives us the sample means and 95% confidence limits! ASSUMING HOMOGENITY OF VARIANCE UNDER ANOVA
# Also, if we have no interactions, we should use effects with a * term but a model that only has +, to eliminate interaction effects

# To Check Assumptions
# Homogenity of Variance: Levene Test
# leveneTest(model.Data) # Must use a saturated model, meaning you need interaction effects. You gotta use a * formula, not ++: because of how leveneTest works!
# As long as it spits out an insignificant Pr(>F) value (>0.05) you can assume homogeneity of variance isn't violated.
# Normality of Residuals: shapiro-wilks test & QQplot + histogram
# resid.Data <- residuals(model.Data)
# hist(resid.Data) # This should be roughly normal
# qqnorm(resid.Data) # This should be decently linear
# shapiro.test(resid.Data) # This should have p-value > 0.05, as a significant result would mean normality is violated!
# Independence of Observations: We know they're independent, we took them!

# But what's the meaningful comparisons? Check with Tukey's HSD
# TukeyHSD(model.Data) # If any CI excludes 0, the p adj is significant. Most comparisons between Sludge and Rumen will be.
# Note that TukeyHSD() only works if you use aov(). If you use lm(), you need to use emmeans()  
# May need to use a method of planned compairisons instead?

# BUT WHAT IF THE DATA IS UNBALANCED? Like when we account for NC and PC, or when we accept the issues with NA data?
# Type I Sum of Squares: build up tests sequentually. Default method for anova() command. 
# mod <- lm(response~factorA+factorB+factorA:factorB,data)
# anova(mod)
# Problem is, Type I assumes the first factor (A) has some kind of primacy over the second (B); swapping them changes the result!
# For our data, inoculum may well count as being more important, but idk.
# Type II Sum of Squares: easier to interpret but harder to set up. Its like type III but uses the marginality principle to ensure it never removes a lower-order term if it has a higher-order term.
# The Anova() command -- not the anova() command -- from the Car package does this
# mod <- lm(response~factorA*factorB,data)
# Anova(mod,type=2)
# Type III Sum of Squares: Test for each effect by just eliminating it from the null model.
# The Anova() command -- not the anova() command -- from the Car package does this
# mod <- lm(response~factorA*factorB,data)
# Anova(mod,type=3)
# Problem is, this sometimes leads to the conclusion that the interaction is meaningful without one of the main effects, which is kinda bizarre.
# Also, this is *contrast dependent*, and R defaults to treatment contrasts! 
# You also need to modify etaSquared
# etaSquared(mod, type=2, anova=TRUE)
# total eta squared won't add up all the way because we can't fully attribute the variance here.

### Hydrolysis Rate khyd ###

k.list <- as.numeric(c(k.1.04,NA,k.1.06,k.1.07,k.1.08,k.1.09,k.1.10,k.1.11,k.1.12,
                       k.2.01,k.2.02,k.2.03,k.2.04,k.2.05,k.2.06,k.2.07,k.2.08,k.2.09))
k.inoculum <- c("Sludge","Sludge","Sludge","Sludge","Sludge","Sludge","Sludge","Sludge","Sludge",
                "Rumen","Rumen","Rumen","Rumen","Rumen","Rumen","Rumen","Rumen","Rumen")
k.aeration <- c("MA400","MA400","MA400","MA425","MA425","MA425","ANA","ANA","ANA",
                "MA400","MA400","MA400","MA425","MA425","MA425","ANA","ANA","ANA")

Data.Rxtr.khyd <- as.data.frame(cbind(k.inoculum,k.aeration,k.list))
colnames(Data.Rxtr.khyd) <- c("Inoculum","Aeration","khyd")
Data.Rxtr.khyd$khyd <- as.double(Data.Rxtr.khyd$khyd)
Data.Rxtr.khyd <- na.omit(Data.Rxtr.khyd)
xtabs(~ Inoculum+Aeration,Data.Rxtr.khyd)
# Yep, unbalanced. No NC or PC, no NA.
aggregate(khyd~Inoculum+Aeration,Data.Rxtr.khyd,mean) # Just check the mean for each combo
aggregate(khyd~Inoculum+Aeration,Data.Rxtr.khyd,sd) # Just check the SD for each combo
# We'll use a Type II Sum of Squares Two-Factor ANOVA since it's unbalanced

model.khyd <- lm(khyd~Inoculum*Aeration,Data.Rxtr.khyd) # Make a linear model
Anova.khyd <- Anova(model.khyd,type=2) # Make an Anova table
Anova.khyd # Show the ANOVA table!
# We have very significant Inoculum effect
es.khyd <- etaSquared(model.khyd,type=2,anova=TRUE) # Effect Size. eta.sq is %, the remaining % is from residuals. The partials control for the other variables. See p. 514
# total eta squared won't add up all the way because we can't fully attribute the variance here.
es.khyd # Honestly, this makes the Anova command a bit unnecessary but whatever
# Since we have no interactions, we should use effects with a * term but a model that only has +, to eliminate interaction effects
model.khyd.NI <- lm(khyd~Inoculum+Aeration,Data.Rxtr.khyd) # Make a linear model
eff.khyd.NI <- effect(term="Inoculum*Aeration",mod=model.khyd.NI)
summary(eff.khyd.NI) # effect here gives us the sample means and 95% confidence limits! ASSUMING HOMOGENITY OF VARIANCE UNDER ANOVA

# To Check Assumptions
# Homogenity of Variance: Levene Test
leveneTest(model.khyd) # Must use a saturated model, meaning you need interaction effects. You gotta use a * formula, not ++: because of how leveneTest works!
# As long as it spits out an insignificant Pr(>F) value (>0.05) you can assume homogeneity of variance isn't violated.
# Normality of Residuals: shapiro-wilks test & QQplot + histogram
resid.khyd <- residuals(model.khyd)
hist(resid.khyd) # This should be roughly normal
qqnorm(resid.khyd) # This should be decently linear
shapiro.test(resid.khyd) # This should have p-value > 0.05, as a significant result would mean normality is violated!
# Independence of Observations: We know they're independent, we took them!

# But what's the meaningful comparisons? Check with Tukey's HSD
pairs(emmeans(model.khyd, ~ Inoculum), adjust="tukey") # Just inoculum.
pairs(emmeans(model.khyd, ~ Aeration), adjust="tukey") # Just aeration.
pairs(emmeans(model.khyd, ~ Inoculum:Aeration), adjust="tukey") # Interaction.

#### Copy-Pasted Save of old pCOD nls regressions ####
# EX1 MA400
C0.1.MA400 <- pCOD.1.MA400$Ave[1]
C.1.MA400 <- pCOD.1.MA400$Ave[nrow(pCOD.1.MA400)]
t.1.MA400 <- pCOD.1.MA400$Day[nrow(pCOD.1.MA400)]-pCOD.1.MA400$Day[1]
kguess.1.MA400 <- log(C.1.MA400/C0.1.MA400)/(-t.1.MA400)

m.1.MA400 <- nls(C~C0*exp(-k*t),data=list(C=pCOD.1.MA400$Ave,t=pCOD.1.MA400$Day,C0=C0.1.MA400),start=list(k=kguess.1.MA400))
cor(pCOD.1.MA400$Ave,predict(m.1.MA400))
summary(m.1.MA400)
k.1.MA400 <- as.numeric(coef(m.1.MA400))

# EX1 MA425
C0.1.MA425 <- pCOD.1.MA425$Ave[1]
C.1.MA425 <- pCOD.1.MA425$Ave[nrow(pCOD.1.MA425)]
t.1.MA425 <- pCOD.1.MA425$Day[nrow(pCOD.1.MA425)]-pCOD.1.MA425$Day[1]
kguess.1.MA425 <- log(C.1.MA425/C0.1.MA425)/(-t.1.MA425)

m.1.MA425 <- nls(C~C0*exp(-k*t),data=list(C=pCOD.1.MA425$Ave,t=pCOD.1.MA425$Day,C0=C0.1.MA425),start=list(k=kguess.1.MA425))
cor(pCOD.1.MA425$Ave,predict(m.1.MA425))
summary(m.1.MA425)
k.1.MA425 <- as.numeric(coef(m.1.MA425))

# EX1 ANA
C0.1.ANA <- pCOD.1.ANA$Ave[1]
C.1.ANA <- pCOD.1.ANA$Ave[nrow(pCOD.1.ANA)]
t.1.ANA <- pCOD.1.ANA$Day[nrow(pCOD.1.ANA)]-pCOD.1.ANA$Day[1]
kguess.1.ANA <- log(C.1.ANA/C0.1.ANA)/(-t.1.ANA)

m.1.ANA <- nls(C~C0*exp(-k*t),data=list(C=pCOD.1.ANA$Ave,t=pCOD.1.ANA$Day,C0=C0.1.ANA),start=list(k=kguess.1.ANA))
cor(pCOD.1.ANA$Ave,predict(m.1.ANA))
summary(m.1.ANA)
k.1.ANA <- as.numeric(coef(m.1.ANA))



# EX2 MA400
C0.2.MA400 <- pCOD.2.MA400$Ave[1]
C.2.MA400 <- pCOD.2.MA400$Ave[nrow(pCOD.2.MA400)]
t.2.MA400 <- pCOD.2.MA400$Day[nrow(pCOD.2.MA400)]-pCOD.2.MA400$Day[1]
kguess.2.MA400 <- log(C.2.MA400/C0.2.MA400)/(-t.2.MA400)

m.2.MA400 <- nls(C~C0*exp(-k*t),data=list(C=pCOD.2.MA400$Ave,t=pCOD.2.MA400$Day,C0=C0.2.MA400),start=list(k=kguess.2.MA400))
cor(pCOD.2.MA400$Ave,predict(m.2.MA400))
summary(m.2.MA400)
k.2.MA400 <- as.numeric(coef(m.2.MA400))

# EX2 MA425
C0.2.MA425 <- pCOD.2.MA425$Ave[1]
C.2.MA425 <- pCOD.2.MA425$Ave[nrow(pCOD.2.MA425)]
t.2.MA425 <- pCOD.2.MA425$Day[nrow(pCOD.2.MA425)]-pCOD.2.MA425$Day[1]
kguess.2.MA425 <- log(C.2.MA425/C0.2.MA425)/(-t.2.MA425)

m.2.MA425 <- nls(C~C0*exp(-k*t),data=list(C=pCOD.2.MA425$Ave,t=pCOD.2.MA425$Day,C0=C0.2.MA425),start=list(k=kguess.2.MA425))
cor(pCOD.2.MA425$Ave,predict(m.2.MA425))
summary(m.2.MA425)
k.2.MA425 <- as.numeric(coef(m.2.MA425))

# EX2 ANA
C0.2.ANA <- pCOD.2.ANA$Ave[1]
C.2.ANA <- pCOD.2.ANA$Ave[nrow(pCOD.2.ANA)]
t.2.ANA <- pCOD.2.ANA$Day[nrow(pCOD.2.ANA)]-pCOD.2.ANA$Day[1]
kguess.2.ANA <- log(C.2.ANA/C0.2.ANA)/(-t.2.ANA)

m.2.ANA <- nls(C~C0*exp(-k*t),data=list(C=pCOD.2.ANA$Ave,t=pCOD.2.ANA$Day,C0=C0.2.ANA),start=list(k=kguess.2.ANA))
cor(pCOD.2.ANA$Ave,predict(m.2.ANA))
summary(m.2.ANA)
k.2.ANA <- as.numeric(coef(m.2.ANA))


# Graph pCOD
par(mfrow=c(2,3),mar = c(4.1, 4.1, 2.1, 1.1))
# EX1 MA400
plot(x=pCOD.1.MA400$Day,pCOD.1.MA400$Ave,
     col="red",type="n",
     main="A: Sludge MA400 pCOD",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,37500),xlim=c(0,11))
errbar(x=pCOD.1.MA400$Day,pCOD.1.MA400$Ave,
       yplus=pCOD.1.MA400$Ave+pCOD.1.MA400$SD,
       yminus=pCOD.1.MA400$Ave-pCOD.1.MA400$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1
       ,errbar.col="red",col="red")
lines(pCOD.1.MA400$Day,predict(m.1.MA400),lty=2,col="red",lwd=2)


# EX1 MA425
plot(x=pCOD.1.MA425$Day,pCOD.1.MA425$Ave,
     col="dodgerblue",type="n",
     main="B: Sludge MA425 pCOD",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,37500),xlim=c(0,11))
errbar(x=pCOD.1.MA425$Day,pCOD.1.MA425$Ave,
       yplus=pCOD.1.MA425$Ave+pCOD.1.MA425$SD,
       yminus=pCOD.1.MA425$Ave-pCOD.1.MA425$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1
       ,errbar.col="dodgerblue",col="dodgerblue")
lines(pCOD.1.MA425$Day,predict(m.1.MA425),lty=2,col="dodgerblue",lwd=2)

# EX1 ANA
plot(x=pCOD.1.ANA$Day,pCOD.1.ANA$Ave,
     col="gold",type="n",
     main="C: Sludge ANA pCOD",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,37500),xlim=c(0,11))
errbar(x=pCOD.1.ANA$Day,pCOD.1.ANA$Ave,
       yplus=pCOD.1.ANA$Ave+pCOD.1.ANA$SD,
       yminus=pCOD.1.ANA$Ave-pCOD.1.ANA$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1
       ,errbar.col="gold",col="gold")
lines(pCOD.1.ANA$Day,predict(m.1.ANA),lty=2,col="gold",lwd=2)


# EX2 MA400
plot(x=pCOD.2.MA400$Day,pCOD.2.MA400$Ave,
     col="red",type="n",
     main="D: Rumen MA400 pCOD",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,50000),xlim=c(0,11))
errbar(x=pCOD.2.MA400$Day,pCOD.2.MA400$Ave,
       yplus=pCOD.2.MA400$Ave+pCOD.2.MA400$SD,
       yminus=pCOD.2.MA400$Ave-pCOD.2.MA400$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="red",col="red")
lines(pCOD.2.MA400$Day,predict(m.2.MA400),lty=2,col="red",lwd=2)


# EX2 MA425
plot(x=pCOD.2.MA425$Day,pCOD.2.MA425$Ave,
     col="dodgerblue",type="n",
     main="E: Rumen MA425 pCOD",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,50000),xlim=c(0,11))
errbar(x=pCOD.2.MA425$Day,pCOD.2.MA425$Ave,
       yplus=pCOD.2.MA425$Ave+pCOD.2.MA425$SD,
       yminus=pCOD.2.MA425$Ave-pCOD.2.MA425$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="dodgerblue",col="dodgerblue")
lines(pCOD.2.MA425$Day,predict(m.2.MA425),lty=2,col="dodgerblue",lwd=2)

# EX2 ANA
plot(x=pCOD.2.ANA$Day,pCOD.2.ANA$Ave,
     col="gold",type="n",
     main="F: Rumen ANA pCOD",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     ylim=c(0,50000),xlim=c(0,11))
errbar(x=pCOD.2.ANA$Day,pCOD.2.ANA$Ave,
       yplus=pCOD.2.ANA$Ave+pCOD.2.ANA$SD,
       yminus=pCOD.2.ANA$Ave-pCOD.2.ANA$SD,
       add=T,pch=1,cap=0.05,lwd=2,lty=1,
       errbar.col="gold",col="gold")
lines(pCOD.2.ANA$Day,predict(m.2.ANA),lty=2,col="gold",lwd=2)


# Okay, so since we're comparing 6 means, we can't do an ANOVA with itneractions (you get NaN errors). So we instead need to make a confidence interval graph.
# ANOVA without interactions, just to be safe
k.condition.list <- as.numeric(c(k.1.MA400,k.1.MA425,k.1.ANA,k.2.MA400,k.2.MA425,k.2.ANA))
k.condition.inoculum <- c("Sludge","Sludge","Sludge","Rumen","Rumen","Rumen")
k.condition.aeration <- c("MA400","MA425","ANA","MA400","MA425","ANA")

Data.khyd <- as.data.frame(cbind(k.condition.inoculum,k.condition.aeration,k.condition.list))
colnames(Data.khyd) <- c("Inoculum","Aeration","khyd") # I called this khyd before I did extent analysis below, it should be rpCOD. Going back through and fixing all references to it would take a long time.
Data.khyd$khyd <- as.double(Data.khyd$khyd)

# To perform two-factor ANOVA, you could do this:
model.Data.khyd <- aov(khyd~Inoculum+Aeration,Data.khyd) # Two-Factor ANOVA without interaction
summary(model.Data.khyd) # Show the ANOVA table!
etaSquared(model.Data.khyd) # Effect Size. eta.sq is %, the remaining % is from residuals. The partials control for the other variables. See p. 514
eff.Data.khyd <- effect(term="Inoculum*Aeration",mod=model.Data.khyd)
summary(eff.Data.khyd) # effect here gives us the sample means and 95% confidence limits! ASSUMING HOMOGENITY OF VARIANCE UNDER ANOVA
# Also, if we have no interactions, we should use effects with a * term but a model that only has +, to eliminate interaction effects

# To Check Assumptions
# Homogenity of Variance: Levene Test
model.Data.khyd.INTERACTION <- aov(khyd~Inoculum*Aeration,Data.khyd) # Two-Factor ANOVA without interaction
leveneTest(model.Data.khyd.INTERACTION) # Must use a saturated model, meaning you need interaction effects. You gotta use a * formula, not ++: because of how leveneTest works!
# As long as it spits out an insignificant Pr(>F) value (>0.05) you can assume homogeneity of variance isn't violated.
# Normality of Residuals: shapiro-wilks test & QQplot + histogram
resid.Data.khyd <- residuals(model.Data.khyd)
hist(resid.Data.khyd) # This should be roughly normal
qqnorm(resid.Data.khyd) # This should be decently linear
shapiro.test(resid.Data.khyd) # This should have p-value > 0.05, as a significant result would mean normality is violated!
# Independence of Observations: We know they're independent, we took them!
# We cannot use the central limit theorem because our sample mean is not particularly large. Also, we want the CI for the *hydrolysis rates* which are derived from nonlinear regressions. Those have standard errors, is that what we want?

# I think we can use a t-confidence interval, Xbar +/- t_alpha/2,n-1 *s/sqrt(n).
# We have n, t_alpha/2,n-1 can be calculated, xbar and s, or the sample mean and sample standard deviation or standard error of the mean are the estimate and std. error given from the nls model.
# We can also do welch's t-test to compare each set of means, and use Benjamin Hochberg procedure.

# EX1 MA400
N.1.MA400 <- nrow(pCOD.1.MA400)
df.1.MA400 <- N.1.MA400-1
talpha2.1.MA400 <- qt(p=.975,df=df.1.MA400)
summary.1.MA400 <- summary(m.1.MA400)
SEM.1.MA400 <- summary.1.MA400$coefficients[2] # This is the standard error of the mean, or the sample standard error. This is ALREADY the standard deviation divided by the square root of N!
CI95.1.MA400 <- talpha2.1.MA400*SEM.1.MA400/sqrt(nrow(pCOD.1.MA400))

# EX1 MA425
N.1.MA425<- nrow(pCOD.1.MA425)
df.1.MA425 <- N.1.MA425-1
talpha2.1.MA425 <- qt(p=.975,df=df.1.MA425)
summary.1.MA425 <- summary(m.1.MA425)
SEM.1.MA425 <- summary.1.MA425$coefficients[2]
CI95.1.MA425 <- talpha2.1.MA425*SEM.1.MA425/sqrt(nrow(pCOD.1.MA425))

# EX1 ANA
N.1.ANA <- nrow(pCOD.1.ANA)
df.1.ANA <- N.1.ANA-1
talpha2.1.ANA <- qt(p=.975,df=df.1.ANA)
summary.1.ANA <- summary(m.1.ANA)
SEM.1.ANA <- summary.1.ANA$coefficients[2]
CI95.1.ANA <- talpha2.1.ANA*SEM.1.ANA/sqrt(nrow(pCOD.1.ANA))


# EX2 MA400
N.2.MA400 <- nrow(pCOD.2.MA400)
df.2.MA400 <- N.2.MA400-1
talpha2.2.MA400 <- qt(p=.975,df=df.2.MA400)
summary.2.MA400 <- summary(m.2.MA400)
SEM.2.MA400 <- summary.2.MA400$coefficients[2]
CI95.2.MA400 <- talpha2.2.MA400*SEM.2.MA400/sqrt(nrow(pCOD.2.MA400))

# EX2 MA425
N.2.MA425 <- nrow(pCOD.2.MA425)
df.2.MA425 <- N.2.MA425-1
talpha2.2.MA425 <- qt(p=.975,df=df.2.MA425)
summary.2.MA425 <- summary(m.2.MA425)
SEM.2.MA425 <- summary.2.MA425$coefficients[2]
CI95.2.MA425 <- talpha2.2.MA425*SEM.2.MA425/sqrt(nrow(pCOD.2.MA425))

# EX2 ANA
N.2.ANA <- nrow(pCOD.2.ANA)
df.2.ANA <- N.2.ANA-1
talpha2.2.ANA <- qt(p=.975,df=df.2.ANA)
summary.2.ANA <- summary(m.2.ANA)
SEM.2.ANA <- summary.2.ANA$coefficients[2]
CI95.2.ANA <- talpha2.2.ANA*SEM.2.ANA/sqrt(nrow(pCOD.2.ANA))


# Now, because we just have the estimated "means" (khyd rates), df, and SEs, not the raw data, we have to manually calculate this.
# If we had the raw data, we could just do an ANOVA.

# Within Experiment 1
# 1.MA400 - 1.MA425
SE_1.MA400_1.MA425 <- ((SEM.1.MA400^2)+(SEM.1.MA425^2))^(1/2)
t.stat_1.MA400_1.MA425 <- (k.1.MA400-k.1.MA425)/SE_1.MA400_1.MA425
df_1.MA400_1.MA425 <- ((SEM.1.MA400+SEM.1.MA425)^2)/((SEM.1.MA400^2)/(df.1.MA400)+(SEM.1.MA425^2)/(df.1.MA425))
p_1.MA400_1.MA425 <- pt(q=t.stat_1.MA400_1.MA425,df=df_1.MA400_1.MA425)

# 1.MA400 - 1.ANA
SE_1.MA400_1.ANA <- ((SEM.1.MA400^2)+(SEM.1.ANA^2))^(1/2)
t.stat_1.MA400_1.ANA <- (k.1.MA400-k.1.ANA)/SE_1.MA400_1.ANA
df_1.MA400_1.ANA <- ((SEM.1.MA400+SEM.1.ANA)^2)/((SEM.1.MA400^2)/(df.1.MA400)+(SEM.1.ANA^2)/(df.1.ANA))
p_1.MA400_1.ANA <- pt(q=t.stat_1.MA400_1.ANA,df=df_1.MA400_1.ANA)

# 1.MA425 - 1.ANA
SE_1.MA425_1.ANA <- ((SEM.1.MA425^2)+(SEM.1.ANA^2))^(1/2)
t.stat_1.MA425_1.ANA <- (k.1.MA425-k.1.ANA)/SE_1.MA425_1.ANA
df_1.MA425_1.ANA <- ((SEM.1.MA425+SEM.1.ANA)^2)/((SEM.1.MA425^2)/(df.1.MA425)+(SEM.1.ANA^2)/(df.1.ANA))
p_1.MA425_1.ANA <- pt(q=t.stat_1.MA425_1.ANA,df=df_1.MA425_1.ANA)


# Within Experiment 2
# 2.MA400 - 2.MA425
SE_2.MA400_2.MA425 <- ((SEM.2.MA400^2)+(SEM.2.MA425^2))^(1/2)
t.stat_2.MA400_2.MA425 <- (k.2.MA400-k.2.MA425)/SE_2.MA400_2.MA425
df_2.MA400_2.MA425 <- ((SEM.2.MA400+SEM.2.MA425)^2)/((SEM.2.MA400^2)/(df.2.MA400)+(SEM.2.MA425^2)/(df.2.MA425))
p_2.MA400_2.MA425 <- pt(q=t.stat_2.MA400_2.MA425,df=df_2.MA400_2.MA425)

# 2.MA400 - 2.ANA
SE_2.MA400_2.ANA <- ((SEM.2.MA400^2)+(SEM.2.ANA^2))^(1/2)
t.stat_2.MA400_2.ANA <- (k.2.MA400-k.2.ANA)/SE_2.MA400_2.ANA
df_2.MA400_2.ANA <- ((SEM.2.MA400+SEM.2.ANA)^2)/((SEM.2.MA400^2)/(df.2.MA400)+(SEM.2.ANA^2)/(df.2.ANA))
p_2.MA400_2.ANA <- pt(q=t.stat_2.MA400_2.ANA,df=df_2.MA400_2.ANA)

# 2.MA425 - 2.ANA
SE_2.MA425_2.ANA <- ((SEM.2.MA425^2)+(SEM.2.ANA^2))^(1/2)
t.stat_2.MA425_2.ANA <- (k.2.MA425-k.2.ANA)/SE_2.MA425_2.ANA
df_2.MA425_2.ANA <- ((SEM.2.MA425+SEM.2.ANA)^2)/((SEM.2.MA425^2)/(df.2.MA425)+(SEM.2.ANA^2)/(df.2.ANA))
p_2.MA425_2.ANA <- pt(q=t.stat_2.MA425_2.ANA,df=df_2.MA425_2.ANA)


# Between experiments 1 and 2
# 1.MA400 - 2.MA400
SE_1.MA400_2.MA400 <- ((SEM.1.MA400^2)+(SEM.2.MA400^2))^(1/2)
t.stat_1.MA400_2.MA400 <- (k.1.MA400-k.2.MA400)/SE_1.MA400_2.MA400
df_1.MA400_2.MA400 <- ((SEM.1.MA400+SEM.2.MA400)^2)/((SEM.1.MA400^2)/(df.1.MA400)+(SEM.2.MA400^2)/(df.2.MA400))
p_1.MA400_2.MA400 <- pt(q=t.stat_1.MA400_2.MA400,df=df_1.MA400_2.MA400)

# 1.MA400 - 2.MA425
SE_1.MA400_2.MA425 <- ((SEM.1.MA400^2)+(SEM.2.MA425^2))^(1/2)
t.stat_1.MA400_2.MA425 <- (k.1.MA400-k.2.MA425)/SE_1.MA400_2.MA425
df_1.MA400_2.MA425 <- ((SEM.1.MA400+SEM.2.MA425)^2)/((SEM.1.MA400^2)/(df.1.MA400)+(SEM.2.MA425^2)/(df.2.MA425))
p_1.MA400_2.MA425 <- pt(q=t.stat_1.MA400_2.MA425,df=df_1.MA400_2.MA425)

# 1.MA400 - 2.ANA
SE_1.MA400_2.ANA <- ((SEM.1.MA400^2)+(SEM.2.ANA^2))^(1/2)
t.stat_1.MA400_2.ANA <- (k.1.MA400-k.2.ANA)/SE_1.MA400_2.ANA
df_1.MA400_2.ANA <- ((SEM.1.MA400+SEM.2.ANA)^2)/((SEM.1.MA400^2)/(df.1.MA400)+(SEM.2.ANA^2)/(df.2.ANA))
p_1.MA400_2.ANA <- pt(q=t.stat_1.MA400_2.ANA,df=df_1.MA400_2.ANA)

# 1.MA425 - 2.MA400
SE_1.MA425_2.MA400 <- ((SEM.1.MA425^2)+(SEM.2.MA400^2))^(1/2)
t.stat_1.MA425_2.MA400 <- (k.1.MA425-k.2.MA400)/SE_1.MA425_2.MA400
df_1.MA425_2.MA400 <- ((SEM.1.MA425+SEM.2.MA400)^2)/((SEM.1.MA425^2)/(df.1.MA425)+(SEM.2.MA400^2)/(df.2.MA400))
p_1.MA425_2.MA400 <- pt(q=t.stat_1.MA425_2.MA400,df=df_1.MA425_2.MA400)

# 1.MA425 - 2.MA425
SE_1.MA425_2.MA425 <- ((SEM.1.MA425^2)+(SEM.2.MA425^2))^(1/2)
t.stat_1.MA425_2.MA425 <- (k.1.MA425-k.2.MA425)/SE_1.MA425_2.MA425
df_1.MA425_2.MA425 <- ((SEM.1.MA425+SEM.2.MA425)^2)/((SEM.1.MA425^2)/(df.1.MA425)+(SEM.2.MA425^2)/(df.2.MA425))
p_1.MA425_2.MA425 <- pt(q=t.stat_1.MA425_2.MA425,df=df_1.MA425_2.MA425)

# 1.MA425 - 2.ANA
SE_1.MA425_2.ANA <- ((SEM.1.MA425^2)+(SEM.2.ANA^2))^(1/2)
t.stat_1.MA425_2.ANA <- (k.1.MA425-k.2.ANA)/SE_1.MA425_2.ANA
df_1.MA425_2.ANA <- ((SEM.1.MA425+SEM.2.ANA)^2)/((SEM.1.MA425^2)/(df.1.MA425)+(SEM.2.ANA^2)/(df.2.ANA))
p_1.MA425_2.ANA <- pt(q=t.stat_1.MA425_2.ANA,df=df_1.MA425_2.ANA)

# 1.ANA - 2.MA400
SE_1.ANA_2.MA400 <- ((SEM.1.ANA^2)+(SEM.2.MA400^2))^(1/2)
t.stat_1.ANA_2.MA400 <- (k.1.ANA-k.2.MA400)/SE_1.ANA_2.MA400
df_1.ANA_2.MA400 <- ((SEM.1.ANA+SEM.2.MA400)^2)/((SEM.1.ANA^2)/(df.1.ANA)+(SEM.2.MA400^2)/(df.2.MA400))
p_1.ANA_2.MA400 <- pt(q=t.stat_1.ANA_2.MA400,df=df_1.ANA_2.MA400)

# 1.ANA - 2.MA425
SE_1.ANA_2.MA425 <- ((SEM.1.ANA^2)+(SEM.2.MA425^2))^(1/2)
t.stat_1.ANA_2.MA425 <- (k.1.ANA-k.2.MA425)/SE_1.ANA_2.MA425
df_1.ANA_2.MA425 <- ((SEM.1.ANA+SEM.2.MA425)^2)/((SEM.1.ANA^2)/(df.1.ANA)+(SEM.2.MA425^2)/(df.2.MA425))
p_1.ANA_2.MA425 <- pt(q=t.stat_1.ANA_2.MA425,df=df_1.ANA_2.MA425)

# 1.ANA - 2.ANA
SE_1.ANA_2.ANA <- ((SEM.1.ANA^2)+(SEM.2.ANA^2))^(1/2)
t.stat_1.ANA_2.ANA <- (k.1.ANA-k.2.ANA)/SE_1.ANA_2.ANA
df_1.ANA_2.ANA <- ((SEM.1.ANA+SEM.2.ANA)^2)/((SEM.1.ANA^2)/(df.1.ANA)+(SEM.2.ANA^2)/(df.2.ANA))
p_1.ANA_2.ANA <- pt(q=t.stat_1.ANA_2.ANA,df=df_1.ANA_2.ANA)


Compairison <- c("1.MA400-1.MA425","1.MA400-1.ANA","1.MA425-1.ANA",
                 "2.MA400-2.MA425","2.MA400-2.ANA","2.MA425-2.ANA",
                 "1.MA400-2.MA400","1.MA400-2.MA425","1.MA400-2.ANA",
                 "1.MA425-2.MA400","1.MA425-2.MA425","1.MA425-2.ANA",
                 "1.ANA-2.MA400","1.ANA-2.MA425","1.ANA-2.ANA")
p.value <- c(p_1.MA400_1.MA425,p_1.MA400_1.ANA,p_1.MA425_1.ANA,
             p_2.MA400_2.MA425,p_2.MA400_2.ANA,p_2.MA425_2.ANA,
             p_1.MA400_2.MA400,p_1.MA400_2.MA425,p_1.MA400_2.ANA,
             p_1.MA425_2.MA400,p_1.MA425_2.MA425,p_1.MA425_2.ANA,
             p_1.ANA_2.MA400,p_1.ANA_2.MA425,p_1.ANA_2.ANA)
khyd.t.tests <- as.data.frame(cbind(Compairison,p.value))

write.csv(khyd.t.tests, "rpcod t tests.csv")
# So, none of those end up significant.
