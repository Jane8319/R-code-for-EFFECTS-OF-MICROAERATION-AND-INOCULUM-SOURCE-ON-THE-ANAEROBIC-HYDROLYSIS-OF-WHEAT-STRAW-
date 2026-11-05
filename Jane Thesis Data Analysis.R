# Data Analysis from Respirometer

setwd("C:/Users/darkt/OneDrive - Washington State University (email.wsu.edu)/Zhu, Kuang's files - Kuang Lab Shared Folder/data/Full Test")
# install.packages("lsr")
library(openxlsx)
library(lsr)
library(effects)
library(car)
library(emmeans)
library(multcomp)


#### RAW RESPIROMETER DATA ####

# Extract just the respirometer data
Data.Respirometer.EX1 <- read.csv("Experiment 1 (Sludge)/Experiment 1 Raw Data for R/Experiment 1 Respirometer Corrected.csv")
Data.Respirometer.EX1$Timestamp <- openxlsx::convertToDateTime(Data.Respirometer.EX1$Timestamp, origin = "1899-12-30")

Data.Respirometer.EX2 <- read.csv("Experiment 2 (Rumen)/Experiment 2 Raw Data for R/Experiment 2 Respirometer Corrected.csv")
Data.Respirometer.EX2$Timestamp <- openxlsx::convertToDateTime(Data.Respirometer.EX2$Timestamp, origin = "1899-12-30")

# Now extract and average by condition
Gas.Production.EX1.PC <-data.frame(Data.Respirometer.EX1$V1,Data.Respirometer.EX1$V2,Data.Respirometer.EX1$V3)
Gas.Production.EX1.PC <-data.frame(rowMeans(Gas.Production.EX1.PC))

Gas.Production.EX1.MA400 <-data.frame(Data.Respirometer.EX1$V4,Data.Respirometer.EX1$V6)
# No V5 because it's an outlier due to excessive O2 dosing
Gas.Production.EX1.MA400 <-data.frame(rowMeans(Gas.Production.EX1.MA400))

Gas.Production.EX1.MA425 <-data.frame(Data.Respirometer.EX1$V7,Data.Respirometer.EX1$V8,Data.Respirometer.EX1$V9)
Gas.Production.EX1.MA425 <-data.frame(rowMeans(Gas.Production.EX1.MA425))

Gas.Production.EX1.ANA <-data.frame(Data.Respirometer.EX1$V10,Data.Respirometer.EX1$V12)
# No V11 because it's an outlier due to leaks
Gas.Production.EX1.ANA <-data.frame(rowMeans(Gas.Production.EX1.ANA))

Gas.Production.EX1.NC <-data.frame(Data.Respirometer.EX1$V13,Data.Respirometer.EX1$V14,Data.Respirometer.EX1$V15)
Gas.Production.EX1.NC <-data.frame(rowMeans(Gas.Production.EX1.NC))

Gas.Production.EX1 <- data.frame(Gas.Production.EX1.PC,Gas.Production.EX1.MA400,
                                 Gas.Production.EX1.MA425,Gas.Production.EX1.ANA,
                                 Gas.Production.EX1.NC)

# Now for experiment 2
Gas.Production.EX2.MA400 <-data.frame(Data.Respirometer.EX2$V1,Data.Respirometer.EX2$V2)
# Reactor 3 had a leak
# Reactor 2 leaks after row 562:
Gas.Production.EX2.MA400[563:942,2] <- NA
Gas.Production.EX2.MA400 <-data.frame(rowMeans(Gas.Production.EX2.MA400,na.rm=TRUE))
# But removing that segment of Reactor 2 causes a little jump in the data, we can smooth that out nicely:
Gas.Production.EX2.MA400[563:942,] <- Gas.Production.EX2.MA400[563:942,] - (Gas.Production.EX2.MA400[563,]-Gas.Production.EX2.MA400[562,])

Gas.Production.EX2.MA425 <-data.frame(Data.Respirometer.EX2$V4,Data.Respirometer.EX2$V5,Data.Respirometer.EX2$V6)
Gas.Production.EX2.MA425 <-data.frame(rowMeans(Gas.Production.EX2.MA425))

Gas.Production.EX2.ANA <-data.frame(Data.Respirometer.EX2$V7,Data.Respirometer.EX2$V8)
# Reactor 9 had a leak
Gas.Production.EX2.ANA <-data.frame(rowMeans(Gas.Production.EX2.ANA))

Gas.Production.EX2.NC <-data.frame(Data.Respirometer.EX2$V10,Data.Respirometer.EX2$V11)
# Reactor 11 had a leak
Gas.Production.EX2.NC <-data.frame(rowMeans(Gas.Production.EX2.NC))

Gas.Production.EX2 <- data.frame(Gas.Production.EX2.MA400,Gas.Production.EX2.MA425,
                                 Gas.Production.EX2.ANA,Gas.Production.EX2.NC)

# Add timestamps
Gas.Production.EX1 <- data.frame(Data.Respirometer.EX1$Timestamp,Gas.Production.EX1)
Gas.Production.EX2 <- data.frame(Data.Respirometer.EX2$Timestamp,Gas.Production.EX2)

# Add column names
colnames(Gas.Production.EX1) <- c("Timestamp","PC","MA400","MA425","ANA","NC")
colnames(Gas.Production.EX2) <- c("Timestamp","MA400","MA425","ANA","NC")

# Create graphs of gas volume and flow rate
par(mfrow = c(1, 2),mar = c(9.1, 4.1, 4.1, 2.1))
# Left plot is experiment 1
plot(x=Gas.Production.EX1$Timestamp,y=Gas.Production.EX1$ANA,
     col="gold",
     lwd=2,lty=1,main="Sludge Gas Collected Volume",
     xlab="Time (d)",ylab="Gas Volume (NmL)",
     type='l', ylim=c(0,2600),xaxt="n")
lines(x=Gas.Production.EX1$Timestamp,y=Gas.Production.EX1$MA400,
      col="red",lwd=2,lty=3)
lines(x=Gas.Production.EX1$Timestamp,y=Gas.Production.EX1$MA425,
      col="dodgerblue",lwd=2,lty=2)
lines(x=Gas.Production.EX1$Timestamp,y=Gas.Production.EX1$NC,
      col="green",lwd=2,lty=4)
lines(x=Gas.Production.EX1$Timestamp,y=Gas.Production.EX1$PC,
      col="orchid",lwd=2,lty=5)
#legend(x="topleft",inset=c(0,0),legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic","Negative Control","Positive Control"),lty=c(1,2,3,4,5),col=c("red","gold","green","dodgerblue","orchid"),title="Experiment 1 Conditions",title.font=2,lwd=2,ncol=1,xpd=TRUE)
axis(1, at = c(Gas.Production.EX1[40,1],Gas.Production.EX1[136,1],
               Gas.Production.EX1[232,1],Gas.Production.EX1[328,1],
               Gas.Production.EX1[424,1],Gas.Production.EX1[520,1],
               Gas.Production.EX1[616,1],Gas.Production.EX1[712,1],
               Gas.Production.EX1[808,1],Gas.Production.EX1[904,1]),
     labels = c("1","2", "3","4","5","6","7","8","9","10"))
# And the right plot is experiment 2
plot(x=Gas.Production.EX2$Timestamp,y=Gas.Production.EX2$ANA,
     col="gold",
     lwd=2,lty=1,main="Rumen Gas Collected Volume",
     xlab="Time (d)",ylab="Gas Volume (NmL)",
     type='l', ylim=c(0,700),xaxt="n")
lines(x=Gas.Production.EX2$Timestamp,y=Gas.Production.EX2$MA400,
      col="red",lwd=2,lty=3)
lines(x=Gas.Production.EX2$Timestamp,y=Gas.Production.EX2$MA425,
      col="dodgerblue",lwd=2,lty=2)
lines(x=Gas.Production.EX2$Timestamp,y=Gas.Production.EX2$NC,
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

legend(x="bottom",inset=c(0,-0.7),
       legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic",
                "Negative Control","Positive Control"),
       lty=c(3,2,1,4,5),col=c("red","dodgerblue","gold","green","orchid"),,
       title="Reactor Conditions",title.font=2,lwd=2,ncol=3,xpd=TRUE,bty = "n")


# And make a graph without MA400 and MA425


# Create graphs of gas volume and flow rate
par(mfrow = c(1, 2),mar = c(9.1, 4.1, 4.1, 2.1))
# Left plot is experiment 1
plot(x=Gas.Production.EX1$Timestamp,y=Gas.Production.EX1$ANA,
     col="gold",
     lwd=2,lty=1,main="Sludge Gas Production",
     xlab="Time (d)",ylab="Gas Volume (NmL)",
     type='l', ylim=c(0,2600),xaxt="n")
lines(x=Gas.Production.EX1$Timestamp,y=Gas.Production.EX1$NC,
      col="green",lwd=2,lty=4)
lines(x=Gas.Production.EX1$Timestamp,y=Gas.Production.EX1$PC,
      col="orchid",lwd=2,lty=5)
#legend(x="topleft",inset=c(0,0),legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic","Negative Control","Positive Control"),lty=c(1,2,3,4,5),col=c("red","gold","green","dodgerblue","orchid"),title="Experiment 1 Conditions",title.font=2,lwd=2,ncol=1,xpd=TRUE)
axis(1, at = c(Gas.Production.EX1[40,1],Gas.Production.EX1[136,1],
               Gas.Production.EX1[232,1],Gas.Production.EX1[328,1],
               Gas.Production.EX1[424,1],Gas.Production.EX1[520,1],
               Gas.Production.EX1[616,1],Gas.Production.EX1[712,1],
               Gas.Production.EX1[808,1],Gas.Production.EX1[904,1]),
     labels = c("1","2", "3","4","5","6","7","8","9","10"))
# And the right plot is experiment 2
plot(x=Gas.Production.EX2$Timestamp,y=Gas.Production.EX2$ANA,
     col="gold",
     lwd=2,lty=1,main="Rumen Gas Production Volume",
     xlab="Time (d)",ylab="Gas Volume (NmL)",
     type='l', ylim=c(0,700),xaxt="n")
lines(x=Gas.Production.EX2$Timestamp,y=Gas.Production.EX2$NC,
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

legend(x="bottom",inset=c(0,-0.7),
       legend=c("Anaerobic","Negative Control","Positive Control"),
       lty=c(1,4,5),col=c("gold","green","orchid"),,
       title="Reactor Conditions",title.font=2,lwd=2,ncol=3,xpd=TRUE,bty = "n")



#### COD DATA ####

COD <- read.csv("Data For R/DATA COD AVE.csv")


# Day 1 is an outlier for Rumen COD (and pCOD)
COD.2.SCOD <- COD[-6,]
COD.2.COD <- COD.2.SCOD[-2,]


# Create graphs of COD by condition
par(mfrow = c(1, 2),mar = c(9.1, 4.1, 4.1, 2.1))
# Left plot is experiment 1
plot(x=COD$Day,y=COD$COD_1_ANA,
     col="gold",
     lwd=2,lty=1,main="Sludge COD",
     xlab="Experiment Day",ylab="COD (mg O2/L)",
     type='l',ylim=c(0,40000))
lines(x=COD$Day,y=COD$COD_1_MA400,
      col="red",lwd=2,lty=3)
lines(x=COD$Day,y=COD$COD_1_MA425,
      col="dodgerblue",lwd=2,lty=2)
#legend(x="topleft",inset=c(0,0),legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic","Negative Control","Positive Control"),lty=c(1,2,3,4,5),col=c("red","gold","green","dodgerblue","orchid"),title="Experiment 1 Conditions",title.font=2,lwd=2,ncol=1,xpd=TRUE)
# And the right plot is experiment 2
plot(x=COD.2.COD$Day,y=COD.2.COD$COD_2_ANA,
     col="gold",
     lwd=2,lty=1,main="Rumen COD",
     xlab="Experiment Day",ylab="COD (mg O2/L)",
     type='l',ylim=c(0,40000))
lines(x=COD.2.COD$Day,y=COD.2.COD$COD_2_MA400,
      col="red",lwd=2,lty=3)
lines(x=COD.2.COD$Day,y=COD.2.COD$COD_2_MA425,
      col="dodgerblue",lwd=2,lty=2)
#legend(x="topleft",inset=c(0,0),legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic","Negative Control"),lty=c(1,2,3,4,5),col=c("red","gold","green","dodgerblue"),title="Experiment 2 Conditions",title.font=2,lwd=2,ncol=1,xpd=TRUE)
# Back to the original graphics device
par(mfrow = c(1, 1))

legend(x="bottom",inset=c(0,-0.7),
       legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic"),
       lty=c(3,2,1),col=c("red","dodgerblue","gold"),
       title="Reactor Conditions",title.font=2,lwd=2,ncol=3,xpd=TRUE,bty = "n")

# Rumen COD day 2 is clearly an outlier and should not be counted. Day 0 is kinda low too.


# Create graphs of SCOD by condition
par(mfrow = c(1, 2),mar = c(9.1, 4.1, 4.1, 2.1))
# Left plot is experiment 1
plot(x=COD$Day,y=COD$SCOD_1_ANA,
     col="gold",
     lwd=2,lty=1,main="Sludge SCOD",
     xlab="Experiment Day",ylab="SCOD (mg O2/L)",
     type='l', ylim=c(0,2000))
lines(x=COD$Day,y=COD$SCOD_1_MA400,
      col="red",lwd=2,lty=3)
lines(x=COD$Day,y=COD$SCOD_1_MA425,
      col="dodgerblue",lwd=2,lty=2)
#legend(x="topleft",inset=c(0,0),legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic","Negative Control","Positive Control"),lty=c(1,2,3,4,5),col=c("red","gold","green","dodgerblue","orchid"),title="Experiment 1 Conditions",title.font=2,lwd=2,ncol=1,xpd=TRUE)
# And the right plot is experiment 2
plot(x=COD.2.SCOD$Day,y=COD.2.SCOD$SCOD_2_ANA,
     col="gold",
     lwd=2,lty=1,main="Rumen SCOD",
     xlab="Experiment Day",ylab="SCOD (mg O2/L)",
     type='l', ylim=c(0,11000))
lines(x=COD.2.SCOD$Day,y=COD.2.SCOD$SCOD_2_MA400,
      col="red",lwd=2,lty=3)
lines(x=COD.2.SCOD$Day,y=COD.2.SCOD$SCOD_2_MA425,
      col="dodgerblue",lwd=2,lty=2)
#legend(x="topleft",inset=c(0,0),legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic","Negative Control"),lty=c(1,2,3,4,5),col=c("red","gold","green","dodgerblue"),title="Experiment 2 Conditions",title.font=2,lwd=2,ncol=1,xpd=TRUE)
# Back to the original graphics device
par(mfrow = c(1, 1))

legend(x="bottom",inset=c(0,-0.7),
       legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic"),
       lty=c(3,2,1),col=c("red","dodgerblue","gold"),
       title="Reactor Conditions",title.font=2,lwd=2,ncol=3,xpd=TRUE,bty = "n")



# Create graphs of pCOD by condition
par(mfrow = c(1, 2),mar = c(9.1, 4.1, 4.1, 2.1))
# Left plot is experiment 1
plot(x=COD$Day,y=COD$pCOD_1_ANA,
     col="gold",
     lwd=2,lty=1,main="Sludge pCOD",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     type='l', ylim=c(0,30000))
lines(x=COD$Day,y=COD$pCOD_1_MA400,
      col="red",lwd=2,lty=3)
lines(x=COD$Day,y=COD$pCOD_1_MA425,
      col="dodgerblue",lwd=2,lty=2)
#legend(x="topleft",inset=c(0,0),legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic","Negative Control","Positive Control"),lty=c(1,2,3,4,5),col=c("red","gold","green","dodgerblue","orchid"),title="Experiment 1 Conditions",title.font=2,lwd=2,ncol=1,xpd=TRUE)
# And the right plot is experiment 2
plot(x=COD.2.COD$Day,y=COD.2.COD$pCOD_2_ANA,
     col="gold",
     lwd=2,lty=1,main="Rumen pCOD",
     xlab="Experiment Day",ylab="pCOD (mg O2/L)",
     type='l', ylim=c(0,40000))
lines(x=COD.2.COD$Day,y=COD.2.COD$pCOD_2_MA400,
      col="red",lwd=2,lty=3)
lines(x=COD.2.COD$Day,y=COD.2.COD$pCOD_2_MA425,
      col="dodgerblue",lwd=2,lty=2)
#legend(x="topleft",inset=c(0,0),legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic","Negative Control"),lty=c(1,2,3,4,5),col=c("red","gold","green","dodgerblue"),title="Experiment 2 Conditions",title.font=2,lwd=2,ncol=1,xpd=TRUE)
# Back to the original graphics device
par(mfrow = c(1, 1))

legend(x="bottom",inset=c(0,-0.7),
       legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic"),
       lty=c(3,2,1),col=c("red","dodgerblue","gold"),
       title="Reactor Conditions",title.font=2,lwd=2,ncol=3,xpd=TRUE,bty = "n")



#### Hydrolysis Rate ####

Data.Rxtr <- read.csv("Data For R/DATA Hydrolysis Rate.csv")
xtabs(~ Inoculum+Aeration,Data.Rxtr)
  # Our data is completely crossed but is NOT balanced. That's because rn, we have non-WS data (NC and PC trials)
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

# First, get just the two factors and one response we care about and omit the NAs. Keep substrate to remove the non-WS ones
Data.Rxtr.khyd <- cbind.data.frame(Data.Rxtr$Inoculum,Data.Rxtr$Aeration,Data.Rxtr$Substrate,
                                            Data.Rxtr$khyd)
colnames(Data.Rxtr.khyd) <- c("Inoculum","Aeration","Substrate","khyd")
Data.Rxtr.khyd <- subset(Data.Rxtr.khyd,subset=Substrate=="WS")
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


#### VFA Production ####
Data.VFA <- read.csv("Data For R/DATA VFA.csv")

# Create graphs of VFA by condition
par(mfrow = c(1, 2),mar = c(9.1, 4.1, 4.1, 2.1))
# Left plot is experiment 1
plot(x=Data.VFA$Day,y=Data.VFA$EX1.VFA.ANA.AVE,
     col="gold",
     type='l',lwd=2,lty=1,main="Sludge VFAs",
     xlab="Experiment Day",ylab="VFAs (mg/L)",
     ylim=c(0,1600))
lines(x=Data.VFA$Day,y=Data.VFA$EX1.VFA.MA1.AVE,
      col="red",lwd=2,lty=3)
lines(x=Data.VFA$Day,y=Data.VFA$EX1.VFA.MA2.AVE,
      col="dodgerblue",lwd=2,lty=2)

#legend(x="topleft",inset=c(0,0),legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic","Negative Control","Positive Control"),lty=c(1,2,3,4,5),col=c("red","gold","green","dodgerblue","orchid"),title="Experiment 1 Conditions",title.font=2,lwd=2,ncol=1,xpd=TRUE)
# And the right plot is experiment 2
plot(x=Data.VFA$Day,y=Data.VFA$EX2.VFA.ANA.AVE,
     col="gold",
     type='l',lwd=2,lty=1,main="Rumen VFAs",
     xlab="Experiment Day",ylab="VFAs (mg/L)",
     ylim=c(0,18000))
lines(x=Data.VFA$Day,y=Data.VFA$EX2.VFA.MA1.AVE,
      col="red",lwd=2,lty=3)
lines(x=Data.VFA$Day,y=Data.VFA$EX2.VFA.MA2.AVE,
      col="dodgerblue",lwd=2,lty=2)
#legend(x="topleft",inset=c(0,0),legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic","Negative Control"),lty=c(1,2,3,4,5),col=c("red","gold","green","dodgerblue"),title="Experiment 2 Conditions",title.font=2,lwd=2,ncol=1,xpd=TRUE)
# Back to the original graphics device
par(mfrow = c(1, 1))

legend(x="bottom",inset=c(0,-0.7),
       legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic"),
       lty=c(3,2,1),col=c("red","dodgerblue","gold"),
       title="Reactor Conditions",
       title.font=2,lwd=2,ncol=3,xpd=TRUE,bty = "n")





Data.VFA.Detailed <- read.csv("Data For R/DATA VFA FULL.csv")

VFA.EX1.PC <- as.table(cbind(Data.VFA.Detailed$EX1.PC,Data.VFA.Detailed$EX1.PC.1))
VFA.EX1.MA400 <- as.table(cbind(Data.VFA.Detailed$EX1.MA400,Data.VFA.Detailed$EX1.MA400.1,
                       Data.VFA.Detailed$EX1.MA400.2,Data.VFA.Detailed$EX1.MA400.3,
                       Data.VFA.Detailed$EX1.MA400.4,Data.VFA.Detailed$EX1.MA400.5,
                       Data.VFA.Detailed$EX1.MA400.6))
VFA.EX1.MA425 <- as.table(cbind(Data.VFA.Detailed$EX1.MA425,Data.VFA.Detailed$EX1.MA425.1,
                       Data.VFA.Detailed$EX1.MA425.2,Data.VFA.Detailed$EX1.MA425.3,
                       Data.VFA.Detailed$EX1.MA425.4,Data.VFA.Detailed$EX1.MA425.5,
                       Data.VFA.Detailed$EX1.MA425.6))
VFA.EX1.ANA <- as.table(cbind(Data.VFA.Detailed$EX1.ANA,Data.VFA.Detailed$EX1.ANA.1,
                     Data.VFA.Detailed$EX1.ANA.2,Data.VFA.Detailed$EX1.ANA.3,
                     Data.VFA.Detailed$EX1.ANA.4,Data.VFA.Detailed$EX1.ANA.5,
                     Data.VFA.Detailed$EX1.ANA.6))
VFA.EX1.NC <- as.table(cbind(Data.VFA.Detailed$EX1.NC,Data.VFA.Detailed$EX1.NC.1))

VFA.EX2.MA400 <- as.table(cbind(Data.VFA.Detailed$EX2.MA400,Data.VFA.Detailed$EX2.MA400.1,
                       Data.VFA.Detailed$EX2.MA400.2,Data.VFA.Detailed$EX2.MA400.3,
                       Data.VFA.Detailed$EX2.MA400.4,Data.VFA.Detailed$EX2.MA400.5,
                       Data.VFA.Detailed$EX2.MA400.6))
VFA.EX2.MA425 <- as.table(cbind(Data.VFA.Detailed$EX2.MA425,Data.VFA.Detailed$EX2.MA425.1,
                       Data.VFA.Detailed$EX2.MA425.2,Data.VFA.Detailed$EX2.MA425.3,
                       Data.VFA.Detailed$EX2.MA425.4,Data.VFA.Detailed$EX2.MA425.5,
                       Data.VFA.Detailed$EX2.MA425.6))
VFA.EX2.ANA <- as.table(cbind(Data.VFA.Detailed$EX2.ANA,Data.VFA.Detailed$EX2.ANA.1,
                     Data.VFA.Detailed$EX2.ANA.2,Data.VFA.Detailed$EX2.ANA.3,
                     Data.VFA.Detailed$EX2.ANA.4,Data.VFA.Detailed$EX2.ANA.5,
                     Data.VFA.Detailed$EX2.ANA.6))
VFA.EX2.NC <- as.table(cbind(Data.VFA.Detailed$EX2.NC,Data.VFA.Detailed$EX2.NC.1))


Sample.Days <- c("0","1","2","4","6","8","10")
Sample.Days.Control <- c("0","0")
VFA.names <- c("Acetate","Propionate","Isobutyarate","Butyrate","Isovalerate","Valerate","Isocaproate","Hexanoate","Heptanoate")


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
        main = "Sludge MA400",
        xlab = "Time (d)",
        ylab = "VFAs (mg/L)",
        axes = TRUE,
        names.arg = Sample.Days,
        col=c("red","orange","gold","green","forestgreen","dodgerblue","blue","purple","hotpink")
)
barplot(VFA.EX1.MA425,
        main = "Sludge MA425",
        xlab = "Time (d)",
        ylab = "VFAs (mg/L)",
        axes = TRUE,
        names.arg = Sample.Days,
        col=c("red","orange","gold","green","forestgreen","dodgerblue","blue","purple","hotpink")
)
barplot(VFA.EX1.ANA,
        main = "Sludge ANA",
        xlab = "Time (d)",
        ylab = "VFAs (mg/L)",
        axes = TRUE,
        names.arg = Sample.Days,
        col=c("red","orange","gold","green","forestgreen","dodgerblue","blue","purple","hotpink")
)
barplot(VFA.EX2.MA400,
        main = "Rumen MA400",
        xlab = "Time (d)",
        ylab = "VFAs (mg/L)",
        axes = TRUE,
        names.arg = Sample.Days,
        col=c("red","orange","gold","green","forestgreen","dodgerblue","blue","purple","hotpink")
)
barplot(VFA.EX2.MA425,
        main = "Rumen MA425",
        xlab = "Time (d)",
        ylab = "VFAs (mg/L)",
        axes = TRUE,
        names.arg = Sample.Days,
        col=c("red","orange","gold","green","forestgreen","dodgerblue","blue","purple","hotpink")
)
barplot(VFA.EX2.ANA,
        main = "Rumen ANA",
        xlab = "Time (d)",
        ylab = "VFAs (mg/L)",
        axes = TRUE,
        names.arg = Sample.Days,
        col=c("red","orange","gold","green","forestgreen","dodgerblue","blue","purple","hotpink")
)
plot(x=c(1,2),y=c(1,1),
     type="n",
     ann=FALSE,
     axes=FALSE,
     xpd=TRUE)
legend(x="center",
       legend=VFA.names,
       fill=c("red","orange","gold","green","forestgreen","dodgerblue","blue","purple","hotpink"),
       title="Volatile Fatty Acids",
       title.font=2,ncol=3,bty="n",xpd=TRUE,cex=1)



#### PROBE DATA (ORP & pH) ####

# Experiment 1
Probe.EX1.MA400 <- read.csv("Experiment 1 (Sludge)/Experiment 1 Raw Data for R/Experiment 1 System 2.csv")
Probe.EX1.MA400 <- Probe.EX1.MA400[,-9] # Remove the messages column
Probe.EX1.MA400[Probe.EX1.MA400==0] <- NA # Change all 0s to NAs
Probe.EX1.MA400 <- na.omit(Probe.EX1.MA400) # Remove the rows messages were in
Probe.EX1.MA400$Timestamp <- openxlsx::convertToDateTime(Probe.EX1.MA400$Timestamp, origin = "1899-12-30")

pH.EX1.MA400 <-data.frame(Probe.EX1.MA400$Timestamp,rowMeans(cbind(Probe.EX1.MA400$pH4,Probe.EX1.MA400$pH6)))
colnames(pH.EX1.MA400) <- c("Timestamp","pH")
ORP.EX1.MA400 <-data.frame(Probe.EX1.MA400$Timestamp,rowMeans(cbind(Probe.EX1.MA400$ORP4,Probe.EX1.MA400$ORP6)))
colnames(ORP.EX1.MA400) <- c("Timestamp","ORP")

Probe.EX1.MA425 <- read.csv("Experiment 1 (Sludge)/Experiment 1 Raw Data for R/Experiment 1 System 3.csv")
Probe.EX1.MA425 <- Probe.EX1.MA425[,-9] # Remove the messages column
Probe.EX1.MA425[Probe.EX1.MA425==0] <- NA # Change all 0s to NAs
Probe.EX1.MA425 <- na.omit(Probe.EX1.MA425) # Remove the rows messages were in
Probe.EX1.MA425$Timestamp <- openxlsx::convertToDateTime(Probe.EX1.MA425$Timestamp, origin = "1899-12-30")


pH.EX1.MA425 <-data.frame(Probe.EX1.MA425$Timestamp,rowMeans(cbind(Probe.EX1.MA425$pH7,Probe.EX1.MA425$pH8,Probe.EX1.MA425$pH9)))
colnames(pH.EX1.MA425) <- c("Timestamp","pH")

ORP.EX1.MA425 <-data.frame(Probe.EX1.MA425$Timestamp,rowMeans(cbind(Probe.EX1.MA425$ORP7,Probe.EX1.MA425$ORP8,Probe.EX1.MA425$ORP9)))
colnames(ORP.EX1.MA425) <- c("Timestamp","ORP")


Probe.EX1.ANA <- read.csv("Experiment 1 (Sludge)/Experiment 1 Raw Data for R/Experiment 1 System 4.csv")
Probe.EX1.ANA <- Probe.EX1.ANA[,-9] # Remove the messages column
Probe.EX1.ANA[Probe.EX1.ANA==0] <- NA # Change all 0s to NAs
Probe.EX1.ANA <- na.omit(Probe.EX1.ANA) # Remove the rows messages were in
Probe.EX1.ANA$Timestamp <- openxlsx::convertToDateTime(Probe.EX1.ANA$Timestamp, origin = "1899-12-30")

pH.EX1.ANA <-data.frame(Probe.EX1.ANA$Timestamp,rowMeans(cbind(Probe.EX1.ANA$pH10,Probe.EX1.ANA$pH11,Probe.EX1.ANA$pH12)))
colnames(pH.EX1.ANA) <- c("Timestamp","pH")

ORP.EX1.ANA <-data.frame(Probe.EX1.ANA$Timestamp,rowMeans(cbind(Probe.EX1.ANA$ORP10,Probe.EX1.ANA$ORP12)))
colnames(ORP.EX1.ANA) <- c("Timestamp","ORP")


# Experiment 2
Probe.EX2.MA400 <- read.csv("Experiment 2 (Rumen)/Experiment 2 Raw Data for R/Experiment 2 System 5.csv") ## Remember, System 5 was really System 1
Probe.EX2.MA400 <- Probe.EX2.MA400[,-9] # Remove the messages column
Probe.EX2.MA400[Probe.EX2.MA400==0] <- NA # Change all 0s to NAs
Probe.EX2.MA400 <- na.omit(Probe.EX2.MA400) # Remove the rows messages were in
Probe.EX2.MA400$Timestamp <- openxlsx::convertToDateTime(Probe.EX2.MA400$Timestamp, origin = "1899-12-30")

pH.EX2.MA400 <-data.frame(Probe.EX2.MA400$Timestamp,rowMeans(cbind(Probe.EX2.MA400$pH1,Probe.EX2.MA400$pH2,Probe.EX2.MA400$pH3)))
colnames(pH.EX2.MA400) <- c("Timestamp","pH")
ORP.EX2.MA400 <-data.frame(Probe.EX2.MA400$Timestamp,rowMeans(cbind(Probe.EX2.MA400$ORP1,Probe.EX2.MA400$ORP2,Probe.EX2.MA400$ORP3)))
colnames(ORP.EX2.MA400) <- c("Timestamp","ORP")


Probe.EX2.MA425 <- read.csv("Experiment 2 (Rumen)/Experiment 2 Raw Data for R/Experiment 2 System 2.csv")
Probe.EX2.MA425 <- Probe.EX2.MA425[,-9] # Remove the messages column
Probe.EX2.MA425[Probe.EX2.MA425==0] <- NA # Change all 0s to NAs
Probe.EX2.MA425 <- na.omit(Probe.EX2.MA425) # Remove the rows messages were in
Probe.EX2.MA425$Timestamp <- openxlsx::convertToDateTime(Probe.EX2.MA425$Timestamp, origin = "1899-12-30")

write.csv(Probe.EX2.MA425, "Experiment 2 MA425.csv")

pH.EX2.MA425 <-data.frame(Probe.EX2.MA425$Timestamp,rowMeans(cbind(Probe.EX2.MA425$pH4,Probe.EX2.MA425$pH5,Probe.EX2.MA425$pH6)))
colnames(pH.EX2.MA425) <- c("Timestamp","pH")
ORP.EX2.MA425 <-data.frame(Probe.EX2.MA425$Timestamp,rowMeans(cbind(Probe.EX2.MA425$ORP4,Probe.EX2.MA425$ORP5,Probe.EX2.MA425$ORP6)))
colnames(ORP.EX2.MA425) <- c("Timestamp","ORP")


Probe.EX2.ANA <- read.csv("Experiment 2 (Rumen)/Experiment 2 Raw Data for R/Experiment 2 System 3.csv")
Probe.EX2.ANA <- Probe.EX2.ANA[,-9] # Remove the messages column
Probe.EX2.ANA[Probe.EX2.ANA==0] <- NA # Change all 0s to NAs
Probe.EX2.ANA <- na.omit(Probe.EX2.ANA) # Remove the rows messages were in
Probe.EX2.ANA$Timestamp <- openxlsx::convertToDateTime(Probe.EX2.ANA$Timestamp, origin = "1899-12-30")

pH.EX2.ANA <-data.frame(Probe.EX2.ANA$Timestamp,rowMeans(cbind(Probe.EX2.ANA$pH7,Probe.EX2.ANA$pH8,Probe.EX2.ANA$pH9)))
colnames(pH.EX2.ANA) <- c("Timestamp","pH")
ORP.EX2.ANA <-data.frame(Probe.EX2.ANA$Timestamp,rowMeans(cbind(Probe.EX2.ANA$ORP7,Probe.EX2.ANA$ORP8))) # R 9 had some kind of massive ORP spike. I removed it until I can figure out why
colnames(ORP.EX2.ANA) <- c("Timestamp","ORP")


Probe.EX2.NC <- read.csv("Experiment 2 (Rumen)/Experiment 2 Raw Data for R/Experiment 2 System 4.csv")
Probe.EX2.NC <- Probe.EX2.NC[,-9] # Remove the messages column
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
     main="Experiment 1 pH",xlab="Time (d)",ylab="pH",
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
     main="Experiment 2 pH",xlab="Time (d)",ylab="pH",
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
legend(x="bottom",inset=c(0,-0.8),
       legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic","Negative Control"),
       lty=c(3,2,1,4),col=c("red","dodgerblue","gold","green"),
       title="Reactor Conditions",
       title.font=2,lwd=2,ncol=2,xpd=TRUE,bty = "n")

# Second, ORP graphs
par(mfrow = c(1, 2),mar = c(9.1, 4.1, 4.1, 2.1))

# Experiment 1 on the right
plot(x=ORP.EX1.ANA$Timestamp,y=ORP.EX1.ANA$ORP,
     col="gold",lwd=2,lty=1,
     main="Experiment 1 ORP",xlab="Time (d)",ylab="ORP",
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
     main="Experiment 2 ORP",xlab="Time (d)",ylab="ORP",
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
legend(x="bottom",inset=c(0,-0.8),
       legend=c("Microaerobic -400 mV","Microaerobic -425 mV","Anaerobic","Negative Control"),
       lty=c(3,2,1,4),col=c("red","dodgerblue","gold","green"),
       title="Reactor Conditions",
       title.font=2,lwd=2,ncol=2,xpd=TRUE,bty = "n")


# Check Experiment 2 ANA
plot(x=Probe.EX2.ANA$Timestamp,y=Probe.EX2.ANA$ORP7,
     col="gold",lwd=2,lty=1,
     main="Experiment 2 ORP",xlab="Time (d)",ylab="ORP",
     type='l', ylim=c(-600,-200),xaxt="n")
lines(x=Probe.EX2.ANA$Timestamp,y=Probe.EX2.ANA$ORP8,
      col="dodgerblue",lwd=2,lty=2)
lines(x=Probe.EX2.ANA$Timestamp,y=Probe.EX2.ANA$ORP9,
      col="red",lwd=2,lty=3,)
axis(1, at = c(Gas.Production.EX2[28,1],Gas.Production.EX2[124,1],
               Gas.Production.EX2[220,1],Gas.Production.EX2[316,1],
               Gas.Production.EX2[412,1],Gas.Production.EX2[508,1],
               Gas.Production.EX2[604,1],Gas.Production.EX2[700,1],
               Gas.Production.EX2[796,1],Gas.Production.EX2[892,1]),
     labels = c("1","2", "3","4","5","6","7","8","9","10"))

# Back to the original graphics device
par(mfrow = c(1, 1))
legend(x="bottom",inset=c(0,-0.8),
       legend=c("ORP 7","ORP 8","ORP 9"),
       lty=c(3,2,1),col=c("red","dodgerblue","gold"),
       title="Reactor Conditions",
       title.font=2,lwd=2,ncol=3,xpd=TRUE,bty = "n")


# Need to find the rows and SDs for the below:

min(pH.EX1.ANA$pH)
max(pH.EX1.MA400$pH)

min(pH.EX2.ANA$pH)
max(pH.EX2.MA400$pH)

