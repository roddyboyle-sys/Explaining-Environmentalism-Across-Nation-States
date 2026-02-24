####Assignment 
rm(list=ls())

options(scipen=999)
install.packages("dplyr")
library(dplyr)
install.packages("plyr") 
library(plyr)
install.packages("ggplot2")
library(ggplot2)
install.packages("gmodels")
library(gmodels)

setwd("~/Desktop/Quant Report/")
QOG.t <- read.csv("qog_std_ts_jan24 (1).csv")
QOG.s <- read.csv("qog_std_cs_jan24.csv")

#Bivariate Analysis first required.
#extract EPI score from 2021, as this is the only populated year
View(QOG.s)
epi.columns <- c("ccodealp", "epi_epi")
EPI <- QOG.s[, epi.columns]
View(EPI)

#extract polity2 score for 2018, as this is the most recent year data
polity2.columns <- c("ccodealp", "year", "p_polity2")
Polity2 <- QOG.t[, polity2.columns]
Polity2 <- subset(Polity2, Polity2$year==2018)
Polity2.Merge <- merge(Polity2, EPI, by = "ccodealp", all=TRUE)
Polity2.Merge <- na.omit(Polity2.Merge)
Polity2.Merge <- dplyr::rename(Polity2.Merge, Polity2.2018 = p_polity2)
Polity2.Merge <- dplyr::rename(Polity2.Merge, epi.2021 = epi_epi)
#need to remove certain values from Polity2 index
Polity2.Merge[Polity2.Merge$Polity2.2018==-66] <- NA
Polity2.Merge[Polity2.Merge$Polity2.2018==-77] <- NA
Polity2.Merge[Polity2.Merge$Polity2.2018==-88] <- NA
Polity2.Merge[Polity2.Merge$Polity2.2018==0] <- NA
View(Polity2)
Polity2.Merge <- subset(Polity2.Merge, select = -c(year))
View(Polity2.Merge)

Polity2.Merge$Demo_cat <- NA
Polity2.Merge$Demo_cat[Polity2.Merge$Polity2.2018>0] <- 1
Polity2.Merge$Demo_cat[Polity2.Merge$Polity2.2018<0] <- 0
Polity2.Merge$Demo_cat <- as.factor(Polity2.Merge$Demo_cat)

count(Polity2.Merge$Polity2.2018)
count(Polity2.Merge$Polity2.2018>0)#42 nations below the 0 mark and 117 above 0
count(Polity2.Merge$Polity2.2018>5)#98 above 5 and 61 below

#Bivariate Analysis for Polity2 & EPI
# Covariance between Polity 2 Democracy index and environmental protection:
cov(Polity2.Merge$Polity2.2018, Polity2.Merge$epi.2021)
# Correlation between environmental performance and democracy (Pearson's r)
cor.test(Polity2.Merge$epi.2021, Polity2.Merge$Polity2.2018, 
         alternative=c("two.sided"), 
         method=c("pearson"), 
         conf.level=0.95)

sd(Polity2.Merge$Polity2.2018)#6.09
polity2.mean <- mean(Polity2.Merge$Polity2.2018)
polity2.mean #4.33
EPI.mean <- mean(Polity2.Merge$epi.2021)
EPI.mean #42.36

#Scatterplot of Pearson's r results
plot(
  x = Polity2.Merge$Polity2.2018, 
  y = Polity2.Merge$epi.2021, 
  xlab = "Polity2 Democracy Index (2018)", 
  ylab = "Environmental Performance Indicator (2021)", 
  col = "blue", 
  pch = 19,  # Filled points for better visibility
  cex = 1.2,  # Slightly larger point size
)

# Adding reference lines with labels
abline(h = 42.4, col = "red", lty = 2, lwd = 2)  # Horizontal line
abline(v = 4.3, col = "red", lty = 2, lwd = 2)  # Vertical line

# Highlighting Quadrants
polygon(c(-10, 4.3, 4.3, -10), c(-10, -10, 42.4, 42.4), 
        col = rgb(1, 0, 0, 0.1), border = NA)  # Bottom-left quadrant
polygon(c(4.3, 10, 10, 4.3), c(42.4, 42.4, 100, 100), 
        col = rgb(0, 1, 0, 0.1), border = NA)  # Top-right quadrant

#two sample t-test for Polity2 - Dichotomous Demo & EPI
mean(Polity2.Merge$epi.2021[Polity2.Merge$Demo_cat == 0])
mean(Polity2.Merge$epi.2021[Polity2.Merge$Demo_cat == 1])

leveneTest(epi.2021 ~ Demo_cat, data = Polity2.Merge)
mean(Polity2.Merge$epi.2021[Polity2.Merge$Demo_cat == 0], na.rm=T) - mean(Polity2.Merge$epi.2021[Polity2.Merge$Demo_cat == 1], na.rm=T)
t.test(epi.2021 ~ Demo_cat, data = Polity2.Merge, alternative="two.sided", var.equal=T)
sd(Polity2.Merge$epi.2021) #12.433
sd(Polity2.Merge$Demo_cat == 0) #0.44

# Boxplot for Dichto.Demo.Merge dataset
boxplot(
  epi.2021 ~ Demo_cat, 
  data = Polity2.Merge, 
  xlab = "Democracy Index (0 = Non-Democratic, 1 = Democratic)", 
  ylab = "Environmental Performance Index (EPI)", 
  col = c("red", "blue"),  # Different colours for each group
  names = c("Non-Democratic", "Democratic"),  # Custom labels for the groups
  notch = TRUE,  # Add notches to show confidence intervals around medians
  border = "black", 
  cex.axis = 0.9,  # Adjust axis label size
  cex.lab = 1.2    # Adjust axis title size
)

# Add a horizontal line for overall mean
abline(h = mean(Polity2.Merge$epi.2021), col = "darkgreen", lty = 2, lwd = 2)

# Add a legend to explain elements
legend(
  "topleft", 
  legend = c("Overall Mean EPI"), 
  col = "darkgreen", 
  lty = 2, 
  lwd = 2, 
  bty = "n"
)

#Regressional modelling DATA 
lm.keep.t <- c("ccodealp", "year", "mad_gdppc", "fi_index",
               "gea_ea4554f", "gea_ea4554m", "gea_ea3544m", "gea_ea3544f", "gea_ea2534m",
               "gea_ea2534f", "wdi_expedu", 
               "fh_aor","fh_ep","fh_feb", "fh_fog", "fh_pair", "fh_ppp", "fh_rol", "fh_status") # "pwt_pop"
lm.keep.s <- c("ccodealp", "wef_uic", "pwt_hci") 

#2015 year for data best
Demo.Enviro.t <- QOG.t[, lm.keep.t]
Demo.Enviro.t <- subset(Demo.Enviro.t,Demo.Enviro.t$year==2015)
Demo.Enviro.t <- subset(Demo.Enviro.t, select = -c(year))
Demo.Enviro.t <- na.omit(Demo.Enviro.t)
View(Demo.Enviro.t)  

Demo.Enviro.s <- QOG.s[, lm.keep.s]
View(Demo.Enviro.s)
  
Demo.Enviro.m <- merge(Demo.Enviro.t, Demo.Enviro.s, by = "ccodealp", all=TRUE)
Demo.Enviro.merge <- merge(Demo.Enviro.m, Polity2.Merge, by = "ccodealp", all=TRUE)
Demo.Enviro.merge <- na.omit(Demo.Enviro.merge)
View(Demo.Enviro.merge)

#Demo.Enviro.merge <- transform(Demo.Enviro.merge, econ.income.pc = mad_gdppc/pwt_pop)

#rename variables for ease of reading
Demo.Enviro.merge <- dplyr::rename(Demo.Enviro.merge, econ.gdppc.2015 = mad_gdppc)
Demo.Enviro.merge <- dplyr::rename(Demo.Enviro.merge, econ.free.2015 = fi_index)
Demo.Enviro.merge <- dplyr::rename(Demo.Enviro.merge, edu.att.4554m = gea_ea4554m)
Demo.Enviro.merge <- dplyr::rename(Demo.Enviro.merge, edu.att.4554f = gea_ea4554f)
Demo.Enviro.merge <- dplyr::rename(Demo.Enviro.merge, edu.att.3544m = gea_ea3544m)
Demo.Enviro.merge <- dplyr::rename(Demo.Enviro.merge, edu.att.3544f = gea_ea3544f)
Demo.Enviro.merge <- dplyr::rename(Demo.Enviro.merge, edu.att.2534m = gea_ea2534m)
Demo.Enviro.merge <- dplyr::rename(Demo.Enviro.merge, edu.att.2534f = gea_ea2534f)
Demo.Enviro.merge <- dplyr::rename(Demo.Enviro.merge, edu.govt.spend = wdi_expedu)
Demo.Enviro.merge <- dplyr::rename(Demo.Enviro.merge, edu.biz.innov = wef_uic)
Demo.Enviro.merge <- dplyr::rename(Demo.Enviro.merge, edu.hci = pwt_hci)
Demo.Enviro.merge <- dplyr::rename(Demo.Enviro.merge, rights.org = fh_aor)
Demo.Enviro.merge <- dplyr::rename(Demo.Enviro.merge, rights.elect = fh_ep) 
Demo.Enviro.merge <- dplyr::rename(Demo.Enviro.merge, rights.express = fh_feb)
Demo.Enviro.merge <- dplyr::rename(Demo.Enviro.merge, rights.govt.funct = fh_fog)
Demo.Enviro.merge <- dplyr::rename(Demo.Enviro.merge, rights.pers.auton = fh_pair) #not used
Demo.Enviro.merge <- dplyr::rename(Demo.Enviro.merge, rights.plural.partic = fh_ppp) #not used
Demo.Enviro.merge <- dplyr::rename(Demo.Enviro.merge, rights.rol = fh_rol) #not used
Demo.Enviro.merge <- dplyr::rename(Demo.Enviro.merge, rights.pol.civ = fh_status)
#########

Demo.Enviro.merge <- na.omit(Demo.Enviro.merge)
View(Demo.Enviro.merge)

model.basic <- lm(epi.2021 ~ Polity2.2018, data = Demo.Enviro.merge)
summary(model.basic)

model1 <- lm(epi.2021 ~ Polity2.2018 + econ.gdppc.2015 + econ.free.2015, data = Demo.Enviro.merge)
summary(model1)

model2 <- lm(epi.2021 ~ Polity2.2018 + rights.org  + rights.elect + rights.express + rights.govt.funct +
                rights.pol.civ, data = Demo.Enviro.merge)
summary(model2)

model3 <- lm(epi.2021 ~ Polity2.2018 + edu.govt.spend + edu.biz.innov + edu.hci,
             data = Demo.Enviro.merge)
summary(model3)

model4 <- lm(epi.2021 ~ Polity2.2018 + econ.gdppc.2015 + econ.free.2015 + 
               rights.org  + rights.elect + rights.express + rights.pol.civ + rights.govt.funct +
               edu.govt.spend + edu.biz.innov + edu.hci,
             data = Demo.Enviro.merge) 
summary(model4)


###PLotting
library(margins)

margins.model6 <- margins(model4)
summary(margins.model6)


# Plot margins.model6 - Plot too large for number of variables 
plot(
  margins.model6,
  ylab = "Effects on environmental performance"
)

#use individual variables in graph instead 
#Polity2 - EPI
ggplot(Demo.Enviro.merge, aes(x=Polity2.2018, y=epi.2021)) + 
  geom_point() +
  xlab("Polity2 Democracy Index Score") +
  ylab("Enviornmental Performance") +
  theme(axis.text=element_text(size=12),
        axis.title=element_text(size=14)) +
  geom_smooth(method=lm, se=TRUE)

#GDPPC - EPI
ggplot(Demo.Enviro.merge, aes(x=econ.gdppc.2015, y=epi.2021)) + 
  geom_point() +
  xlab("Gross Domestic Product Per Capita") +
  ylab("Enviornmental Performance") +
  theme(axis.text=element_text(size=12),
        axis.title=element_text(size=14)) +
  geom_smooth(method=lm, se=TRUE)

#Rights.org to EPI
ggplot(Demo.Enviro.merge, aes(x=rights.org, y=epi.2021)) + 
  geom_point() +
  xlab("Associational and Organisational Rights") +
  ylab("Enviornmental Performance") +
  theme(axis.text=element_text(size=12),
        axis.title=element_text(size=14)) +
  geom_smooth(method=lm, se=TRUE)

#HCI - EPI
ggplot(Demo.Enviro.merge, aes(x=edu.hci, y=epi.2021)) + 
  geom_point() +
  xlab("Human Capital Index") +
  ylab("Enviornmental Performance") +
  theme(axis.text=element_text(size=12),
        axis.title=element_text(size=14)) +
  geom_smooth(method=lm, se=TRUE)

