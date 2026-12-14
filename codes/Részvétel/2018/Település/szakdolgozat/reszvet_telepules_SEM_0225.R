#Spatial regression
library(spdep)
library(rgdal)
library(spatialreg)
library(car)
library(data.table)
library(psych)
library(stargazer)
library(olsrr)
#Jaras terkem es regresszio
#setwd("/jarasterkep_3part")
getwd()
setwd("..")
setwd("Maps/telepules_thin_01_region_telepules_BP_kerulet_3part")
telepules <- readOGR(dsn = ".", layer = "telepules_thin_01_region")
#sulymatrix
queen.nb=read.gal("telepules_thin_01_region.gal", region.id=telepules$POLY_ID)
queen.listw=nb2listw(queen.nb)
listw1= queen.listw

#sci kikapcs 7 tizedesjegyig
options(scipen=7)
names(jaras)

#Exogen variables
exogen_vars <- data.table(data.frame(telepules[,c("K5064AR","K65XARA",
                                                  "KOZEP2","UNI2", 
                                                  "KOZFOGARA" ,  "MUNKAARAN", "POPULATION","VAROS4", "ISKYN", "GASYN")]))



#summary(exogen_vars)
vars_reg <- cbind(data.table(data.frame(telepules[,"RESZVETELA"]), exogen_vars))
vars_regExoCent <- cbind(data.table(data.frame(telepules[,"RESZVETELA"]), scale(exogen_vars)))
vars_regAllCent <- cbind(data.table(scale(data.frame(telepules[,"RESZVETELA"])), scale(exogen_vars)))

reg.eq1 <- RESZVETELA~.
reg.eq_regExoCent <- RESZVETELA~.
reg.eq_regAllCent <- RESZVETELA~.

#regressziós modellek

SAR=lagsarlm(reg.eq1,data=
               vars_reg, listw1)
summary(SAR, Nagelkerke = TRUE)

SAR_ExoCent=lagsarlm(reg.eq1,data=
                       vars_regExoCent, listw1)

SAR_AllCent=lagsarlm(reg.eq1,data=
                       vars_regAllCent, listw1)


summary(SAR, Nagelkerke = TRUE)
SAR_imp <- impacts(SAR,listw=listw1,R=500)
SAR_imp

SAR_imp_ExoCent <- impacts(SAR_ExoCent,listw=listw1)
SAR_imp_ExoCent

SAR_imp_AllCent <- impacts(SAR_AllCent,listw=listw1)
SAR_imp_AllCent

#modell diagnosztikák
bptest.Sarlm(SEM)
par(mfrow=c(1,1))
qqPlot(scale(SEM$residuals))
shapiro.test(SEM$residuals)
moran.test(SEM$residuals,listw1)
