#2018-as es 2020-es valasztas reszvetali adatainak a becslofuggvenye

#Spatial regression
library(spdep)
library(rgdal)
library(spatialreg)
library(car)
library(data.table)
library(psych)
library(stargazer)
library(olsrr)


#Adatok betoltese
#2022-as adatok
jaras22 <- readOGR(dsn = "Maps/jarasterkep_BPker", layer = "jaras")
#sulymatrix
queen.R.nb22=poly2nb(jaras22)
queen.nb22=read.gal("Maps/jarasterkep_BPker/jaras.gal", region.id=jaras22$FIRST_JARA)
summary(queen.nb22)
queen.listw22=nb2listw(queen.nb22)
listw22= queen.listw22

#2018-as adatok betoltese
jaras18 <- readOGR(dsn = "Maps/2018/jarasterkep_BPker_2018", layer = "jaras")
#sulymatrix
queen.R.nb=poly2nb(jaras18)
queen.nb18=read.gal("Maps/2018/jarasterkep_BPker_2018/jaras.gal", region.id=jaras18$FIRST_JARA)
summary(queen.nb18)
queen.listw18=nb2listw(queen.nb18)
listw18= queen.listw18

options(scipen=7) #sci kikapcs 7 tizedesjegyig

#Modellek letrehozasa

#2022
exogen_vars22 <- data.table(data.frame(jaras22[,c("N65_XAR21", 
                                                  "UNI2",
                                                  "POP21",
                                                  "SZJA_2020", 
                                                  "GZDSZRV21")]))

vars_reg22 <- cbind(data.table(data.frame(jaras22[,"MIHZNK_LA"]), exogen_vars22))
vars_regAllCent22 <- cbind(data.table(scale(data.frame(jaras22[,"MIHZNK_LA"])), scale(exogen_vars22)))
reg.eq22 <- MIHZNK_LA~.


#2018-as modell
exogen_vars18 <- data.table(data.frame(jaras18[,c("K65XARA",
                                                  "UNI2",
                                                  "POPULATION",
                                                  "SZJAMUNK2",
                                                  "GAZD_SZER2")]))

setnames(exogen_vars18, c("K65XARA",
                          "UNI2",
                          "POPULATION",
                          "SZJAMUNK2",
                          "GAZD_SZER2"),
                         c("N65_XAR21", 
                           "UNI2",
                           "POP21",
                           "SZJA_2020", 
                           "GZDSZRV21"))

vars_reg18 <- cbind(data.table(data.frame(jaras18[,"JOBBIK_ARA"]), exogen_vars18))
vars_regAllCent18 <- cbind(data.table(scale(data.frame(jaras18[,"JOBBIK_ARA"])), scale(exogen_vars18)))
reg.eq18 <- JOBBIK_ARA~.

#regressziós modellek
#2022
OLS22=lm(reg.eq22,data=vars_reg22)
OLS_AllCent22=lm(reg.eq22, data=vars_regAllCent22)

SAR22=lagsarlm(reg.eq22, data=vars_reg22, listw22)

SAR_AllCent22=lagsarlm(reg.eq22,data=
                         vars_regAllCent22, listw22)


#regressziós modellek
#2018
OLS18=lm(reg.eq18,data=vars_reg18)
OLS_AllCent18=lm(reg.eq18, data=vars_regAllCent18)

SAR18=lagsarlm(reg.eq18, data=vars_reg18, listw18)
SAR_AllCent18=lagsarlm(reg.eq18,data=
                           vars_regAllCent18, listw18)

#2018
summary(SAR18, Nagelkerke=TRUE)
SAR_imp18 <- impacts(SAR18,listw=listw18,R=500)
SAR_imp18
summary(SAR_imp18)
summary(SAR_imp18, zstats = TRUE)

summary(SAR_AllCent18, Nagelkerke=TRUE)
SAR_AllCent18_imp <- impacts(SAR_AllCent18,listw=listw18,R=500)
SAR_AllCent18_imp
summary(SAR_AllCent18_imp)
summary(SAR_AllCent18_imp, zstats = TRUE)

#2022
summary(SAR22, Nagelkerke=TRUE)
SAR_imp22 <- impacts(SAR22,listw=listw22,R=500)
SAR_imp22
summary(SAR_imp22)
summary(SAR_imp22, zstats = TRUE)

summary(SAR_AllCent22, Nagelkerke=TRUE)
SAR_AllCent22_imp <- impacts(SAR_AllCent22,listw=listw18,R=500)
SAR_AllCent22_imp
summary(SAR_AllCent22_imp)
summary(SAR_AllCent22_imp, zstats = TRUE)

#modell diagnosztikák
# bptest.Sarlm(SAR)
# par(mfrow=c(1,1))
# qqPlot(scale(SAR$residuals))
# moran.test(SAR$residuals,listw1)
# ks.test(SAR18$residuals, "pnorm",mean(SAR18$residuals) , sd(SAR18$residuals))