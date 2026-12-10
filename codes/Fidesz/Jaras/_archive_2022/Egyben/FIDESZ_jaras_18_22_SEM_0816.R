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

vars_reg22 <- cbind(data.table(data.frame(jaras22[,"FIDESZ_LA"]), exogen_vars22))
vars_regAllCent22 <- cbind(data.table(scale(data.frame(jaras22[,"FIDESZ_LA"])), scale(exogen_vars22)))
reg.eq22 <- FIDESZ_LA~.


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

vars_reg18 <- cbind(data.table(data.frame(jaras18[,"FIDESZ_AR2"]), exogen_vars18))
vars_regAllCent18 <- cbind(data.table(scale(data.frame(jaras18[,"FIDESZ_AR2"])), scale(exogen_vars18)))
reg.eq18 <- FIDESZ_AR2~.



#regressziós modellek
#2022
OLS22=lm(reg.eq22,data=vars_reg22)
OLS_AllCent22=lm(reg.eq22, data=vars_regAllCent22)

SEM22=errorsarlm(reg.eq22, data=vars_reg22, listw22)

SEM_AllCent22=errorsarlm(reg.eq22,data=
                         vars_regAllCent22, listw22)


#regressziós modellek
#2018
OLS18=lm(reg.eq18,data=vars_reg18)
OLS_AllCent18=lm(reg.eq18, data=vars_regAllCent18)

SEM18=errorsarlm(reg.eq18, data=vars_reg18, listw18)
SEM_AllCent18=errorsarlm(reg.eq18,data=
                           vars_regAllCent18, listw18)


#modell diagnosztikák
bptest.Sarlm(SEM)
par(mfrow=c(1,1))
qqPlot(scale(SEM$residuals))
shapiro.test(SEM$residuals)
moran.test(SEM$residuals,listw1)
