#Spatial regression
library(spdep)
library(rgdal)
library(spatialreg)
library(car)
library(data.table)
library(olsrr)
library(psych)

getwd()
#Jaras terkem es regresszio
#setwd("..")
#setwd("Maps/2018/telepules_BPker_2018")
telepules18 <- readOGR(dsn = "Maps/2018/telepules_thin_01_region_telepules_BP_kerulet_3part", layer = "telepules_thin_01_region")

#sulymatrix
queen.nb18=read.gal("Maps/2018/telepules_BPker_2018/telepules_thin_01_region.gal", region.id=telepules18$POLY_ID)
queen.listw18=nb2listw(queen.nb18)
listw18= queen.listw18

# tizedes jegyek
options(scipen=7)

# summary(queen.nb18)
summary(telepules18)
names(telepules18)

# Exogen variables
exogen_vars18 <- data.table(data.frame(telepules18[,c("K5064AR","K65XARA",
                                                  "KOZEP2","UNI2", 
                                                  "KOZFOGARA" ,  "MUNKAARAN", "POPULATION","VAROS4", "ISKYN", "GASYN")]))

exogen_vars18 <- data.table(data.frame(telepules18[,c("K65XARA",
                                                  "UNI2", 
                                                  "KOZFOGARA" ,  "MUNKAARAN", "POPULATION","VAROS4", "ISKYN", "GASYN")]))



exogen_vars18 <- data.table(data.frame(telepules18[,c("POPULATION",
                                                      "K_0_17_ARA",
                                                      "UNI2",
                                                      "MUNKAARAN",
                                                      "KOZFOGARA" , "ALLASKER_A",   
                                                      "GASYN", "ISKYN", "VAROS4")]))

exogen_vars18 <- data.table(data.frame(telepules18[,c("POPULATION",
                                                      "K_0_17_ARA",
                                                      "UNI2",
                                                      "MUNKAARAN",
                                                      "KOZFOGARA" , "MUNKA180",   
                                                      "GASYN", "ISKYN", "VAROS4")]))

# exogen_vars18 <- data.table(data.frame(telepules18[,c("POPULATION",
#                                                       "K65XARA",
#                                                       "UNI2",
#                                                       "MUNKAARAN",
#                                                       "KOZFOGARA" , "MUNKA180",   
#                                                       "GASYN", "ISKYN", "VAROS4")]))


#Álláskeresés nélkül
# exogen_vars18 <- data.table(data.frame(telepules18[,c("POPULATION",
#                                                       "K65XARA",
#                                                       "UNI2",
#                                                       "MUNKAARAN",
#                                                       "KOZFOGARA" ,   
#                                                       "GASYN", "ISKYN", "VAROS4")]))
# 
# exogen_vars18 <- data.table(data.frame(telepules18[,c("POPULATION",
#                                                       "K_0_17_ARA",
#                                                       "UNI2",
#                                                       "MUNKAARAN",
#                                                       "KOZFOGARA" ,   
#                                                       "GASYN", "ISKYN", "VAROS4")]))
# 
# exogen_vars_ver2022 <- data.table(data.frame(telepules22[,c("POPULATION",
#                                                   "X0_17_ARAN",
#                                                   "UNI2",
#                                                   "SZJA1000",
#                                                   "KOZMUNKA", "MUNKA180",
#                                                   "GAZFUTYN", "ALT_YN", "VAROSYN"
#                                                   
# )]))

summary(exogen_vars18)
summary(exogen_vars22)

#summary(exogen_vars18)
vars_reg18 <- cbind(data.table(data.frame(telepules18[,"RESZVETELA"]), exogen_vars18))
#vars_reg181 <- cbind(data.table(log(data.frame(telepules18[,"RESZVETEL_"])), exogen_vars18))

reg.eq18 <- vars_reg18$RESZVETELA~.

#KMO(exogen_vars18)

#OLS18 modell
OLS18=lm(reg.eq18,data=vars_reg18)
summary(OLS18)
vif(OLS18)
ols_coll_diag(OLS18)
modell18_17 <- ols_coll_diag(OLS18)
modell18_65 <- ols_coll_diag(OLS18)

modell18_17
modell18_65
#Spatially Lagged X
SLX18=lmSLX(reg.eq18, data = vars_reg18, listw18)

#SAR18
SAR18=lagsarlm(reg.eq18,data=
               vars_reg18, listw18)

impacts(SAR18, listw = listw18)

#SEM18
SEM18=errorsarlm(reg.eq18,data=vars_reg18, listw18)
summary(SEM18, Nagelkerke = TRUE)

#Modell választás
AIC(OLS18, SLX18, SAR18, SEM18)
BIC(OLS18, SLX18, SAR18, SEM18)

#Spatial Durbin Error Model
SDEM18=errorsarlm(reg.eq18, data=
                  vars_reg18, listw18, etype="emixed")


#Spatial Durbin Model
SDM18=lagsarlm(reg.eq18,
             data=vars_reg18,listw18, type="mixed")

#Modell választás
AIC(OLS18, SLX18, SAR18, SEM18, SDEM18, SDM18)
BIC(OLS18, SLX18, SAR18, SEM18, SDEM18, SDM18)

spplot(telepules18, "MUNKAARAN")
