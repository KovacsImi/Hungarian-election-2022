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
setwd("Maps/telepules_thin_01_region_telepules_BP_kerulet_3part")
telepules <- readOGR(dsn = ".", layer = "telepules_thin_01_region")

#sulymatrix
queen.nb=read.gal("telepules_thin_01_region.gal", region.id=telepules$POLY_ID)
queen.listw=nb2listw(queen.nb)
listw1= queen.listw

# tizedes jegyek
options(scipen=7)

# summary(queen.nb)
summary(telepules)
names(telepules)

# Exogen variables
exogen_vars <- data.table(data.frame(telepules[,c("K5064AR","K65XARA",
                                                  "KOZEP2","UNI2", 
                                                  "KOZFOGARA" ,  "MUNKAARAN", "POPULATION","VAROS4", "ISKYN", "GASYN")]))
#summary(exogen_vars)
vars_reg <- cbind(data.table(data.frame(telepules[,"RESZVETELA"]), exogen_vars))
#vars_reg1 <- cbind(data.table(log(data.frame(telepules[,"RESZVETEL_"])), exogen_vars))

reg.eq1 <- vars_reg$RESZVETEL_~.

KMO(exogen_vars)

#OLS modell
OLS=lm(reg.eq1,data=vars_reg)
summary(OLS)
vif(OLS)
ols_coll_diag(OLS)

#Spatially Lagged X
SLX=lmSLX(reg.eq1, data = vars_reg, listw1)

#SAR
SAR=lagsarlm(reg.eq1,data=
               vars_reg, listw1)

#SEM
SEM=errorsarlm(reg.eq1,data=vars_reg, listw1)

#Spatial Durbin Error Model
SDEM=errorsarlm(reg.eq1, data=
                  vars_reg, listw1, etype="emixed")


#Spatial Durbin Model
SDM=lagsarlm(reg.eq1,
             data=vars_reg,listw1, type="mixed")

#Modell választás
AIC(OLS, SLX, SAR, SEM, SDEM, SDM)
BIC(OLS, SLX, SAR, SEM, SDEM, SDM)

