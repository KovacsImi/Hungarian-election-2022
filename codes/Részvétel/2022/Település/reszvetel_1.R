library(rgdal)
library(spdep)
library(spatialreg)
library(data.table)
library(olsrr)
library(psych)
library(car)

#data
telepules <- readOGR(dsn = "Maps/telepules_BPker", layer = "telepules_thin_01_region")

#sulymatrix
queen.nb=read.gal("Maps/telepules_BPker/telepules_thin_01_region.gal", region.id=telepules$POLY_ID)
queen.listw=nb2listw(queen.nb)
listw1=nb2listw(queen.nb)

# tizedes jegyek
options(scipen=7)

summary(telepules)
names(telepules)


# Exogen variables
exogen_vars0 <- data.table(data.frame(telepules[,c("POPULATION",
                                                  "X0_17_ARAN", "X18_29_ARA", "X30_39_ARA", "X40_49_ARA", "X50_64_ARA", "X65_X_ARAN",
                                                  "ALT82", "KOZEP2", "UNI2",
                                                  "KOZMUNKA", "MUNKA180",
                                                  "GAZFUTYN", "ALT_YN", "KORMABYN", "STADIONYN", "VAROSYN",
                                                  "DOCTOR1000","SZJA1000", "KULTREND10",
                                                  "GAZDSZR100")]))

exogen_vars <- data.table(data.frame(telepules[,c("POPULATION",
                                                  "N65_X_ARAN",
                                                  "UNI2",
                                                  "KOZMUNKA", "MUNKA180",
                                                  "GAZFUTYN", "ALT_YN", "STADIONYN", "VAROSYN",
                                                  "DOCTOR1000","SZJA1000", "KULTREND10",
                                                  "GAZDSZR100")]))

exogen_vars <- data.table(data.frame(telepules[,c("POPULATION",
                                                  "N0_17_ARAN",
                                                  "UNI2",
                                                  "KOZMUNKA", "MUNKA180",
                                                  "GAZFUTYN", "ALT_YN", "STADIONYN", "VAROSYN",
                                                  "DOCTOR1000","SZJA1000", "KULTREND10",
                                                  "CIVIL",
                                                  "GAZDSZR100")]))

exogen_vars <- data.table(data.frame(telepules[,c("POPULATION",
                                                  "X0_17_ARAN",
                                                  "UNI2",
                                                  "KOZMUNKA", "MUNKA180",
                                                  "GAZFUTYN", "ALT_YN", "STADIONYN", "VAROSYN",
                                                  "DOCTOR1000","SZJA1000", "KULTREND10",
                                                  "CIVIL",
                                                  "GAZDSZR100")]))

exogen_vars <- data.table(data.frame(telepules[,c("POPULATION",
                                                  "N0_17_ARAN",
                                                  "UNI2",
                                                  "KOZMUNKA",
                                                  "GAZFUTYN", "ALT_YN", "VAROSYN",
                                                  "DOCTOR1000","SZJA1000",
                                                  "CIVIL"
                                                  )]))
#OK norm ok, BP no
exogen_vars <- data.table(data.frame(telepules[,c("POPULATION",
                                                  "N65_X_ARAN",
                                                  "UNI2",
                                                  "GAZFUTYN", "ALT_YN", "VAROSYN",
                                                  "DOCTOR1000"
                                                  )]))

exogen_vars <- data.table(data.frame(telepules[,c("POPULATION",
                                                  "N65_X_ARAN",
                                                  "UNI2",
                                                  "KOZMUNKA", "MUNKA180",
                                                  "GAZFUTYN", "ALT_YN", "VAROSYN",
                                                  "DOCTOR1000"
                                                  
)]))

exogen_vars <- data.table(data.frame(telepules[,c("POPULATION",
                                                  "X65_X_ARAN",
                                                  "UNI2",
                                                  "KOZMUNKA",
                                                  "GAZFUTYN", "ALT_YN", "VAROSYN",
                                                  "SZJA1000"
                                                  
)]))

#CI 30
exogen_vars <- data.table(data.frame(telepules[,c("POPULATION",
                                                   "X0_17_ARAN", "X18_29_ARA",
                                                   "UNI2",
                                                   "KOZMUNKA", "MUNKA180",
                                                   "GAZFUTYN", "ALT_YN", "STADIONYN", "VAROSYN",
                                                   "DOCTOR1000","SZJA1000", "KULTREND10",
                                                   "GAZDSZRV10")]))

#
exogen_vars <- data.table(data.frame(telepules[,c("POPULATION",
                                                  "X0_17_ARAN",
                                                  "UNI2",
                                                  "KOZMUNKA", "MUNKA180",
                                                  "GAZFUTYN", "ALT_YN", "STADIONYN", "VAROSYN",
                                                  "SZJA1000", "KULTREND10"
                                                  )]))

exogen_vars <- data.table(data.frame(telepules[,c("POPULATION",
                                                  "X0_17_ARAN",
                                                  "UNI2",
                                                  "KOZMUNKA", "MUNKA180",
                                                  "GAZFUTYN", "ALT_YN", "VAROSYN",
                                                  "SZJA1000"
)]))

#summary(exogen_vars)
vars_reg <- cbind(data.table(log(data.frame(telepules[,"MGJL_100"])), exogen_vars))
vars_reg <- cbind(data.table(data.frame(telepules[,"MGJL_100"]), exogen_vars))
#vars_reg1 <- cbind(data.table(log(data.frame(telepules[,"RESZVETEL_"])), exogen_vars))

#Modell zero
reg.eq1 <- MGJL_100 ~ .

#VIF
#KMO
#CI

KMO(exogen_vars)



#OLS modell
OLS=lm(reg.eq1,data=vars_reg)
summary(OLS)
ols_coll_diag(OLS)

#Spatially Lagged X
SLX=lmSLX(reg.eq1, data = vars_reg, listw1)
summary(SLX)
#SAR
SAR=lagsarlm(reg.eq1,data=
               vars_reg, listw1)

summary(SAR, Nagelkerke = TRUE)

#modell diagnosztikák
bptest.Sarlm(SAR)
par(mfrow=c(1,1))
qqPlot(scale(SAR$residuals))
shapiro.test(SAR$residuals)
moran.test(SAR$residuals,listw1)

#SEM
SEM=errorsarlm(reg.eq1,data=vars_reg, listw1)
summary(SEM)

AIC(SAR, SEM)
BIC(SAR, SEM)
#Modell választás
AIC(OLS, SLX, SAR, SEM)
BIC(OLS, SLX, SAR, SEM)



#Spatial Durbin Error Model
SDEM=errorsarlm(reg.eq1, data=
                  vars_reg, listw1, etype="emixed")

#Spatial Durbin Model
SDM=lagsarlm(reg.eq1,
             data=vars_reg,listw1, type="mixed")

#Modell választás
AIC(OLS, SLX, SAR, SEM, SDEM, SDM)
BIC(OLS, SLX, SAR, SEM, SDEM, SDM)

spplot(telepules, "KOZMUNKA")
spplot(telepules, "MUNKA180")
spplot(telepules, "SZJA1000")
spplot(telepules, "GAZDSZR100")
spplot(telepules, "CIVIL")
spplot(telepules, "DOCTOR")
