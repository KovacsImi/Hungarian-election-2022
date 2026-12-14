library(rgdal)
library(spdep)
library(spatialreg)
library(data.table)
library(olsrr)
library(psych)
library(car)

#data
telepules22 <- readOGR(dsn = "Maps/telepules_BPker", layer = "telepules_thin_01_region")

#sulymatrix
queen.nb22=read.gal("Maps/telepules_BPker/telepules_thin_01_region.gal", region.id=telepules22$POLY_ID)
queen.listw22=nb2listw(queen.nb22)
listw22=nb2listw(queen.nb22)

# tizedes jegyek
options(scipen=7)

summary(telepules22)
names(telepules22)


# Exogen variables
exogen_vars220 <- data.table(data.frame(telepules22[,c("POPULATION",
                                                  "X0_17_ARAN", "X18_29_ARA", "X30_39_ARA", "X40_49_ARA", "X50_64_ARA", "X65_X_ARAN",
                                                  "ALT82", "KOZEP2", "UNI2",
                                                  "KOZMUNKA", "MUNKA180",
                                                  "GAZFUTYN", "ALT_YN", "KORMABYN", "STADIONYN", "VAROSYN",
                                                  "DOCTOR1000","SZJA1000", "KULTREND10",
                                                  "GAZDSZR100")]))

exogen_vars22 <- data.table(data.frame(telepules22[,c("POPULATION",
                                                  "N65_X_ARAN",
                                                  "UNI2",
                                                  "KOZMUNKA", "MUNKA180",
                                                  "GAZFUTYN", "ALT_YN", "STADIONYN", "VAROSYN",
                                                  "DOCTOR1000","SZJA1000", "KULTREND10",
                                                  "GAZDSZR100")]))

exogen_vars22 <- data.table(data.frame(telepules22[,c("POPULATION",
                                                  "N0_17_ARAN",
                                                  "UNI2",
                                                  "KOZMUNKA", "MUNKA180",
                                                  "GAZFUTYN", "ALT_YN", "STADIONYN", "VAROSYN",
                                                  "DOCTOR1000","SZJA1000", "KULTREND10",
                                                  "CIVIL",
                                                  "GAZDSZR100")]))

exogen_vars22 <- data.table(data.frame(telepules22[,c("POPULATION",
                                                  "X0_17_ARAN",
                                                  "UNI2",
                                                  "KOZMUNKA", "MUNKA180",
                                                  "GAZFUTYN", "ALT_YN", "STADIONYN", "VAROSYN",
                                                  "DOCTOR1000","SZJA1000", "KULTREND10",
                                                  "CIVIL",
                                                  "GAZDSZR100")]))

exogen_vars22 <- data.table(data.frame(telepules22[,c("POPULATION",
                                                  "N0_17_ARAN",
                                                  "UNI2",
                                                  "KOZMUNKA",
                                                  "GAZFUTYN", "ALT_YN", "VAROSYN",
                                                  "DOCTOR1000","SZJA1000",
                                                  "CIVIL"
                                                  )]))
#OK norm ok, BP no
exogen_vars22 <- data.table(data.frame(telepules22[,c("POPULATION",
                                                  "N65_X_ARAN",
                                                  "UNI2",
                                                  "GAZFUTYN", "ALT_YN", "VAROSYN",
                                                  "DOCTOR1000"
                                                  )]))

exogen_vars22 <- data.table(data.frame(telepules22[,c("POPULATION",
                                                  "N65_X_ARAN",
                                                  "UNI2",
                                                  "KOZMUNKA", "MUNKA180",
                                                  "GAZFUTYN", "ALT_YN", "VAROSYN",
                                                  "DOCTOR1000"
                                                  
)]))

exogen_vars22 <- data.table(data.frame(telepules22[,c("POPULATION",
                                                  "X65_X_ARAN",
                                                  "UNI2",
                                                  "KOZMUNKA",
                                                  "GAZFUTYN", "ALT_YN", "VAROSYN",
                                                  "SZJA1000"
                                                  
)]))

#CI 30
exogen_vars22 <- data.table(data.frame(telepules22[,c("POPULATION",
                                                   "X0_17_ARAN", "X18_29_ARA",
                                                   "UNI2",
                                                   "KOZMUNKA", "MUNKA180",
                                                   "GAZFUTYN", "ALT_YN", "STADIONYN", "VAROSYN",
                                                   "DOCTOR1000","SZJA1000", "KULTREND10",
                                                   "GAZDSZRV10")]))

#
exogen_vars22 <- data.table(data.frame(telepules22[,c("POPULATION",
                                                  "X0_17_ARAN",
                                                  "UNI2",
                                                  "KOZMUNKA", "MUNKA180",
                                                  "GAZFUTYN", "ALT_YN", "STADIONYN", "VAROSYN",
                                                  "SZJA1000", "KULTREND10"
                                                  )]))

exogen_vars22 <- data.table(data.frame(telepules22[,c("POPULATION",
                                                      "X65_X_ARAN",
                                                      "UNI2",
                                                      "KOZMUNKA", "MUNKA180",
                                                      "GAZFUTYN", "ALT_YN", "VAROSYN",
                                                      "SZJA1000"
)]))

exogen_vars22 <- data.table(data.frame(telepules22[,c("POPULATION",
                                                            "X0_17_ARAN",
                                                            "UNI2",
                                                            "SZJA1000",
                                                            "KOZMUNKA", "MUNKA180",
                                                            "GAZFUTYN", "ALT_YN", "VAROSYN"
                                                            
)]))

#summary(exogen_vars22)
#vars_reg22 <- cbind(data.table(log(data.frame(telepules22[,"MGJL_100"])), exogen_vars22))
vars_reg22 <- cbind(data.table(data.frame(telepules22[,"MGJL_100"]), exogen_vars22))
#vars_reg221 <- cbind(data.table(log(data.frame(telepules22[,"RESZVETEL_"])), exogen_vars22))

#Modell zero
reg.eq22 <- MGJL_100 ~ .

#VIF
#KMO
#CI

KMO(exogen_vars22)



#OLS22 modell
OLS22=lm(reg.eq22,data=vars_reg22)
summary(OLS22)
modell22_17 <- ols_coll_diag(OLS22)
modell22_65 <- ols_coll_diag(OLS22)
ols_coll_diag(OLS18)

modell22_17
modell22_65

#Spatially Lagged X
SLX22=lmSLX(reg.eq22, data = vars_reg22, listw22)
summary(SLX22)
#SAR22
SAR22=lagsarlm(reg.eq22,data=
               vars_reg22, listw22)

summary(SAR22, Nagelkerke = TRUE)

#modell diagnosztikák
bptest.SARlm(SAR22)
par(mfrow=c(1,1))
qqPlot(scale(SAR22$residuals))
shapiro.test(SAR22$residuals)
moran.test(SAR22$residuals,listw22)

#SEM22
SEM22=errorsarlm(reg.eq22,data=vars_reg22, listw22)
summary(SEM22)

AIC(SAR22, SEM22)
BIC(SAR22, SEM22)
#Modell választás
AIC(OLS22, SLX22, SAR22, SEM22)
BIC(OLS22, SLX22, SAR22, SEM22)

#Spatial Durbin Error Model
SDEM22=errorsarlm(reg.eq22, data=
                  vars_reg22, listw22, etype="emixed")

#Spatial Durbin Model
SDM22=lagsarlm(reg.eq22,
             data=vars_reg22,listw22, type="mixed")

#Modell választás
AIC(OLS22, SLX22, SAR22, SEM22, SDEM22, SDM22)
BIC(OLS22, SLX22, SAR22, SEM22, SDEM22, SDM22)

spplot(telepules22, "KOZMUNKA")
spplot(telepules22, "MUNKA180")
spplot(telepules22, "SZJA1000")
spplot(telepules22, "GAZDSZR100")
spplot(telepules22, "CIVIL")
spplot(telepules22, "DOCTOR")