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
#setwd("..")
getwd()
#setwd("Maps/jarasterkep_BPker")
jaras22 <- readOGR(dsn = "Maps/jarasterkep_BPker", layer = "jaras")

#sulymatrix
queen.R.nb22=poly2nb(jaras22)
queen.nb22=read.gal("Maps/jarasterkep_BPker/jaras.gal", region.id=jaras22$FIRST_JARA)
summary(queen.nb22)
queen.listw22=nb2listw(queen.nb22)
listw22= queen.listw22

#sci kikapcs 7 tizedesjegyig
options(scipen=7)
names(jaras22)

exogen_vars22 <- data.table(data.frame(jaras22[,c("N65_X_ARAN", 
                                              "UNI2",
                                              "POPULATION",
                                              "DOCTOR1000",
                                              "SZJA1000", 
                                              "GZDSZRV100")]))

#Végső modell
exogen_vars22 <- data.table(data.frame(jaras22[,c("N65_X_ARAN", 
                                              "UNI2",
                                              "POPULATION",
                                              "SZJA1000", 
                                              "GZDSZRV100")]))


exogen_vars22 <- data.table(data.frame(jaras22[,c("N65_XAR21", 
                                                  "UNI2",
                                                  "POP21",
                                                  "SZJA_2020", 
                                                  "GZDSZRV21")]))

names(jaras22)

# vars_reg22 <- cbind(data.table(data.frame(jaras22[,"MGJL_LA"]), exogen_vars22))
# reg.eq22 <- MGJL_LA~.

# vars_reg22 <- cbind(data.table(data.frame(jaras22[,"FIDESZ_LA"]), exogen_vars22))
# reg.eq22 <- FIDESZ_LA~.

# vars_reg22 <- cbind(data.table(data.frame(jaras22[,"ELLEN_LA"]), exogen_vars22))
# reg.eq22 <- ELLEN_LA~.

vars_reg22 <- cbind(data.table(data.frame(jaras22[,"MIHZNK_LA"]), exogen_vars22))
reg.eq22 <- MIHZNK_LA~.

# spplot(jaras22, "MGJL_LA")
# spplot(jaras22, "FIDESZ_LA")
# spplot(jaras22, "ELLEN_LA")
#spplot(jaras22, "MIHZNK_LA")

#stargazer(exogen_vars22, type = "text")
#summary(exogen_vars22)
#KMO(exogen_vars22)

#OLS modell
OLS22=lm(reg.eq22,data=vars_reg22)
summary(OLS22)
#vif(OLS22)
ols_coll_diag(OLS22)

#Spatial test
lm.morantest(OLS22,listw22)
lm.LMtests(OLS22,listw22,test=c("LMerr", "LMlag", "RLMerr", "RLMlag"))

#Spatially Lagged X
#RLMlag: SLX modell, 
#x-ek átlaga magyarázzák-e az y-t
SLX22=lmSLX(reg.eq22, data = vars_reg22, listw22)

# summary(SLX22)
# impacts(SLX22,listw=listw22)
#summary(impacts(SLX22,listw=listw22,R=500),zstats=TRUE)

#x-ek és xlag-ek
#xlag: a szomszédos területek átlagának a hatása
#X: direkt effect
#xlag: indirekt effects

#Spatial Lag Model
#Global Spatial model
#SAR Spatial Lag Model y = ??Wy + X? + ??
SAR22=lagsarlm(reg.eq22,data=
               vars_reg22, listw22)
summary(SAR22, Nagelkerke=TRUE)
SAR_imp <- impacts(SAR22,listw=listw22,R=500)
summary(SAR_imp)
summary(SAR_imp, zstats = TRUE)

#Spatial models
#interpretálhatóak 1-1-ben
SEM22=errorsarlm(reg.eq22, data=vars_reg22, listw22)
old <- summary(SEM22, Nagelkerke=TRUE)


#Spatial Durbin Error Model
SDEM22=errorsarlm(reg.eq22, data=
                  vars_reg22, listw22, etype="emixed")

#summary(SDEM22, Nagelkerke=TRUE)
# summary(impacts(SDEM22,listw=listw22,R=500),zstats=TRUE)

#Spatial Durbin Model
SDM22=lagsarlm(reg.eq22,
             data=vars_reg22,listw22, type="mixed")
#summary(SDM22, Nagelkerke=TRUE)
# summary(impacts(SDM22,listw=listw22,R=500),zstats=TRUE)

AIC(OLS22, SLX22, SAR22, SEM22, SDEM22, SDM22)
BIC(OLS22, SLX22, SAR22, SEM22, SDEM22, SDM22)

#modell diagnosztikák
bptest.Sarlm(SEM22)
par(mfrow=c(1,1))
qqPlot(scale(SEM22$residuals))
moran.test(SEM22$residuals,listw22)
ks.test(SEM22$residuals, "pnorm",mean(SEM22$residuals) , sd(SEM22$residuals))

#modell diagnosztikák
bptest.Sarlm(SAR22)
par(mfrow=c(1,1))
qqPlot(scale(SAR22$residuals))
moran.test(SAR22$residuals,listw22)
ks.test(SAR22$residuals, "pnorm",mean(SAR22$residuals) , sd(SAR22$residuals))
shapiro.test(SAR22$residuals)


#modell diagnosztikák
bptest.Sarlm(SDM22)
par(mfrow=c(1,1))
qqPlot(scale(SDM22$residuals))
moran.test(SDM22$residuals,listw22)

#ks teszt
# mintából átlag és szórás és ahhoz teszteljük
# illesztett tesztelés nem illesztett
ks.test(SEM22$residuals, "pnorm",mean(SEM22$residuals) , sd(SEM22$residuals))
shapiro.test(SEM22$residuals)



ks.test(SDM22$residuals, "pnorm",mean(SDM22$residuals) , sd(SDM22$residuals))
shapiro.test(SDM22$residuals)


#install.packages("klaR")
library(klaR)
cond.index(reg.eq22, vars_reg22)

#redis hist plot
g <- SEM22$residuals
h <- hist(g, breaks = 10, density = 10,
          col = "lightgray", xlab = "Accuracy", main = "Overall") 
xfit <- seq(min(g), max(g), length = 40) 
yfit <- dnorm(xfit, mean = mean(g), sd = sd(g)) 
yfit <- yfit * diff(h$mids[1:2]) * length(g) 
lines(xfit, yfit, col = "black", lwd = 2)

#Illesztett értékek plottlása
jaras22$fitted.values <- SEM22$fitted.values
spplot(jaras22, "fitted.values")
spplot(jaras22, "MGJL_LA")

choroLayer(spdf = jaras22, df = jaras22, var = "fitted.values", 
           legend.pos = "bottomright",
           legend.title.txt = var)

# spplot(jaras18, "JOBBIK_ARA")
# spplot(jaras22, "MIHZNK_LA")
# spplot(jaras22, "GZDSZRV21")
# MiHaz <- data.table(jaras22$JARASNEV, jaras22$MIHZNK_LA)
# MiHaz[order(V2)]
