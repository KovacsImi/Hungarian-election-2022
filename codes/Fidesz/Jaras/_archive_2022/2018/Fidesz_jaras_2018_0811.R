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
#setwd("Maps/2018/jarasterkep_BPker_2018")
jaras18 <- readOGR(dsn = "Maps/2018/jarasterkep_BPker_2018", layer = "jaras")
#sulymatrix
queen.R.nb=poly2nb(jaras18)
queen.nb18=read.gal("Maps/2018/jarasterkep_BPker_2018/jaras.gal", region.id=jaras18$FIRST_JARA)
summary(queen.nb18)
queen.listw18=nb2listw(queen.nb18)
listw18= queen.listw18

#sci kikapcs 7 tizedesjegyig
options(scipen=7)
names(jaras18)

# Ci = 30 tökéletes?
exogen_vars18 <- data.table(data.frame(jaras18[,c("K65XARA",
                                              "KOZFOGARA",
                                              "POPULATION",
                                              "SZJAMUNK")]))

#Végső modell!
exogen_vars18 <- data.table(data.frame(jaras18[,c("K65XARA",
                                              "KOZFOGARA",
                                              "POPULATION",
                                              "SZJAMUNK2",
                                              "VAROSARANY")]))
#2022-es varaiables
exogen_vars18 <- data.table(data.frame(jaras18[,c("K65XARA",
                                                  "UNI2",
                                                  "POPULATION",
                                                  "SZJAMUNK2",
                                                  "GAZD_SZER2")]))

names(jaras18)
# vars_reg18 <- cbind(data.table(data.frame(jaras18[,"RESZVETEL_"]), exogen_vars18))
# reg.eq18 <- RESZVETEL_~.

vars_reg18 <- cbind(data.table(data.frame(jaras18[,"FIDESZ_AR2"]), exogen_vars18))
reg.eq18 <- FIDESZ_AR2~.

# vars_reg18 <- cbind(data.table(data.frame(jaras18[,"JOBBIK_ARA"]), exogen_vars18))
# reg.eq18 <- JOBBIK_ARA~.

# stargazer(exogen_vars18, type = "text")
#summary(exogen_vars18)
KMO(exogen_vars18)

#OLS modell
OLS18=lm(reg.eq18,data=vars_reg18)
summary(OLS18)
vif(OLS18)
ols_coll_diag(OLS18)

#Spatial test
lm.morantest(OLS18,listw18)
lm.LMtests(OLS18,listw18,test=c("LMerr", "LMlag", "RLMerr", "RLMlag"))

#Spatially Lagged X
#RLMlag: SLX modell, 
#x-ek átlaga magyarázzák-e az y-t
SLX18=lmSLX(reg.eq18, data = vars_reg18, listw18)

# summary(SLX18)
# impacts(SLX18,listw=listw18)
#summary(impacts(SLX18,listw=listw18,R=500),zstats=TRUE)

#x-ek és xlag-ek
#xlag: a szomszédos területek átlagának a hatása
#X: direkt effect
#xlag: indirekt effects

#Spatial Lag Model
#Global Spatial model
#SAR Spatial Lag Model y = ??Wy + X? + ??
SAR18=lagsarlm(reg.eq18,data=
               vars_reg18, listw18)
# summary(SAR18, Nagelkerke=TRUE)
# SAR_imp <- impacts(SAR18,listw=listw18,R=500)
# summary(SAR_imp)
# summary(SAR_imp, zstats = TRUE)

#Spatial models
#interpretálhatóak 1-1-ben
SEM18=errorsarlm(reg.eq18, data=vars_reg18, listw18)
# summary(SEM18, Nagelkerke=TRUE)


#Spatial Durbin Error Model
SDEM18=errorsarlm(reg.eq18, data=
                  vars_reg18, listw18, etype="emixed")

#summary(SDEM18, Nagelkerke=TRUE)
# summary(impacts(SDEM18,listw=listw18,R=500),zstats=TRUE)

#Spatial Durbin Model
SDM18=lagsarlm(reg.eq18,
             data=vars_reg18,listw18, type="mixed")
#summary(SDM18, Nagelkerke=TRUE)
# summary(impacts(SDM18,listw=listw18,R=500),zstats=TRUE)

AIC(OLS18, SLX18, SAR18, SEM18, SDEM18, SDM18)
BIC(OLS18, SLX18, SAR18, SEM18, SDEM18, SDM18)



library(klaR)
cond.index(reg.eq18, vars_reg18)
#modell diagnosztikák
bptest.Sarlm(SEM18)
par(mfrow=c(1,1))
qqPlot(scale(SEM18$residuals))
moran.test(SEM18$residuals,listw18)
#ks teszt
# mintából átlag és szórás és ahhoz teszteljük
# illesztett tesztelés nem illesztett
ks.test(SEM18$residuals, "pnorm",mean(SEM18$residuals) , sd(SEM18$residuals))
shapiro.test(SEM18$residuals)


#redis hist plot
g <- SEM18$residuals
h <- hist(g, breaks = 10, density = 10,
          col = "lightgray", xlab = "Accuracy", main = "Overall") 
xfit <- seq(min(g), max(g), length = 40) 
yfit <- dnorm(xfit, mean = mean(g), sd = sd(g)) 
yfit <- yfit * diff(h$mids[1:2]) * length(g) 
lines(xfit, yfit, col = "black", lwd = 2)

#Illesztett értékek plottlása
jaras18$fitted.values <- SEM18$fitted.values
spplot(jaras18, "fitted.values")
spplot(jaras18, "FIDESZ_AR2")
choroLayer(spdf = jaras18, df = jaras18, var = "fitted.values", 
           legend.pos = "bottomright",
           legend.title.txt = var)

# spplot(jaras18, "K65XARA")
# spplot(jaras18, "KOZFOGARA")
# spplot(jaras18, "POPULATION")
# spplot(jaras18, "SZJAMUNK2")
# spplot(jaras18, "VAROSARANY")
# spplot(jaras18, "GAZD_SZER2")
# 
# spplot(jaras18, "RESZVETEL_")
# spplot(jaras18, "FIDESZ_AR2")
# spplot(jaras18, "OSSZEFOGA3")
# spplot(jaras18, "OSSZF_JOBB")
# spplot(jaras18, "JOBBIK_ARA")
# spplot(jaras22, "MIHZNK_LA")
# 
# spplot(jaras18, "OSSZEFOGA3")
# spplot(jaras18, "OSSZF_JOBB")
# spplot(jaras22, "ELLEN_LA")