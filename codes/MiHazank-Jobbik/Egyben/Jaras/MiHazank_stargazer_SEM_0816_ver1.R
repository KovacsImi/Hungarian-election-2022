library(stargazer)
library(glue)

summary(SEM18, Nagelkerke = TRUE)
summary(SEM22, Nagelkerke = TRUE)

stargazer(OLS18, OLS_AllCent18, SEM18, SEM_AllCent18, type = "text")
stargazer(OLS22, OLS_AllCent22, SEM22, SEM_AllCent22, type = "text")
stargazer(OLS18, OLS_AllCent18, SEM18, SEM_AllCent18
          ,OLS22, OLS_AllCent22, SEM22, SEM_AllCent22
          ,OLS18NoJobbik, OLS_AllCent18NoJobbik, SEM18NoJobbik, SEM_AllCent18NoJobbik
          ,omit.stat=c("LL","ser","f", "sigma2")
          ,type = "text", star.cutoffs = c(0.05, 0.01, 0.001))

stargazer(data.table(SAR_imp$res$direct, SAR_imp$res$indirect, SAR_imp$res$total), type = "text", summary = FALSE)

spplot(jaras18, "OSSZEFOGA3")
spplot(jaras18, "JOBBIK_ARA")
spplot(jaras22, "ELLEN_LA")


jaras22$ellenzekDIFF <- (jaras22$ELLEN_LA - jaras18$OSSZEFOGA3)
jaras22$ellenzekDIFF
spplot(jaras22, "ellenzekDIFF")

library(stargazer)
library(glue)
library(klaR)
#Stargazer
path <- "Stargazer/Ellenzek/Jaras/"
exogenVar <- "Ellenzek"
modellName <- "_SEM"
time <- format(Sys.time(),"_%Y_%m_%d_%H_%M_%S")
outType <- ".html"
outReg <- paste(glue("{path}{modellName}{time}{outType}"))
outAIC <- paste(glue("{path}{exogenVar}_AIC_BIC{time}{outType}"))

lambda_3d18 <- round(SEM18$lambda, digits = 3)
lambda_3d18NoJobbik <- round(SEM18NoJobbik$lambda, digits = 3)
lambda_3d22 <- round(SEM22$lambda, digits = 3)

summary(SEM18, Nagelkerke = TRUE)
nagelkerkeRound18 <- round( 0.67963 , digits = 3)
summary(SEM18NoJobbik, Nagelkerke = TRUE)
nagelkerkeRound18NoJobbik <- round( 0.87027 , digits = 3)
summary(SEM22, Nagelkerke = TRUE)
nagelkerkeRound22 <- round( 0.8172 , digits = 3)

stargazer (OLS18, OLS_AllCent18, SEM18, SEM_AllCent18
           ,OLS22, OLS_AllCent22, SEM22, SEM_AllCent22
           ,OLS18NoJobbik, OLS_AllCent18NoJobbik, SEM18NoJobbik, SEM_AllCent18NoJobbik, title="Regressziós modellek",
           dep.var.labels=c("Pszeudo Összefogás 2018","Összefogás 2022")
           ,covariate.labels = c("Constant"
                                ,"65 év felettiek aránya", 
                                "Felsőfokú végzettségűek aránya", 
                                "Lakónépesség száma", 
                                "1 főre jutó SZJA adóalap 1000 forintban",
                                "Gazdasági szervezetek száma 1000 főre")
           , add.lines = list(c("Nagelkerke R2", "", "", nagelkerkeRound18, nagelkerkeRound18, "", "", nagelkerkeRound22, nagelkerkeRound22)
                            ,c("Lambda", "",  "", lambda_3d18, lambda_3d18, "",  "", lambda_3d22, lambda_3d22))
           , column.labels=c("", "Standardizált", "", "Standardizált", "", "Standardizált", "", "Standardizált")
           , no.space = FALSE,  se = NULL
           ,intercept.top=TRUE, intercept.bottom=FALSE
           , star.cutoffs = c(0.05, 0.01, 0.001)
           , omit.stat=c("LL","ser","f", "sigma2", "AIC", "n")
           , type = "html"
           , out = outReg)




#AIC BIC
AICs18 <- AIC(OLS18, SLX18, SAR18, SEM18, SDEM18, SDM18)
BICs18 <- BIC(OLS18, SLX18, SAR18, SEM18, SDEM18, SDM18)
AICs22 <- AIC(OLS22, SLX22, SAR22, SEM22, SDEM22, SDM22)
BICs22 <- BIC(OLS22, SLX22, SAR22, SEM22, SDEM22, SDM22)
modell_valasztas <- data.table(Models= c("OLS", "SLX", "SAR", "SEM", "SDEM", "SDM"), 
                               df = AICs22$df , 
                               "AIC 2018" = AICs18$AIC, 
                               "BIC 2018" = BICs18$BIC, 
                               "AIC 2022" = AICs22$AIC, 
                               "BIC 2022" = BICs22$BIC )
stargazer(modell_valasztas, summary = FALSE, digits = 0
          #,type = "text") 
          ,out = outAIC)

#modell diagnosztikák
bp_value <- bptest.Sarlm(SEM)
bp_value
par(mfrow=c(1,1))
qqPlot(scale(SEM$residuals))
ks.test(SDM22$residuals, "pnorm",mean(SDM22$residuals) , sd(SDM22$residuals))
moran.test(SEM$residuals,listw1)

dep_var1 <- "reszvetel"
var_nev1 <- "Részvételi arány"

lm.morantest(OLS,listw1)
lm.LMtests(OLS,listw1,test=c("LMerr", "LMlag", "RLMerr", "RLMlag"))
ols_coll_diag(OLS)
cond.index(reg.eq22, vars_reg22)

#redis hist plot
g <- SEM22$residuals

h <- hist(g, breaks = 10, density = 10,
          col = "lightgray", xlab = "Accuracy", main = "Overall") 
xfit <- seq(min(g), max(g), length = 40) 
yfit <- dnorm(xfit, mean = mean(g), sd = sd(g)) 
yfit <- yfit * diff(h$mids[1:2]) * length(g) 
lines(xfit, yfit, col = "black", lwd = 2)


#Summaries
time <- format(Sys.time(),"_%Y_%m_%d_%H_%M_%S")
outType <- ".html"
outSumm2018 <- paste(glue("Stargazer/Summary/Jaras/Summary_exogen_2018{time}{outType}"))
outSumm2022 <- paste(glue("Stargazer/Summary/Jaras/Summary_exogen_2022{time}{outType}"))
#2022
exogen_vars22 <- data.table(data.frame(jaras22[,c("N65_X_ARAN", 
                                                  "UNI2",
                                                  "POPULATION",
                                                  "SZJA1000", 
                                                  "GZDSZRV100")]))

stargazer(exogen_vars22
          ,title = "A 2022-es választási modell exogén változóinak a leíró statisztikái"
          ,covariate.labels = c("65 év felettiek aránya 2021", 
                                "Felsőfokú végzettségűek aránya 2021", 
                                "Lakónépesség száma 2021", 
                                "1 főre jutó SZJA adóalap 1000 forintban 2020",
                                "Gazdasági szervezetek száma 1000 főre 2021")
          ,digits = 1
          ,type = outType,
          out = outSumm2018)

#2018
exogen_vars18 <- data.table(data.frame(jaras18[,c("K65XARA",
                                                  "UNI2",
                                                  "POPULATION",
                                                  "SZJAMUNK2",
                                                  "GAZD_SZER2")]))

stargazer(exogen_vars18
          ,title = "A 2018-as választási modell exogén változóinak a leíró statisztikái"
          ,covariate.labels = c("65 év felettiek aránya 2017", 
                                "Felsőfokú végzettségűek aránya 2017", 
                                "Lakónépesség száma 2017", 
                                "1 főre jutó SZJA adóalap 1000 forintban 2017",
                                "Gazdasági szervezetek száma 1000 főre 2017")
          ,digits = 1
          ,type = outType
          , summary = TRUE,
          out = outSumm2022)