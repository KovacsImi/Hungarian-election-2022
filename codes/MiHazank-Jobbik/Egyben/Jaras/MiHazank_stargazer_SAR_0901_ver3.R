library(stargazer)
library(glue)
library(klaR)
#Stargazer
summary(SAR18, Nagelkerke = TRUE)
nagelkerkeRound18 <- round( 0.62724 , digits = 2)
summary(SAR22, Nagelkerke = TRUE)
nagelkerkeRound22 <- round( 0.51749 , digits = 2)

exogenVar <- "MiHazank_Jobbik"
modellName <- "_SAR"
depTitel <- c("Jobbik listás eredményei 2018","Mi Hazánk listás eredményei 2022")

path <- glue("Stargazer/{exogenVar}/Jaras/")
time <- format(Sys.time(),"_%Y_%m_%d_%H_%M_%S")
outType <- "html"
outReg <- paste(glue("{path}{exogenVar}{modellName}{time}.{outType}"))
outReg_ver2 <- paste(glue("{path}{exogenVar}{modellName}_ver2{time}.{outType}"))
outAIC <- paste(glue("{path}{exogenVar}_AIC_BIC{time}.{outType}"))

rho_3d18 <- round(SAR18$rho, digits = 2)
rho_3d22 <- round(SAR22$rho, digits = 2)

stargazer ( OLS18, OLS_AllCent18, SAR18, SAR_AllCent18
           ,OLS22, OLS_AllCent22, SAR22, SAR_AllCent22
           , title="Regressziós modellek",
           dep.var.labels= depTitel
           ,covariate.labels = c("Constant"
                                ,"65 év felettiek aránya", 
                                "Felsőfokú végzettségűek aránya", 
                                "Lakónépesség száma", 
                                "1 főre jutó SZJA adóalap 1000 forintban",
                                "Gazdasági szervezetek száma 1000 főre")
           , add.lines = list(c("Nagelkerke R2", "", "", nagelkerkeRound18, nagelkerkeRound18, "", "", nagelkerkeRound22, nagelkerkeRound22)
                            ,c("Rho", "",  "", rho_3d18, rho_3d18, "",  "", rho_3d22, rho_3d22))
           , column.labels=c("", "Standardizált", "", "Standardizált", "", "Standardizált", "", "Standardizált")
           , no.space = TRUE,  se = NULL
           ,intercept.top=TRUE, intercept.bottom=FALSE
           , star.cutoffs = c(0.05, 0.01, 0.001)
           , digits = 2
           , align = TRUE
           , omit.stat=c("LL","ser","f", "sigma2", "AIC", "n", "wald", "lr")
           , type = "html"
           , out = outReg)



stargazer ( OLS18, OLS_AllCent18, SAR18, SAR_AllCent18
           ,OLS22, OLS_AllCent22, SAR22, SAR_AllCent22
           , title="Regressziós modellek",
           dep.var.labels= depTitel
           ,covariate.labels = c("Constant"
                                ,"65 év felettiek aránya", 
                                "Felsőfokú végzettségűek aránya", 
                                "Lakónépesség száma", 
                                "1 főre jutó SZJA adóalap 1000 forintban",
                                "Gazdasági szervezetek száma 1000 főre")
           , add.lines = list(c("Nagelkerke R2", "", "", nagelkerkeRound18, nagelkerkeRound18, "", "", nagelkerkeRound22, nagelkerkeRound22)
                            ,c("Rho", "",  "", rho_3d18, rho_3d18, "",  "", rho_3d22, rho_3d22))
           , column.labels=c("", "Standardizált", "", "Standardizált", "", "Standardizált", "", "Standardizált")
           , no.space = TRUE,  se = NULL,  report = "vc*"
           ,intercept.top=TRUE, intercept.bottom=FALSE
           , star.cutoffs = c(0.05, 0.01, 0.001)
           , omit.stat=c("LL","ser","f", "sigma2", "AIC", "n", "wald", "lr")
           , digits = 2
           , align = TRUE
           , type = "html"
           , out = outReg_ver2)

#Direct and indirect effects

outEffects18 <-  glue("{path}Jobbik_SAR_Effects18{time}.{outType}")
outEffects22 <-  glue("{path}MiHazank_SAR_Effects22{time}.{outType}")
outEffects18Stand <- glue("{path}Jobbik_SAR_Effects18Stand{time}.{outType}")
outEffects22Stand <- glue("{path}MiHazank_SAR_Effects22Stand{time}.{outType}")

#2018
effektek18 <- data.table(variables = c("65 év felettiek aránya",
                                     "Felsőfokú végzettségűek aránya",
                                     "Lakónépesség száma",
                                     "1 főre jutó SZJA adóalap 1000 forintban",
                                     "Gazdasági szervezetek száma 1000 főre")
                       , direct = SAR_imp18$res$direct, indirect =  SAR_imp18$res$indirect, total =  SAR_imp18$res$total)
setnames(effektek18, c("direct.V1", "indirect.V1", "total.V1") , c("direct", "indirect", "total"))
stargazer(effektek18, summary = FALSE, align = TRUE,
          rownames = FALSE 
          , title = "Jobbik SAR modell együtthatói 2018"
          , digits = 2
          , out = outEffects18)

effektek18Stand <- data.table(variables = c("65 év felettiek aránya",
                                       "Felsőfokú végzettségűek aránya",
                                       "Lakónépesség száma",
                                       "1 főre jutó SZJA adóalap 1000 forintban",
                                       "Gazdasági szervezetek száma 1000 főre")
                         , direct = SAR_AllCent18_imp$res$direct, indirect =  SAR_AllCent18_imp$res$indirect, total =  SAR_AllCent18_imp$res$total)
setnames(effektek18Stand, c("direct.V1", "indirect.V1", "total.V1") , c("direct", "indirect", "total"))
stargazer(effektek18Stand, summary = FALSE, align = TRUE,
          rownames = FALSE 
          , title = "Jobbik SAR modell standardizált együtthatói 2018"
          , digits = 2
          , out = outEffects18Stand)


#2022
effektek22 <- data.table(variables = c("65 év felettiek aránya",
                                     "Felsőfokú végzettségűek aránya",
                                     "Lakónépesség száma",
                                     "1 főre jutó SZJA adóalap 1000 forintban",
                                     "Gazdasági szervezetek száma 1000 főre")
                       , direct = SAR_imp22$res$direct, indirect =  SAR_imp22$res$indirect, total =  SAR_imp22$res$total)
setnames(effektek22, c("direct.V1", "indirect.V1", "total.V1") , c("direct", "indirect", "total"))
stargazer(effektek22, summary = FALSE, align = TRUE,
          rownames = FALSE 
          , title = "Mi Hazánk SAR modell együtthatói 2022"
          , digits = 2
          , out = outEffects22)

effektek22Stand <- data.table(variables = c("65 év felettiek aránya",
                                       "Felsőfokú végzettségűek aránya",
                                       "Lakónépesség száma",
                                       "1 főre jutó SZJA adóalap 1000 forintban",
                                       "Gazdasági szervezetek száma 1000 főre")
                          , direct = SAR_AllCent22_imp$res$direct, indirect =  SAR_AllCent22_imp$res$indirect, total =  SAR_AllCent22_imp$res$total)
setnames(effektek22Stand, c("direct.V1", "indirect.V1", "total.V1") , c("direct", "indirect", "total"))
stargazer(effektek22Stand, summary = FALSE, align = TRUE,
          rownames = FALSE 
          , title = "Mi Hazánk SAR modell standardizált együtthatói 2022"
          , digits = 2
          , out = outEffects22Stand)


#AIC BIC
AICs18 <- AIC(OLS18, SLX18, SAR18, SEM18, SDEM18, SDM18)
BICs18 <- BIC(OLS18, SLX18, SAR18, SEM18, SDEM18, SDM18)
AICs22 <- AIC(OLS22, SLX22, SAR22, SEM22, SDEM22, SDM22)
BICs22 <- BIC(OLS22, SLX22, SAR22, SEM22, SDEM22, SDM22)
modell_valasztas <- data.table(Models= c("OLS", "SLX", "SAR", "SEM", "SDEM", "SDM"), 
                               df = AICs22$df , 
                               "Jobbik AIC 2018" = AICs18$AIC, 
                               "Jobbik BIC 2018" = BICs18$BIC, 
                               "Mi Hazánk AIC 2022" = AICs22$AIC, 
                               "Mi Hazánk BIC 2022" = BICs22$BIC )
stargazer(modell_valasztas, summary = FALSE, digits = 0
          #,type = "text") 
          ,out = outAIC)
