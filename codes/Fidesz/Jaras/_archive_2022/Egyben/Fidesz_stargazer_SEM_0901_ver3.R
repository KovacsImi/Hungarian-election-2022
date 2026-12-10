library(stargazer)
library(glue)
library(klaR)
#Stargazer
summary(SEM18, Nagelkerke = TRUE)
nagelkerkeRound18 <- round( 0.69807 , digits = 2)
summary(SEM22, Nagelkerke = TRUE)
nagelkerkeRound22 <- round( 0.81974 , digits = 2)

exogenVar <- "Fidesz"
modellName <- "_SEM"
depTitel <- c("Fidesz-KDNP listás eredményei 2018","Fidesz-KDNP listás eredményei 2022")

path <- glue("Stargazer/{exogenVar}/Jaras/")
time <- format(Sys.time(),"_%Y_%m_%d_%H_%M_%S")
outType <- "html"
outReg <- paste(glue("{path}{exogenVar}{modellName}{time}.{outType}"))
outReg_ver2 <- paste(glue("{path}{exogenVar}{modellName}_ver2{time}.{outType}"))
outAIC <- paste(glue("{path}{exogenVar}_AIC_BIC{time}.{outType}"))

lambda_3d18 <- round(SEM18$lambda, digits = 2)
lambda_3d22 <- round(SEM22$lambda, digits = 2)

stargazer ( OLS18, OLS_AllCent18, SEM18, SEM_AllCent18
           ,OLS22, OLS_AllCent22, SEM22, SEM_AllCent22
           , title="Regressziós modellek",
           dep.var.labels= depTitel
           ,covariate.labels = c("Constant"
                                ,"65 év felettiek aránya", 
                                "Felsőfokú végzettségűek aránya", 
                                "Lakónépesség száma", 
                                "1 főre jutó SZJA adóalap 1000 forintban",
                                "Gazdasági szervezetek száma 1000 főre")
           , add.lines = list(c("Nagelkerke R2", "", "", nagelkerkeRound18, nagelkerkeRound18, "", "", nagelkerkeRound22, nagelkerkeRound22)
                            ,c("Lambda", "",  "", lambda_3d18, lambda_3d18, "",  "", lambda_3d22, lambda_3d22))
           , column.labels=c("", "Standardizált", "", "Standardizált", "", "Standardizált", "", "Standardizált")
           , no.space = TRUE,  se = NULL
           ,intercept.top=TRUE, intercept.bottom=FALSE
           , star.cutoffs = c(0.05, 0.01, 0.001)
           , omit.stat=c("LL","ser","f", "sigma2", "AIC", "n", "wald", "lr")
           , digits = 2
           , align = TRUE
           , type = "html"
           , out = outReg)

stargazer (OLS18, OLS_AllCent18, SEM18, SEM_AllCent18
           ,OLS22, OLS_AllCent22, SEM22, SEM_AllCent22
           ,title="Regressziós modellek",
           dep.var.labels= depTitel
           ,covariate.labels = c("Constant"
                                 ,"65 év felettiek aránya", 
                                 "Felsőfokú végzettségűek aránya", 
                                 "Lakónépesség száma", 
                                 "1 főre jutó SZJA adóalap 1000 forintban",
                                 "Gazdasági szervezetek száma 1000 főre")
           , add.lines = list(c("Nagelkerke R2", "", "", nagelkerkeRound18, nagelkerkeRound18, "", "", nagelkerkeRound22, nagelkerkeRound22)
                              ,c("Lambda", "",  "", lambda_3d18, lambda_3d18, "",  "", lambda_3d22, lambda_3d22))
           , column.labels=c("", "Standardizált", "", "Standardizált", "", "Standardizált", "", "Standardizált")
           , no.space = TRUE,  se = NULL,  report = "vc*"
           ,intercept.top=TRUE, intercept.bottom=FALSE
           , star.cutoffs = c(0.05, 0.01, 0.001)
           , omit.stat=c("LL","ser","f", "sigma2", "AIC", "n", "wald", "lr")
           , digits = 2
           , align = TRUE
           , type = "html"
           , out = outReg_ver2)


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
