library(stargazer)
library(glue)
dep_var1 <- "reszvetel"
var_nev1 <- "Részvételi arány"

reg.eq1
SAR$rho
rho_3d <- round(SAR$rho, digits = 3)

summary(SAR, Nagelkerke = TRUE)
nagelkerkeRound <- round( 0.507 , digits = 3)

summary(SEM, Nakelkerke = TRUE)

stargazer(vars_reg[,1], digits = 1, out = "outputs/reszvet_telepules_summary.html")
stargazer(OLS, OLS_ExoCent, SAR, SAR_ExoCent, title="Regressziós modellek", dep.var.labels = var_nev1,
          covariate.labels = c("Lakónépesség száma",
                               "18 év alattiak aránya",
                               "Felsőfokú végzettségűek aránya",
                               "Közfoglalkoztatottak aránya",
                               "Nyilvántartott álláskeresők 1000 főre",
                               "Gázhálózat",
                               "Általános iskola",
                               "Város",
                               "1 főre jutó SZJA adóalap 1000 Forintban"),
                              add.lines = list(c("Nagelkerke R2","", "", nagelkerkeRound, nagelkerkeRound), c("ró", "", "", rho_3d, rho_3d))
                              ,column.labels=c("", "Exogén változók centrálva", "", "Exogén változók centrálva")
          ,no.space = TRUE,  se = NULL, report = "vc*"
          ,out= glue("outputs/{dep_var1}_telepules_SAR.html"))

stargazer(OLS, OLS_AllCent, SAR, SAR_AllCent, title="Regressziós modellek", dep.var.labels = var_nev1,
          covariate.labels = c("Lakónépesség száma",
                               "18 év alattiak aránya",
                               "Felsőfokú végzettségűek aránya",
                               "Közfoglalkoztatottak aránya",
                               "Nyilvántartott álláskeresők 1000 főre",
                               "Gázhálózat",
                               "Általános iskola",
                               "Város",
                               "1 főre jutó SZJA adóalap 1000 Forintban"),
          add.lines = list(c("Nagelkerke R2","", "", nagelkerkeRound, nagelkerkeRound), c("ró", "", "", rho_3d, rho_3d))
          ,column.labels=c("", "Standardizált", "", "Standardizált")
          ,no.space = TRUE,  se = NULL, report = "vc*"
          ,out= glue("outputs/{dep_var1}_telepules_SAR_AllCent.html"))


#modell diagnosztikák
bptest.Sarlm(SAR)
par(mfrow=c(1,1))
qqPlot(scale(SAR$residuals))
shapiro.test(SAR$residuals)
moran.test(SAR$residuals,listw1)

library(tseries)
jarque.bera.test(SAR$residuals)


#Direkt és indirekt hatások
#eredeti

effektek <- data.table(variables = c("Lakónépesség száma",
                                     "18 év alattiak aránya",
                                     "Felsőfokú végzettségűek aránya",
                                     "Közfoglalkoztatottak aránya",
                                     "Nyilvántartott álláskeresők 1000 főre",
                                     "Gázhálózat",
                                     "Általános iskola",
                                     "Város",
                                     "1 főre jutó SZJA adóalap 1000 Forintban")
                            , direct = SAR_imp$direct, indirect =  SAR_imp$indirect, total =  SAR_imp$total)

setnames(effektek, c("direct.V1", "indirect.V1", "total.V1") , c("direct", "indirect", "total"))
stargazer(effektek, summary = FALSE, align = TRUE,
          rownames = FALSE , out = glue("outputs/{dep_var1}_SAR_original_effects_0226.html"))

stargazer(SAR_imp_ExoCent$direct, SAR_imp_ExoCent$indirect, type = "text")

#exo centrált
effektek_cent <- data.table(variables = c("Lakónépesség száma",
                                          "18 év alattiak aránya",
                                          "Felsőfokú végzettségűek aránya",
                                          "Közfoglalkoztatottak aránya",
                                          "Nyilvántartott álláskeresők 1000 főre",
                                          "Gázhálózat",
                                          "Általános iskola",
                                          "Város",
                                          "1 főre jutó SZJA adóalap 1000 Forintban")
                            , direct = SAR_imp_ExoCent$direct, indirect =  SAR_imp_ExoCent$indirect, total =  SAR_imp_ExoCent$total)
setnames(effektek_cent, c("direct.V1", "indirect.V1", "total.V1") , c("direct", "indirect", "total"))
stargazer(effektek_cent, summary = FALSE, align = TRUE,
          rownames = FALSE, out = glue("outputs/{dep_var1}_SAR_exocent_effects_0705.html"))

stargazer(SAR_imp_ExoCent$direct, SAR_imp_ExoCent$indirect, type = "text")

#Standardizalt
effektek_standard <- data.table(variables = c("Lakónépesség száma",
                                              "18 év alattiak aránya",
                                              "Felsőfokú végzettségűek aránya",
                                              "Közfoglalkoztatottak aránya",
                                              "Nyilvántartott álláskeresők 1000 főre",
                                              "Gázhálózat",
                                              "Általános iskola",
                                              "Város",
                                              "1 főre jutó SZJA adóalap 1000 Forintban")
                            , direct = SAR_imp_AllCent$direct, indirect =  SAR_imp_AllCent$indirect, total =  SAR_imp_AllCent$total)
setnames(effektek_standard, c("direct.V1", "indirect.V1", "total.V1") , c("direct", "indirect", "total"))
stargazer(effektek_standard, summary = FALSE, align = TRUE,
          rownames = FALSE, out = glue("outputs/{dep_var1}_SAR_Allcent_effects_0705.html"))

stargazer(SAR_imp_AllCent$direct, SAR_imp_AllCent$indirect, type = "text")

#AIC BIC
AICs <- AIC(OLS, SLX, SAR, SEM, SDEM, SDM)
BICs <- BIC(OLS, SLX, SAR, SEM, SDEM, SDM)
rownames(AICs)
modell_valasztas <- data.table(Models= rownames(AICs), df = AICs$df, AIC = AICs$AIC, BIC = BICs$BIC)
stargazer(modell_valasztas, summary = FALSE, digits = 0, out = glue("outputs/{dep_var1}_AIC_SAR_telepules_0226.html"))
