library(stargazer)

lm.morantest(OLS,listw1)
lm.LMtests(OLS,listw1,test=c("LMerr", "LMlag", "RLMerr", "RLMlag"))

KMO(exogen_vars)
ols_coll_diag(OLS)

AIC(OLS, SLX, SAR, SEM, SDEM, SDM)
BIC(OLS, SLX, SAR, SEM, SDEM, SDM)

summary(SEM, Nakelkerke = TRUE)
stargazer(OLS, SEM, SEM_ExoCent, SEM_AllCent, title="Regressziós modellek",
          covariate.labels = c("50 és 64 év közöttiek aránya", "65 év felettiek aránya", 
                               "Középfokú végzettségűek aránya", "Felsőfokú végzettségűek aránya",
                               "Közfoglalkoztatottak aránya", "1 főre jutó SZJA adóalap 1000 Forintban", "Lakónépesség száma", "Város", "Van-e iskola", "Van-e gáz"), 
          add.lines = list(c("Nagelkerke R2","", "", "", "")), type = "text")


#modell diagnosztikák
bptest.Sarlm(SEM)
par(mfrow=c(1,1))
qqPlot(scale(SEM$residuals))
shapiro.test(SEM$residuals)
moran.test(SEM$residuals,listw1)