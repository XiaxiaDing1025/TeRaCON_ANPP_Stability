
rm(list = ls())
library(data.table); library(dplyr);library(car);library(zoo);library(tidyr)
library(fastDummies);library(lmeresampler);library(lmerTest);library(lme4)
library(sjPlot)

##******************************SEM stability*********************************##
DFA <- fread('TeRaCON_Stability_HillDiversity_SR_Window5_Simple.csv')
DFA$MY <- scale(DFA$MY, center = T, scale = F)
options(max.print = 100000)


model1 <- lm(logTSbio ~ MSR+Asyn+ IniCWMpc1+ IniCWMpc2+IniSoilNetN+ IniSoilmoist1+ 
               ReCWMpc1+ReCWMpc2 + ReSoilNetN + ReSoilmoist1+AverageBackgroundRain+
               (CO2+N+Rain+Temp+CO2:N+CO2:Rain+CO2:Temp+N:Rain+N:Temp+Rain:Temp+
                  CO2:Rain:Temp+N:Rain:Temp+CO2:N:Rain+CO2:N:Temp )*MY , DFA)
summary(model1)
car::vif(model1)

model2 <- lm(logTSbio ~ MSR+Asyn+ IniCWMpc1+ IniCWMpc2+IniSoilNetN+ IniSoilmoist2+ 
               ReCWMpc1+ReCWMpc2 + ReSoilNetN + ReSoilmoist2+AverageBackgroundRain+
               (CO2+N+Rain+Temp+CO2:N+CO2:Rain+CO2:Temp+N:Rain+N:Temp+Rain:Temp+
                  CO2:Rain:Temp+N:Rain:Temp+CO2:N:Rain+CO2:N:Temp )*MY , DFA)
summary(model2)


model3 <- lm(logTSbio ~ MSR+Asyn+ IniCWMpc1+ IniCWMpc2+IniSoilNetN+ IniSoilmoist3+ 
               ReCWMpc1+ReCWMpc2 + ReSoilNetN + ReSoilmoist3+AverageBackgroundRain+
               (CO2+N+Rain+Temp+CO2:N+CO2:Rain+CO2:Temp+N:Rain+N:Temp+Rain:Temp+
                  CO2:Rain:Temp+N:Rain:Temp+CO2:N:Rain+CO2:N:Temp )*MY , DFA)
summary(model3)


model123 <- lm(logTSbio ~ MSR+Asyn+ IniCWMpc1+ IniCWMpc2+IniSoilNetN+ IniSoilmoist123+ 
                 ReCWMpc1+ReCWMpc2 + ReSoilNetN + ReSoilmoist123+AverageBackgroundRain+
                 (CO2+N+Rain+Temp+CO2:N+CO2:Rain+CO2:Temp+N:Rain+N:Temp+Rain:Temp+
                    CO2:Rain:Temp+N:Rain:Temp+CO2:N:Rain+CO2:N:Temp )*MY , DFA)
summary(model123)


tab_model(model1, model2, model3, model123,
          #dv.labels = c('Stability'),
          show.ci = F,
          show.p = T,
          show.intercept = T,
          show.reflvl = T, 
          show.re.var = T, 
          show.icc = F, 
          show.aic = T, 
          #order.terms = c(1, 2, 3, 8,10,6, 7,  4, 9, 5), 
          
          file = 'TableS4_stability_with_soilmoisture_at_different_layers.doc')

