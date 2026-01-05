
rm(list = ls())
library(semEff)
library(data.table); library(dplyr);library(car);library(zoo);library(tidyr)
library(fastDummies);library(lmeresampler);library(lmerTest);library(lme4)
library(ggplot2);library(piecewiseSEM);library(slider);library(openxlsx)

##******************************SEM stability*********************************##
DFA <- fread('TeRaCON_Stability_HillDiversity_SR_Window5_Simple.csv')
DFA$MY <- scale(DFA$MY, center = T, scale = F)
options(max.print = 100000)

TSsem3 <- piecewiseSEM::psem(
  lm(logTSbio ~ IniCWMpc1+ IniCWMpc2+ ReCWMpc1+ReCWMpc2 + 
       IniSoilNetN+ IniSoilmoist2+ReSoilNetN + ReSoilmoist2+Asyn+AverageBackgroundRain+
       (CO2+N+Rain+Temp+CO2:N+CO2:Rain+CO2:Temp+N:Rain+N:Temp+Rain:Temp+
          CO2:Rain:Temp+N:Rain:Temp+CO2:N:Rain+CO2:N:Temp )*MY , DFA),
  
  lm(Asyn ~ MSR+IniCWMpc1+ IniCWMpc2+ ReCWMpc1+ReCWMpc2 + 
       IniSoilNetN+ IniSoilmoist2+ReSoilNetN + ReSoilmoist2+AverageBackgroundRain+
       (CO2+N+Rain+Temp+CO2:N+CO2:Rain+CO2:Temp+N:Rain+N:Temp+Rain:Temp+
          CO2:Rain:Temp+N:Rain:Temp+CO2:N:Rain+CO2:N:Temp)*MY , DFA),
  
  lm(MSR ~ IniCWMpc1+ IniCWMpc2+ ReCWMpc1+ReCWMpc2 + 
       IniSoilNetN+ IniSoilmoist2+ReSoilNetN + ReSoilmoist2+AverageBackgroundRain+
       (CO2+N+Rain+Temp+CO2:N+CO2:Rain+CO2:Temp+N:Rain+N:Temp+Rain:Temp+
          CO2:Rain:Temp+N:Rain:Temp+CO2:N:Rain+CO2:N:Temp)*MY , DFA),
  
  lm(ReCWMpc1 ~ IniCWMpc1+IniSoilNetN+ IniSoilmoist2+AverageBackgroundRain+
       (CO2+N+Rain+Temp+CO2:N+CO2:Rain+CO2:Temp+N:Rain+N:Temp+Rain:Temp+
          CO2:Rain:Temp+N:Rain:Temp+CO2:N:Rain+CO2:N:Temp)*MY , DFA),
  
  lm(ReCWMpc2 ~ IniCWMpc2+IniSoilNetN+ IniSoilmoist2+AverageBackgroundRain+
       (CO2+N+Rain+Temp+CO2:N+CO2:Rain+CO2:Temp+N:Rain+N:Temp+Rain:Temp+
          CO2:Rain:Temp+N:Rain:Temp+CO2:N:Rain+CO2:N:Temp)*MY , DFA),
  
  
  lm(ReSoilNetN ~ IniCWMpc1+ IniCWMpc2+ ReCWMpc1+ReCWMpc2 + IniSoilNetN+AverageBackgroundRain+
       (CO2+N+Rain+Temp+CO2:N+CO2:Rain+CO2:Temp+N:Rain+N:Temp+Rain:Temp+
          CO2:Rain:Temp+N:Rain:Temp+CO2:N:Rain+CO2:N:Temp)*MY , DFA),
  
  lm(ReSoilmoist2 ~IniCWMpc1+ IniCWMpc2+ ReCWMpc1+ReCWMpc2 + IniSoilmoist2+AverageBackgroundRain+
       (CO2+N+Rain+Temp+CO2:N+CO2:Rain+CO2:Temp+N:Rain+N:Temp+Rain:Temp+
          CO2:Rain:Temp+N:Rain:Temp+CO2:N:Rain+CO2:N:Temp)*MY , DFA),
  
  MSR %~~% logTSbio, 
  MSR %~~% MY, 
  ReCWMpc2 %~~% ReCWMpc1, 
  ReSoilNetN %~~% IniSoilNetN, 
  ReCWMpc1 %~~% IniCWMpc1,
  ReCWMpc2 %~~% IniCWMpc2,
  ReSoilmoist2 %~~% IniSoilmoist2
  
)
summary(TSsem3)
AIC(TSsem3)



Fi_TSsem3 <- piecewiseSEM::psem(
  lm(logTSbio ~ MSR+ IniCWMpc1+ IniCWMpc2+IniSoilNetN +IniSoilmoist2+ ReSoilmoist2+ 
        Asyn+AverageBackgroundRain+MY+CO2+N+Rain+Temp+
        CO2:N+CO2:Rain+ Rain:Temp+N:Temp+N:Rain+
        Rain:MY +CO2:N:Rain+ CO2:N:MY, DFA),
  
  
  lm(Asyn ~ MSR+ IniCWMpc2+ReCWMpc2+IniSoilmoist2+
       MY+CO2+N+Rain+Temp+
       CO2:N+CO2:Rain+ Rain:Temp+N:Temp+N:Rain+Rain:Temp+ CO2:Temp+
       CO2:MY + N:MY + Temp:MY + Rain:MY +
       CO2:Rain:Temp+N:Rain:Temp+ CO2:N:Temp+
       CO2:N:Rain:MY, DFA ),
  
  
  lm(MSR~ IniCWMpc1+ IniCWMpc2+MY+CO2+N+Rain+Temp+
       CO2:N+CO2:Rain+ Rain:Temp+N:Temp+N:Rain+Rain:Temp+ CO2:Temp+
       CO2:MY + N:MY + Temp:MY + Rain:MY +
       N:Rain:Temp+ CO2:N:Rain+CO2:N:Temp+CO2:Rain:Temp+ 
       CO2:N:MY+ N:Rain:MY, DFA),
  
  lm(ReCWMpc1 ~ IniCWMpc1+MY+ CO2+N+Rain+Temp+N:Rain+N:Rain:MY+N:Temp, DFA),
  lm(ReCWMpc2 ~ IniCWMpc2+IniSoilNetN+CO2+N+Rain+Temp, DFA),
  
  lm(ReSoilmoist2 ~ReCWMpc1+ IniSoilmoist2+AverageBackgroundRain+MY+ CO2+N+Rain+Temp, DFA),
  
  
  MSR %~~% ReCWMpc2,
  MSR %~~% ReCWMpc1,
  MSR %~~% IniCWMpc1,
  MSR %~~% IniCWMpc2,
  ReCWMpc1 %~~% ReCWMpc2,
  ReCWMpc1 %~~% IniCWMpc1,
  ReCWMpc2 %~~% IniCWMpc2,
  ReSoilmoist2 %~~% IniSoilmoist2
  
)
summary(Fi_TSsem3)



system.time(
  TSsem.bootraw <- bootEff(Fi_TSsem3, R = 1000, seed = 13, parallel = "no", incl.raw = TRUE)
)
eff_raw <- semEff(TSsem.bootraw, use.raw = TRUE)
summary(eff_raw)


wb <- createWorkbook()
for (resp_name in names(eff_raw$Summary)) {
  df <- eff_raw$Summary[[resp_name]]
  if (is.data.frame(df)) {
    addWorksheet(wb, resp_name)
    writeData(wb, sheet = resp_name, df)
  }
}

saveWorkbook(wb, "Taracon_TS_MSR_all_raw_outputs.xlsx", overwrite = TRUE)

COEF_TSsem <- coefs(Fi_TSsem3)
fwrite(COEF_TSsem, "TeRaCON_Summary_TSsem_MSR.csv")


###****************************Mean productivity*******************************##
Meansem <- piecewiseSEM::psem(
  lm(logMeanbio ~ MSR+ IniCWMpc1+ IniCWMpc2+ ReCWMpc1+ReCWMpc2 + 
       IniSoilNetN+ IniSoilmoist2+ReSoilNetN + ReSoilmoist2+AverageBackgroundRain+
       (CO2+N+Rain+Temp+CO2:N+CO2:Rain+CO2:Temp+N:Rain+N:Temp+Rain:Temp+
          CO2:Rain:Temp+N:Rain:Temp+CO2:N:Rain+CO2:N:Temp )*MY , DFA),
  
  lm(MSR~ IniCWMpc1+ IniCWMpc2+MY+CO2+N+Rain+Temp+
       CO2:N+CO2:Rain+ Rain:Temp+N:Temp+N:Rain+Rain:Temp+ CO2:Temp+
       CO2:MY + N:MY + Temp:MY + Rain:MY +
       N:Rain:Temp+ CO2:N:Rain+CO2:N:Temp+CO2:Rain:Temp+ 
       CO2:N:MY+ N:Rain:MY, DFA),
  
  lm(ReCWMpc1 ~ IniCWMpc1+MY+ CO2+N+Rain+Temp+N:Rain+N:Rain:MY+N:Temp, DFA),
  lm(ReCWMpc2 ~ IniCWMpc2+IniSoilNetN+CO2+N+Rain+Temp, DFA),
  
  lm(ReSoilmoist2 ~ReCWMpc1+ IniSoilmoist2+AverageBackgroundRain+MY+ CO2+N+Rain+Temp, DFA),
  
  
  lm(ReSoilNetN ~ IniCWMpc1+ IniCWMpc2+ ReCWMpc1+ReCWMpc2 + IniSoilNetN+AverageBackgroundRain+
       (CO2+N+Rain+Temp+CO2:N+CO2:Rain+CO2:Temp+N:Rain+N:Temp+Rain:Temp+
          CO2:Rain:Temp+N:Rain:Temp+CO2:N:Rain+CO2:N:Temp)*MY , DFA),
  
  
  ReCWMpc2 %~~% ReCWMpc1, 
  ReSoilNetN %~~% IniSoilNetN, 
  ReCWMpc1 %~~% IniCWMpc1,
  ReCWMpc2 %~~% IniCWMpc2,
  ReSoilmoist2 %~~% IniSoilmoist2
  
)
summary(Meansem)




Fi_Meansem3 <- piecewiseSEM::psem(
  lm(logMeanbio ~ IniCWMpc1+ IniCWMpc2+ReCWMpc1+ ReCWMpc2+
       IniSoilmoist2 + ReSoilmoist2+IniSoilNetN+AverageBackgroundRain+MY+CO2+N+Rain+Temp+ 
       CO2:N+ N:Temp+N:Rain+CO2:N:Temp, DFA),
  
  lm(ReCWMpc1 ~ IniCWMpc1+MY+ CO2+N+Rain+Temp+N:Rain+N:Rain:MY+N:Temp, DFA),
  lm(ReCWMpc2 ~ IniCWMpc2+IniSoilNetN+CO2+N+Rain+Temp, DFA),
  
  lm(ReSoilmoist2 ~ReCWMpc1+ IniSoilmoist2+AverageBackgroundRain+MY+ CO2+N+Rain+Temp, DFA),
  
  ReCWMpc2 %~~% ReCWMpc1, 
  ReCWMpc1 %~~% IniCWMpc1,
  ReCWMpc2 %~~% IniCWMpc2,
  ReSoilmoist2 %~~% IniSoilmoist2)
summary(Fi_Meansem3)


system.time(
  ANPPsem.bootraw <- bootEff(Fi_Meansem3, R = 1000, seed = 13, parallel = "no", incl.raw = TRUE)
)
eff_raw <- semEff(ANPPsem.bootraw, use.raw = TRUE)
summary(eff_raw)


wb <- createWorkbook()
for (resp_name in names(eff_raw$Summary)) {
  df <- eff_raw$Summary[[resp_name]]
  if (is.data.frame(df)) {
    addWorksheet(wb, resp_name)
    writeData(wb, sheet = resp_name, df)
  }
}

saveWorkbook(wb, "Taracon_ANPP_MSR_all_raw_outputs.xlsx", overwrite = TRUE)

COEF_TSsem <- coefs(Fi_Meansem3)
fwrite(COEF_TSsem, "TeRaCON_Summary_ANPPsem_MSR.csv")



##***************************Standard deviation*******************************##
SDsem <- piecewiseSEM::psem(
  lm(logSDbio ~ IniCWMpc1+ IniCWMpc2+ ReCWMpc1+ReCWMpc2 + 
       IniSoilNetN+ IniSoilmoist2+ReSoilNetN + ReSoilmoist2+Asyn+AverageBackgroundRain+
       (CO2+N+Rain+Temp+CO2:N+CO2:Rain+CO2:Temp+N:Rain+N:Temp+Rain:Temp+
          CO2:Rain:Temp+N:Rain:Temp+CO2:N:Rain+CO2:N:Temp )*MY , DFA),
  
  lm(Asyn ~ MSR+ IniCWMpc2+ReCWMpc2+IniSoilmoist2+
       MY+CO2+N+Rain+Temp+
       CO2:N+CO2:Rain+ Rain:Temp+N:Temp+N:Rain+Rain:Temp+ CO2:Temp+
       CO2:MY + N:MY + Temp:MY + Rain:MY +
       CO2:Rain:Temp+N:Rain:Temp+ CO2:N:Temp+
       CO2:N:Rain:MY, DFA ),
  
  
  lm(MSR~ IniCWMpc1+ IniCWMpc2+MY+CO2+N+Rain+Temp+
       CO2:N+CO2:Rain+ Rain:Temp+N:Temp+N:Rain+Rain:Temp+ CO2:Temp+
       CO2:MY + N:MY + Temp:MY + Rain:MY +
       N:Rain:Temp+ CO2:N:Rain+CO2:N:Temp+CO2:Rain:Temp+ 
       CO2:N:MY+ N:Rain:MY, DFA),
  
  lm(ReCWMpc1 ~ IniCWMpc1+MY+ CO2+N+Rain+Temp+N:Rain+N:Rain:MY+N:Temp, DFA),
  lm(ReCWMpc2 ~ IniCWMpc2+IniSoilNetN+CO2+N+Rain+Temp, DFA),
  
  lm(ReSoilmoist2 ~ReCWMpc1+ IniSoilmoist2+AverageBackgroundRain+MY+ CO2+N+Rain+Temp, DFA),
  
  
  lm(ReSoilNetN ~ IniCWMpc1+ IniCWMpc2+ ReCWMpc1+ReCWMpc2 + IniSoilNetN+AverageBackgroundRain+
       (CO2+N+Rain+Temp+CO2:N+CO2:Rain+CO2:Temp+N:Rain+N:Temp+Rain:Temp+
          CO2:Rain:Temp+N:Rain:Temp+CO2:N:Rain+CO2:N:Temp)*MY , DFA),
  
  MSR %~~% MY, 
  MSR %~~% logSDbio, 
  ReCWMpc2 %~~% ReCWMpc1, 
  ReSoilNetN %~~% IniSoilNetN, 
  ReCWMpc1 %~~% IniCWMpc1,
  ReCWMpc2 %~~% IniCWMpc2,
  ReSoilmoist2 %~~% IniSoilmoist2
  
)
summary(SDsem)



Fi_SDsem <- piecewiseSEM::psem(
  lm(logSDbio ~ MSR+ReCWMpc1+ ReCWMpc2+ 
       IniSoilNetN+ IniSoilmoist2 + Asyn+MY+CO2+N+Rain+Temp+
       CO2:Rain + +N:Temp+CO2:N:Rain +N:Rain:Temp:MY+ 
       CO2:N+ N:Rain+CO2:N:MY+Rain:Temp:MY , DFA),
  
  lm(Asyn ~ MSR+ IniCWMpc2+ReCWMpc2+IniSoilmoist2+
       MY+CO2+N+Rain+Temp+
       CO2:N+CO2:Rain+ Rain:Temp+N:Temp+N:Rain+Rain:Temp+ CO2:Temp+
       CO2:MY + N:MY + Temp:MY + Rain:MY +
       CO2:Rain:Temp+N:Rain:Temp+ CO2:N:Temp+
       CO2:N:Rain:MY , DFA),
  
  lm(MSR ~ IniCWMpc1+ IniCWMpc2+MY+CO2+N+Rain+Temp+
       CO2:N+CO2:Rain+ Rain:Temp+N:Temp+N:Rain+Rain:Temp+ CO2:Temp+
       CO2:MY + N:MY + Temp:MY + Rain:MY +
       N:Rain:Temp+ CO2:N:Rain+CO2:N:Temp+CO2:Rain:Temp+ 
       CO2:N:MY+ N:Rain:MY, DFA),
  
  lm(ReCWMpc1 ~ IniCWMpc1+MY+ CO2+N+Rain+Temp+N:Rain+N:Rain:MY+N:Temp, DFA),
  lm(ReCWMpc2 ~ IniCWMpc2+IniSoilNetN+CO2+N+Rain+Temp, DFA),
  
  ReCWMpc2 %~~% ReCWMpc1, 
  ReSoilNetN %~~% IniSoilNetN, 
  ReCWMpc1 %~~% IniCWMpc1,
  ReCWMpc2 %~~% IniCWMpc2,
  ReSoilmoist2 %~~% IniSoilmoist2)
summary(Fi_SDsem)


system.time(
  Fi_SDsem.bootraw <- bootEff(Fi_SDsem, R = 1000, seed = 13, parallel = "no", incl.raw = TRUE)
)
eff_raw <- semEff(Fi_SDsem.bootraw, use.raw = TRUE)
summary(eff_raw)


wb <- createWorkbook()
for (resp_name in names(eff_raw$Summary)) {
  df <- eff_raw$Summary[[resp_name]]
  if (is.data.frame(df)) {
    addWorksheet(wb, resp_name)
    writeData(wb, sheet = resp_name, df)
  }
}
saveWorkbook(wb, "Taracon_SDpro_MSR_all_raw_outputs.xlsx", overwrite = TRUE)

COEF_SDsem <- coefs(Fi_SDsem)
fwrite(COEF_SDsem, "TeRaCON_Summary_SDsem_MSR.csv")
