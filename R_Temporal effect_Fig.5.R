rm(list = ls())
library(data.table); library(dplyr);library(car);library(zoo);library(tidyr)
library(fastDummies);library(lmeresampler);library(lmerTest);library(lme4)
library(ggplot2);library(piecewiseSEM);library(slider)

DFA <- fread('TeRaCON_Stability_HillDiversity_SR_Window5_Simple.csv')
DFA$MY <- scale(DFA$MY, center = T, scale = F)

##**********************************Continues MY***************************##
lm_logTSbio <- lm(logTSbio ~ MSR+ IniCWMpc1+ IniCWMpc2+IniSoilNetN +IniSoilmoist2+ ReSoilmoist2+ 
                    Asyn+AverageBackgroundRain+MY+CO2+N+Rain+Temp+
                    CO2:N+CO2:Rain+ Rain:Temp+N:Temp+N:Rain+Rain:Temp+ 
                    Rain:MY +CO2:N:Rain+ CO2:N:MY+N:Rain+N:Rain:MY, DFA)


lm_Asyn <- lm(Asyn ~ MSR+ IniCWMpc2+ReCWMpc2+IniSoilmoist2+
                MY+CO2+N+Rain+Temp+
                CO2:N+CO2:Rain+ Rain:Temp+N:Temp+N:Rain+Rain:Temp+ CO2:Temp+
                CO2:MY + N:MY + Temp:MY + Rain:MY +
                CO2:Rain:Temp+N:Rain:Temp+ CO2:N:Temp+N:Rain:MY+CO2:N:MY+CO2:N:Rain+
                CO2:N:Rain:MY, DFA )

lm_MSR <- lm(MSR~ IniCWMpc1+ IniCWMpc2+MY+CO2+N+Rain+Temp+
               CO2:N+CO2:Rain+ Rain:Temp+N:Temp+N:Rain+Rain:Temp+ CO2:Temp+
               CO2:MY + N:MY + Temp:MY + Rain:MY +
               N:Rain:Temp+ CO2:N:Rain+CO2:N:Temp+CO2:Rain:Temp+ 
               CO2:N:MY+ N:Rain:MY, DFA)

lm_PC1 <- lm(ReCWMpc1 ~ IniCWMpc1+MY+ CO2+N+Rain+Temp+N:Rain+N:Rain:MY+N:Temp, DFA)
lm_moist <- lm(ReSoilmoist2 ~ReCWMpc1+ IniSoilmoist2+AverageBackgroundRain+MY+ CO2+N+Rain+Temp+N:Rain+N:Rain:MY, DFA)

# --- Sequence of MY values (discrete) ---
my_labels <- c("2012–2016","2013–2017","2014–2018","2015–2019",
               "2016–2021","2017–2022","2018–2023","2019–2024")

# Suppose MY_seq has the same length as labels
MY_seq <- seq(min(DFA$MY), max(DFA$MY), length.out = length(my_labels))

# --- Extract coefficients and variance-covariance matrix ---
b_stab <- coef(lm_logTSbio)      
b_asyn <- coef(lm_Asyn)     
b_msr <- coef(lm_MSR)
b_pc1 <- coef(lm_PC1)
b_moi <- coef(lm_moist)
vc_stab <- vcov(lm_logTSbio)
vc_asyn <- vcov(lm_Asyn)
vc_msr <- vcov(lm_MSR)
vc_pc1 <- vcov(lm_PC1)
cv_moi <- vcov(lm_moist)


# --- Helper function to make plots ---
plot_temporal_effect <- function(df, ylab_text) {
  ggplot(df, aes(x = MY, y = effect)) +
    geom_point(color = "#bdb35c", size = 3) +
    geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2, color = "#bdb35c") +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
    scale_x_continuous(breaks = MY_seq, labels = my_labels) +
    labs(x = "Year (middle year of 5-year rolling window)", y = ylab_text) +
    theme_classic(base_size = 12) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
}

# --- Rain:MY ---
effect_Rain <- b_stab["Rain"] + b_stab["MY:Rain"] * MY_seq
se_Rain <- sqrt(
  vc_stab["Rain","Rain"] +
    (MY_seq^2) * vc_stab["MY:Rain","MY:Rain"] +
    2 * MY_seq * vc_stab["Rain","MY:Rain"]
)
df_RainMY <- data.frame(
  MY = MY_seq,
  effect = effect_Rain,
  lower = effect_Rain - 1.96*se_Rain,
  upper = effect_Rain + 1.96*se_Rain,
  MY_label = my_labels
)
p_RainMY <- plot_temporal_effect(df_RainMY, "-Rain effect on stability")

# --- CO2:N:MY (Direct + SR -> Asyn) ---
effect_CO2N <- b_stab["CO2:N"] + b_stab["MY:CO2:N"] * MY_seq +
  (b_asyn["CO2:N"] + b_asyn["MY:CO2:N"] * MY_seq) * b_stab["Asyn"]
var_CO2N <- (b_asyn["CO2:N"] + b_asyn["MY:CO2:N"] * MY_seq)^2 * vc_stab["Asyn","Asyn"] +
  (b_stab["Asyn"]^2) * (vc_asyn["CO2:N","CO2:N"] + (MY_seq^2)*vc_asyn["MY:CO2:N","MY:CO2:N"] + 
                          2*MY_seq*vc_asyn["CO2:N","MY:CO2:N"]) +
  vc_stab["CO2:N","CO2:N"] + (MY_seq^2)*vc_stab["MY:CO2:N","MY:CO2:N"] + 2*MY_seq*vc_stab["CO2:N","MY:CO2:N"]
se_CO2N <- sqrt(var_CO2N)
df_CO2NMY <- data.frame(
  MY = MY_seq,
  effect = effect_CO2N,
  lower = effect_CO2N - 1.96*se_CO2N,
  upper = effect_CO2N + 1.96*se_CO2N,
  MY_label = my_labels
)
p_CO2NMY <- plot_temporal_effect(df_CO2NMY, expression("CO"[2]*":N effect on stability"))

# --- T:MY (SR->Asyn + Asyn) ---
effect_T <- b_stab["Asyn"] * (b_asyn["Temp"] + b_asyn["MY:Temp"] * MY_seq) + b_stab["Asyn"]
var_T <- (b_asyn["Temp"] + b_asyn["MY:Temp"]*MY_seq)^2*vc_stab["Asyn","Asyn"] +
  (b_stab["Asyn"]^2) * (vc_asyn["Temp","Temp"] + (MY_seq^2)*vc_asyn["MY:Temp","MY:Temp"] + 2*MY_seq*vc_asyn["Temp","MY:Temp"])
se_T <- sqrt(var_T)
df_TMY <- data.frame(
  MY = MY_seq,
  effect = effect_T,
  lower = effect_T - 1.96*se_T,
  upper = effect_T + 1.96*se_T,
  MY_label = my_labels
)
p_TMY <- plot_temporal_effect(df_TMY, "+T effect on stability")

# --- CO2:N:Rain:MY (Asyn) ---
effect_CNR <- b_stab["Asyn"] * (b_asyn["CO2:N:Rain"] + b_asyn["MY:CO2:N:Rain"]*MY_seq)
var_CNR <- (b_asyn["CO2:N:Rain"] + b_asyn["MY:CO2:N:Rain"]*MY_seq)^2*vc_stab["Asyn","Asyn"] +
  (b_stab["Asyn"]^2) * (vc_asyn["CO2:N:Rain","CO2:N:Rain"] + (MY_seq^2)*vc_asyn["MY:CO2:N:Rain","MY:CO2:N:Rain"] +
                          2*MY_seq*vc_asyn["CO2:N:Rain","MY:CO2:N:Rain"])
se_CNR <- sqrt(var_CNR)
df_CNRMY <- data.frame(
  MY = MY_seq,
  effect = effect_CNR,
  lower = effect_CNR - 1.96*se_CNR,
  upper = effect_CNR + 1.96*se_CNR,
  MY_label = my_labels
)
p_CNRMY <- plot_temporal_effect(df_CNRMY, expression("CO"[2]*":N:Rain effect on stability"))

# --- CO2:MY (SR -> Asyn) ---
effect_CO2MY <- b_stab["Asyn"] * (b_asyn["CO2"] + b_asyn["MY:CO2"] * MY_seq)
var_CO2MY <- (b_asyn["CO2"] + b_asyn["MY:CO2"]*MY_seq)^2*vc_stab["Asyn","Asyn"] +
  (b_stab["Asyn"]^2) * (vc_asyn["CO2","CO2"] + (MY_seq^2)*vc_asyn["MY:CO2","MY:CO2"] + 2*MY_seq*vc_asyn["CO2","MY:CO2"])
se_CO2MY <- sqrt(var_CO2MY)
df_CO2MY <- data.frame(
  MY = MY_seq,
  effect = effect_CO2MY,
  lower = effect_CO2MY - 1.96*se_CO2MY,
  upper = effect_CO2MY + 1.96*se_CO2MY,
  MY_label = my_labels
)
p_CO2MY <- plot_temporal_effect(df_CO2MY, expression("eCO"[2]*" effect on stability"))

# --- N:MY (SR -> Asyn) ---
effect_NMY <- b_stab["Asyn"] * (b_asyn["N"] + b_asyn["MY:N"] * MY_seq)
var_NMY <- (b_asyn["N"] + b_asyn["MY:N"]*MY_seq)^2*vc_stab["Asyn","Asyn"] +
  (b_stab["Asyn"]^2) * (vc_asyn["N","N"] + (MY_seq^2)*vc_asyn["MY:N","MY:N"] + 2*MY_seq*vc_asyn["N","MY:N"])
se_NMY <- sqrt(var_NMY)
df_NMY <- data.frame(
  MY = MY_seq,
  effect = effect_NMY,
  lower = effect_NMY - 1.96*se_NMY,
  upper = effect_NMY + 1.96*se_NMY,
  MY_label = my_labels
)
p_NMY <- plot_temporal_effect(df_NMY, "+N effect on stability")

# --- N:Rain:MY (SR->Asyn + PC1->Moist) ---
effect_NRainMY <- b_stab["Asyn"] * (b_asyn["N:Rain"] + b_asyn["MY:N:Rain"]*MY_seq) +
  b_stab["ReSoilmoist2"] * (b_pc1["N:Rain"] + b_pc1["MY:N:Rain"]*MY_seq)
var_NRainMY <- (b_asyn["N:Rain"] + b_asyn["MY:N:Rain"]*MY_seq)^2*vc_stab["Asyn","Asyn"] +
  (b_stab["Asyn"]^2) * (vc_asyn["N:Rain","N:Rain"] + (MY_seq^2)*vc_asyn["MY:N:Rain","MY:N:Rain"] + 2*MY_seq*vc_asyn["N:Rain","MY:N:Rain"]) +
  (b_pc1["N:Rain"] + b_pc1["MY:N:Rain"]*MY_seq)^2 * vc_stab["ReSoilmoist2","ReSoilmoist2"] +
  (b_stab["ReSoilmoist2"]^2) * (vc_pc1["N:Rain","N:Rain"] + (MY_seq^2)*vc_pc1["MY:N:Rain","MY:N:Rain"] + 2*MY_seq*vc_pc1["N:Rain","MY:N:Rain"])
se_NRainMY <- sqrt(var_NRainMY)
df_NRainMY <- data.frame(
  MY = MY_seq,
  effect = effect_NRainMY,
  lower = effect_NRainMY - 1.96*se_NRainMY,
  upper = effect_NRainMY + 1.96*se_NRainMY,
  MY_label = my_labels
)
p_NRainMY <- plot_temporal_effect(df_NRainMY, "N:Rain effect on stability")

library(patchwork)

# Function to remove x-axis labels and ticks
remove_x_labels <- function(p) {
  p + theme(axis.text.x = element_blank(),
            axis.title.x = element_blank(),
            axis.ticks.x = element_blank())
}

# Apply to all plots except bottom row
p_CO2MY_nolabel <- remove_x_labels(p_CO2MY)
p_NMY_nolabel   <- remove_x_labels(p_NMY)
p_TMY_nolabel   <- remove_x_labels(p_TMY)
p_RainMY_nolabel <- remove_x_labels(p_RainMY)
p_CO2NMY_nolabel <- remove_x_labels(p_CO2NMY)
p_CNRMY_nolabel  <- remove_x_labels(p_CNRMY)
# Bottom row keeps labels
p_NRainMY_label <- p_NRainMY
p_empty <- plot_spacer() # empty cell if needed

# Arrange plots in desired grid
TS_temporal <- (p_CO2MY_nolabel | p_NMY_nolabel) / 
  (p_TMY_nolabel | p_RainMY_nolabel) / 
  (p_CO2NMY_nolabel | p_CNRMY_nolabel) / 
  (p_NRainMY_label | p_empty) +
  plot_annotation(tag_levels = "a") &
  theme(
    plot.tag.position = c(0.03, 1),
    plot.tag = element_text(size = 14, face = "bold")
  )


setwd("E:/BioCON/TeRaCON/Stability/202502_1st_output")
png("TS_Interaction_Temporal_grid.png", width = 10, height = 12, units = "in", res = 300)
print(TS_temporal)
dev.off()

