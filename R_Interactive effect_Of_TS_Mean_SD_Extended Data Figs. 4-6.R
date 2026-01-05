rm(list = ls())
library(data.table); library(dplyr);library(car);library(zoo);library(tidyr)
library(fastDummies);library(lmeresampler);library(lmerTest);library(lme4)
library(sjPlot);library(ggplot2);library(patchwork);library(ggeffects)

DFA <- fread('TeRaCON_Stability_HillDiversity_SR_Window5_Simple.csv')
DFA$MY <- scale(DFA$MY, center = T, scale = F)
DFA$CO2 <- as.factor(DFA$CO2)
DFA$N <- as.factor(DFA$N)
DFA$Rain <- as.factor(DFA$Rain)
DFA$Temp <- as.factor(DFA$Temp)

theme_set(theme_classic()) 

TSmod <- lm(logTSbio ~ MSR+ IniCWMpc1+ IniCWMpc2+IniSoilNetN +IniSoilmoist2+ ReSoilmoist2+ 
              Asyn+AverageBackgroundRain+MY+CO2+N+Rain+Temp+
              CO2:N+CO2:Rain+ Rain:Temp+N:Temp+N:Rain+
              Rain:MY +CO2:N:Rain+ CO2:N:MY, DFA)

#----------------------------
# Function to plot 2-way interactions with linetype
#----------------------------
plot_interaction_linetype <- function(model, terms, ylab, dodge = 0.3) {
  pred <- ggpredict(model, terms = terms)
  pred$group <- factor(pred$group, levels = c("0", "1")) # ensure consistent mapping
  
  ggplot(pred, aes(x = x, y = predicted, group = group, linetype = group)) +
    geom_point(color = "black", size = 2, position = position_dodge(dodge)) +
    geom_line(color = "black", size = 1, position = position_dodge(dodge)) +
    geom_errorbar(aes(ymin = conf.low, ymax = conf.high),
                  width = 0.2, position = position_dodge(dodge)) +
    labs(x = NULL, y = ylab) +
    scale_linetype_manual(values = c("0" = "solid", "1" = "dashed")) +
    theme_classic() +
    theme(legend.position = "none")
}

#----------------------------
# 2-way interactions
#----------------------------

## Rain:CO2
p1 <- plot_interaction_linetype(TSmod, terms = c("Rain","CO2"), ylab = expression(Stability~~(mu/sigma)))
p1 <- p1 +
  scale_x_discrete(labels = c("0" = expression("Ambient rainfall"),
                              "1" = expression("Reduced rainfall"))) +
  annotate("text", x = 1.3, y = 0.57, label = expression("Ambient"~CO[2]), size = 3) +
  annotate("text", x = 1.7, y = 0.46, label = expression("Elevated"~CO[2]), size = 3)

## N:Rain
p2 <- plot_interaction_linetype(TSmod, terms = c("N","Rain"), ylab = "")
p2 <- p2 +
  scale_x_discrete(labels = c("0" = expression("Ambient\nN"),
                              "1" = expression("Enriched\nN"))) +
  annotate("text", x = 1.5, y = 0.59, label = "Ambient rainfall", size = 3) +
  annotate("text", x = 1.5, y = 0.49, label = "Reduced rainfall", size = 3)

## MY:Rain
DFA$window <- factor(
  DFA$MY,
  levels = sort(unique(DFA$MY)),
  labels = c("2012–2016","2013–2017","2014–2018","2015–2019",
             "2016–2021","2017–2022","2018–2023","2019–2024")
)
pred_my_rain <- ggpredict(TSmod, terms = c("MY","Rain"))
pred_my_rain$window <- rep(
  c("2012–2016","2013–2017","2014–2018","2015–2019",
    "2016–2021","2017–2022","2018–2023","2019–2024"),
  each = 2
)

p3 <- ggplot(
  pred_my_rain,
  aes(x = window, y = predicted, group = group, linetype = group)
) +
  geom_point(size = 2, position = position_dodge(0.3)) +
  geom_line(size = 1, position = position_dodge(0.3)) +
  geom_errorbar(
    aes(ymin = conf.low, ymax = conf.high),
    width = 0.2,
    position = position_dodge(0.3)
  ) +
  labs(x = "5-year group", y = "") +
  scale_linetype_manual(values = c("0" = "solid", "1" = "dashed")) +
  annotate("text", x = 4, y = 0.63, label = "Ambient rainfall", size = 3) +
  annotate("text", x = 2, y = 0.49, label = "Reduced rainfall", size = 3) +
  theme_classic() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"
  )


#----------------------------
# 3-way interaction: N × Rain × CO2
#----------------------------
facet_labels_co2 <- as_labeller(c("0" = "Ambient~CO[2]", "1" = "Elevated~CO[2]"), label_parsed)
ann_text_co2 <- data.frame(
  x = c(1.5,1.6,1.7,1.53),
  y = c(0.57,0.47,0.57,0.45),
  label = c("Reduced rainfall","Ambient rainfall","Reduced rainfall","Ambient rainfall"),
  facet = c("0","0","1","1")
)
ann_text_co2$facet <- factor(ann_text_co2$facet, levels = c("0","1"))

pred_co2 <- ggpredict(TSmod, terms = c("N","Rain","CO2"))
p4 <- ggplot(pred_co2, aes(x = x, y = predicted, group = group, linetype = group)) +
  geom_point(color = "black", size = 2, position = position_dodge(0.3)) +
  geom_line(color = "black", size = 1, position = position_dodge(0.3)) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2, position = position_dodge(0.3)) +
  facet_wrap(~facet, labeller = facet_labels_co2) +
  labs(x = "", y = expression(Stability~~(mu/sigma))) +
  scale_x_discrete(labels = c("0" = expression("Ambient N"),
                              "1" = expression("Enriched N"))) +
  geom_text(data = ann_text_co2, aes(x = x, y = y, label = label), size = 3, inherit.aes = FALSE) +
  scale_linetype_manual(values = c("0" = "solid", "1" = "dashed")) +
  theme_classic() +
  theme(legend.position = "none")

#----------------------------
# 3-way interaction: MY × N × CO2
#----------------------------
facet_labels_my <- as_labeller(c("0" = "Ambient~CO[2]", "1" = "Elevated~CO[2]"), label_parsed)
ann_text_my <- data.frame(
  x = c(2,3.5,3.5,3.5),
  y = c(0.42,0.6,0.4,0.58),
  label = c("Ambient N","Enriched N","Ambient N","Enriched N"),
  facet = c("0","0","1","1")
)
ann_text_my$facet <- factor(ann_text_my$facet, levels = c("0","1"))

pred_my <- ggpredict(TSmod, terms = c("MY","N","CO2"))
pred_my$window <- rep(c("2012–2016","2013–2017","2014–2018","2015–2019","2016–2021",
                        "2017–2022","2018–2023","2019–2024"), each = 4)
p5 <- ggplot(pred_my, aes(x = window, y = predicted, group = group, linetype = group)) +
  geom_point(position = position_dodge(0.3), size = 2) +
  geom_line(position = position_dodge(0.3), size = 1) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2, position = position_dodge(0.3)) +
  facet_wrap(~facet, labeller = facet_labels_my) +
  labs(x = "5-year group", y = expression(Stability~~(mu/sigma))) +
  geom_text(data = ann_text_my, aes(x = x, y = y, label = label), size = 3, inherit.aes = FALSE) +
  scale_linetype_manual(values = c("0" = "solid", "1" = "dashed")) +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")


TS_plot <- (p1 | p2) / (p3 | plot_spacer())/ p4 / p5 +
  plot_annotation(tag_levels = "a") & 
  theme(plot.tag.position = c(0, 0.97))
TS_plot

tiff("TS_Interaction_SEMofMSR.tiff", width = 2000, height = 2800, res = 300, compression = "lzw")
print(TS_plot)
dev.off()




Mmod <- lm(logMeanbio ~ IniCWMpc1+ IniCWMpc2+ReCWMpc1+ ReCWMpc2+
             IniSoilmoist2 + ReSoilmoist2+IniSoilNetN+AverageBackgroundRain+MY+CO2+N+Rain+Temp+ 
             CO2:N+ N:Temp+N:Rain+CO2:N:Temp, DFA)
## CO2:N
pM1 <- plot_interaction_linetype(Mmod, terms = c("N", "CO2"), ylab = expression(mu))
pM1 <- pM1 +
  scale_x_discrete(labels = c("0" = expression("Ambient\nN"),
                              "1" = expression("Enriched\nN"))) +
  annotate("text", x = 1.3, y = 2.45, label = expression("Ambient" ~ CO[2]), size = 3) +
  annotate("text", x = 1.6, y = 2.65, label = expression("Elevated"~ CO[2]), size = 3)
pM1


## N:Rain
pM2 <- plot_interaction_linetype(Mmod, terms = c("N","Rain"), ylab = "")
pM2 <- pM2 +
  scale_x_discrete(labels = c("0" = expression("Ambient\nN"),
                              "1" = expression("Enriched\nN"))) +
  annotate("text", x = 2.1, y = 2.5, label = "Reduced rainfall", size = 3) +
  annotate("text", x = 1.5, y = 2.4, label = "Ambient rainfall", size = 3)

pM2

## N:Temp
pM3 <- plot_interaction_linetype(Mmod, terms = c("N","Temp"),  ylab = expression(mu))
pM3 <- pM3 +
  scale_x_discrete(labels = c("0" = expression("Ambient\nN"),
                              "1" = expression("Enriched\nN"))) +
  annotate("text", x = 1.2, y = 2.45, label = "Ambient temperature", size = 3) +
  annotate("text", x = 1.5, y = 2.7, label = expression("+2.5 \u00B0C"), size = 3)
pM3


#----------------------------
# 3-way interaction: N x Temp x CO2
#----------------------------
facet_labels <- as_labeller(c("0" = "Ambient~CO[2]", "1" = "Elevated~CO[2]"), default = label_parsed)
ann_text <- data.frame(
  x = c(1.2, 1.6, 1.5, 1.6),
  y = c(2.45, 2.75, 2.5, 2.8),
  label = c("Ambient temperature", "+2.5 °C",
            "Ambient temperature", "+2.5 °C"),
  facet = c("0", "0", "1", "1")
)
ann_text$facet <- factor(ann_text$facet, levels = c("0", "1"))

pred3 <- ggpredict(Mmod, terms = c("N", "Temp", "CO2"))
pM4 <- ggplot(pred3, aes(x = x, y = predicted, group = group, linetype = group)) +
  geom_point(color = "black", size = 2, position = position_dodge(0.3)) +
  geom_line(color = "black", size = 1, position = position_dodge(0.3)) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high),
                width = 0.2, position = position_dodge(0.3)) +
  facet_wrap(~facet, labeller = facet_labels) +
  labs(x = "", y = expression(mu)) +
  scale_linetype_manual(values = c("0" = "solid", "1" = "dashed")) +
  scale_x_discrete(labels = c("0" = expression("Ambient N"),
                              "1" = expression("Enriched N"))) +
  geom_text(data = ann_text, aes(x = x, y = y, label = label), size = 3, inherit.aes = FALSE) +
  theme_classic() +
  theme(legend.position = "none")
pM4

M_plot <- (pM1 | pM2) / 
  (pM3 | plot_spacer()) / 
  pM4 +
  plot_annotation(tag_levels = "a") & 
  theme(plot.tag.position = c(0, 0.97))

tiff("MeanProductivity_Interaction_SEMofMSR.tiff",  width = 1800, height = 1900, res = 300, compression = "lzw")
print(M_plot)
dev.off()




SDmod <- lm(logSDbio ~ MSR+ReCWMpc1+ ReCWMpc2+ 
              IniSoilNetN+ IniSoilmoist2 + Asyn+MY+CO2+N+Rain+Temp+
              CO2:Rain + +N:Temp+CO2:N:Rain +N:Rain:Temp:MY+ 
              CO2:N+ N:Rain+CO2:N:MY+Rain:Temp:MY , DFA)

## CO2:Rain
p1 <- plot_interaction_linetype(SDmod, terms = c("Rain","CO2"), ylab = expression(sigma))
p1 <- p1 +
  scale_x_discrete(labels = c("0" = expression("Ambient rainfall"),
                              "1" = expression("Reduced rainfall"))) +
  annotate("text", x = 1.5, y = 2.1, label = expression("Ambient"~CO[2]), size = 3) +
  annotate("text", x = 1.5, y = 2.35, label = expression("Elevated"~CO[2]), size = 3)

## N:Temp
p2 <- plot_interaction_linetype(SDmod, terms = c("N","Temp"), ylab = "")
p2 <- p2 +
  scale_x_discrete(labels = c("0" = expression("Ambient N"),
                              "1" = expression("Enriched N"))) +
  annotate("text", x = 1.2, y = 2.1, label = "Ambient temperature", size = 3) +
  annotate("text", x = 1.5, y = 2.3, label = expression("+2.5 \u00B0C"), size = 3)

#----------------------------
# 3-way interaction: CO2 × N × Rain
#----------------------------
facet_labels_rain <- as_labeller(c("0" = "Ambient~CO[2]", "1" = "Elevated~CO[2]"), label_parsed)
ann_text_rain <- data.frame(
  x = c(1.5,1.3,1.5,1.6),
  y = c(2.28,2.1,2.4,2.1),
  label = c("Ambient N","Enriched N","Ambient N","Enriched N"),
  facet = c("0","0","1","1")
)
ann_text_rain$facet <- factor(ann_text_rain$facet, levels = c("0","1"))

pred_rain <- ggpredict(SDmod, terms = c("N","Rain","CO2"))
p3 <- ggplot(pred_rain, aes(x = x, y = predicted, group = group, linetype = group)) +
  geom_point(color = "black", size = 2, position = position_dodge(0.3)) +
  geom_line(color = "black", size = 1, position = position_dodge(0.3)) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2, position = position_dodge(0.3)) +
  facet_wrap(~facet, labeller = facet_labels_rain) +
  labs(x = '', y = expression(sigma)) +
  scale_x_discrete(labels = c("0" = expression("Ambient N"),
                              "1" = expression("Enriched N"))) +
  geom_text(data = ann_text_rain, aes(x = x, y = y, label = label), size = 3, inherit.aes = FALSE) +
  scale_linetype_manual(values = c("0" = "solid", "1" = "dashed")) +
  theme_classic() +
  theme(legend.position = "none")

#----------------------------
# 3-way interaction: CO2 × N × MY
#----------------------------
facet_labels_my <- as_labeller(c("0" = "Ambient~CO[2]", "1" = "Elevated~CO[2]"), label_parsed)
ann_text_my <- data.frame(
  x = c(2.3,2,3.3,2.9),
  y = c(2.3,2, 2.5,2.1),
  label = c("Ambient N","Enriched N","Ambient N","Enriched N"),
  facet = c("0","0","1","1")
)
ann_text_my$facet <- factor(ann_text_my$facet, levels = c("0","1"))

pred_my <- ggpredict(SDmod, terms = c("MY","N","CO2"))
pred_my$window <- rep(c("2012–2016","2013–2017","2014–2018","2015–2019","2016–2021",
                        "2017–2022","2018–2023","2019–2024"), each = 4)

p4 <- ggplot(pred_my, aes(x = window, y = predicted, group = group, linetype = group)) +
  geom_point(position = position_dodge(0.3), size = 2) +
  geom_line(position = position_dodge(0.3), size = 1) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2, position = position_dodge(0.3)) +
  facet_wrap(~facet, labeller = facet_labels_my) +
  labs(x = "5-year group", y = expression(sigma)) +
  geom_text(data = ann_text_my, aes(x = x, y = y, label = label), size = 3, inherit.aes = FALSE) +
  scale_linetype_manual(values = c("0" = "solid", "1" = "dashed")) +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")

SD_plot <- (p1 | p2) / p3 / p4 +
  plot_annotation(tag_levels = "a") & 
  theme(plot.tag.position = c(0, 0.97))
SD_plot

tiff("SDProd_Interaction_SEMofMSR.tiff", width = 2000, height = 2300, res = 300, compression = "lzw")
print(SD_plot)
dev.off()
