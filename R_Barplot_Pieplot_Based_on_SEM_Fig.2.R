rm(list = ls())
library(ggplot2);library(data.table)
df_bar <- fread('Barplot_data_SEM_MSR.csv')
treatments <- c(
  "CO[2]", "N", "Rain", "T",
  "CO[2]:Rain", "CO[2]:T", "N:Rain", "N:T",
  "CO[2]:N", "Rain:T",
  "CO[2]:Rain:T", "N:Rain:T", "CO[2]:N:Rain", "CO[2]:N:T",
  "MY", "CO[2]:MY", "N:MY", "Rain:MY", "T:MY",
  "N:Rain:MY", "CO[2]:N:MY", "CO[2]:N:Rain:MY", "N:Rain:T:MY"
)
treat_labels <- c(
  expression(+CO[2]), 
  "+N", 
  expression(-Rain), 
  "+T", 
  expression(CO[2]*":"*Rain), 
  expression(CO[2]*":"*T), 
  expression(N*":"*Rain), 
  expression(N*":"*T), 
  expression(CO[2]*":"*N), 
  expression(Rain*":"*T), 
  expression(CO[2]*":"*Rain*":"*T), 
  expression(N*":"*Rain*":"*T), 
  expression(CO[2]*":"*N*":"*Rain), 
  expression(CO[2]*":"*N*":"*T), 
  "MY", 
  expression(CO[2]*":"*MY), 
  "N:MY",
  "Rain:MY",
  "T:MY", 
  expression(N*":"*Rain*":"*MY),
  expression(CO[2]*":"*N*":"*MY), 
  expression(CO[2]*":"*N*":"*Rain*":"*MY),
  expression(N*":"*Rain*":"*T*":"*MY)
)

treat_labels <- c(
  expression(+CO[2]), 
  "+N", 
  expression(-Rain), 
  "+T", 
  expression(CO[2]*":"*Rain), 
  expression(CO[2]*":"*T), 
  expression(N*":"*Rain), 
  expression(N*":"*T), 
  expression(CO[2]*":"*N), 
  expression(Rain*":"*T), 
  expression(CO[2]*":"*Rain*":"*T), 
  expression(N*":"*Rain*":"*T), 
  expression(CO[2]*":"*N*":"*Rain), 
  expression(CO[2]*":"*N*":"*T), 
  "Year", 
  expression(CO[2]*":"*Year), 
  "N:Year",
  "Rain:Year",
  "T:Year", 
  expression(N*":"*Rain*":"*Year),
  expression(CO[2]*":"*N*":"*Year), 
  expression(CO[2]*":"*N*":"*Rain*":"*Year),
  expression(N*":"*Rain*":"*T*":"*Year)
)

treatment_order <- rev(treatments)
df_bar$Treatment <- factor(df_bar$Treatment, levels = treatment_order)

treat_labels_rev <- rev(treat_labels)
colors <- c("Direct" = "#EE9D9F", "Indirect" = "#7EB78D")
my_theme <- theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(size = 14, face="bold.italic"),
    axis.title = element_text(size = 16),
    axis.text = element_text(size = 14),
    strip.text = element_text(size = 16),
    legend.text = element_text(size = 12),
    legend.title = element_text(size = 12)
  )
dodge <- position_dodge(width = 0.5)

bar <- ggplot(df_bar, aes(x = Treatment, y = Change, fill = Effect)) +
  geom_bar(stat = "identity", position = dodge, width = 1) +
  geom_errorbar(aes(ymin = Change - SE, ymax = Change + SE),
                width = 0.3,position = dodge) +
  geom_hline(yintercept = 0) +
  facet_grid(~ group, scales = "free_x", labeller = label_parsed) +
  scale_x_discrete(labels = treat_labels_rev) +
  labs(x= NULL)+
  ylab("Percentage change (%)")+
  coord_flip() +
  scale_fill_manual(values = colors) +
  my_theme +
  theme(
    panel.spacing.x = unit(2, "lines"),
    legend.position = c(0.95, 0.1),
    legend.text = element_text(size = 12),
    legend.title = element_text(size = 12),
    plot.margin = margin(t = 0,  # Top margin
                         r = 0,  # Right margin
                         b = 0,  # Bottom margin
                         l = 0)) # Left margin

# Define the annotation data
arrow_data <- data.frame(
  x = c(2.2, 2.2),
  xend = c(2.2, 2.2),
  y = c(-5, 5),   
  yend = c(-45, 45),
  label = c("Antagonistic", "Synergistic"),
  vjust = c(2, 2),
  hjust=c(1,0),
  group = factor(rep("mu", 2), levels = c("Stability~~(mu/sigma)", "mu", "sigma"))
)

bar_plot <- bar +
  geom_text(data = arrow_data, aes(x = x, y = y, label = label, vjust = vjust, hjust = hjust),
            fontface = "italic", size = 4, inherit.aes = FALSE) +
  geom_segment(data = arrow_data, aes(x = x, y = y, xend = xend, yend = yend),
               arrow = arrow(length = unit(0.5, "cm")), color = "black", inherit.aes = FALSE)
bar_plot




library(patchwork);library(dplyr)
cols <- c(
  "Synergistic" = "#F6BCB9",
  "Antagonistic" = "#F4D98A",
  "Additive" = "#C8A03E"
)

df_stability <- data.frame(
  Interaction = c("Synergistic",  "Antagonistic","Additive"),
  Count = c(4,3,3),
  Variable= c("Stability")
)

df_mu <- data.frame(
  Interaction = c("Synergistic",  "Antagonistic","Additive"),
  Count = c(3,1, 6),
  Variable =c('µ')
)

df_sigma <- data.frame(
  Interaction = c("Synergistic",  "Antagonistic","Additive"),
  Count = c(5, 3, 2 ),
  Variable =c('σ')
)

df_all <- bind_rows(df_stability, df_mu, df_sigma)

PD_all <- df_all %>%
  group_by(Variable) %>% 
  mutate(Percentage = Count / sum(Count) * 100,
         Label = paste0(round(Percentage), "%"))

PD_all$Variable <- factor(PD_all$Variable,
                          levels = c("Stability", "µ", "σ"))

pie_panel <- ggplot(PD_all, aes(x = "", y = Count, fill = Interaction)) +
  geom_col(width = 1) +
  coord_polar("y") +
  facet_wrap(~ Variable, ncol = 1, strip.position = "top") +
  geom_text(aes(label = Label), position = position_stack(vjust = 0.5)) +
  scale_fill_manual(values = cols) +
  theme_void() +
  theme(
    strip.text = element_text(size = 16),
    legend.position = c(1.1, 0.32),
    legend.text =element_text(size= 12 ),
    legend.title = element_blank(),
    plot.margin = margin(0, 0, 0, 0))

pie_panel


final_figure <-
  bar_plot + pie_panel +
  plot_layout(
    ncol = 2,
    widths = c(2.3, 1)     
  ) & plot_annotation(tag_levels = "a" )&
  theme(
    plot.tag.position = c(0.09, 1),  
    plot.tag = element_text(size = 18, face = "bold")
  )      
setwd("E:/BioCON/TeRaCON/Stability/202502_1st_output")
png("Figure2_bar_pie_SEMofMSR.png", width = 15, height =9, units = "in", res = 300) 
final_figure
dev.off()





