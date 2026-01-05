
rm(list = ls())
library(data.table); library(dplyr);library(car);library(zoo);library(tidyr)
library(fastDummies);library(lmeresampler);library(lmerTest);library(lme4)
library(sjPlot);library(ggplot2);library(patchwork);library(ggeffects)
#we show Rcode here but sorry for can't provide our raw data to support code running. 
sub2 <- tera[, c(2,11, 133:148)]
sub2_long <- sub2 %>%
  pivot_longer(
    cols = -c('year' ,'Plot'),
    names_to = "variable",
    values_to = "value"
  )
sub2_long$species <- sub("^(\\w+ \\w+).*", "\\1", sub2_long$variable)
# Functional group mapping
fg_mapping <- data.frame(
  species = c("Achillea millefolium","Agropyron repens","Amorpha canescens","Andropogon gerardi",
              "Anemone cylindrica","Asclepias tuberosa","Bouteloua gracilis","Bromus inermis",
              "Koeleria cristata","Lespedeza capitata","Lupinus perennis","Petalostemum villosum",
              "Poa pratensis","Schizachyrium scoparium","Solidago rigida","Sorghastrum nutans"),
  FG = c("non-leguminous forb","C-3 grass","leguminous forb","C-4 grass",
         "non-leguminous forb","non-leguminous forb","C-4 grass","C-3 grass",
         "C-3 grass","leguminous forb","leguminous forb","leguminous forb",
         "C-3 grass","C-4 grass","non-leguminous forb","C-4 grass")
)

# Merge with long data
sub2_long <- sub2_long %>%
  left_join(fg_mapping, by = "species")

sub2_long$FG <- factor(sub2_long$FG,
                       levels = c("non-leguminous forb", "leguminous forb",
                                  "C-3 grass", "C-4 grass"))


# Reorder species by FG and then alphabetically within each group
sub2_long$species <- factor(sub2_long$species,
                            levels = sub2_long %>%
                              distinct(species, FG) %>%
                              arrange(FG, species) %>%
                              pull(species)
)

tiff("Teracon_Spp_cover_propotion_year.tiff",width=2300,height=2500,res=300,compression="lzw")
ggplot(sub2_long, aes(x = year, y = value, color = FG)) +
  geom_point(size = 1) +
  geom_smooth(method = 'lm', color = "black", se = FALSE) +
  facet_wrap(~species, scales = "fixed")+
  labs(x = "Year", y = "Species cover proportion", color = "Functional group") +
  theme_minimal(base_size = 12) +
  theme(
    panel.border = element_rect(color = "black", fill = NA),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    strip.background = element_rect(fill = "white", color = "black")
  )
dev.off()
