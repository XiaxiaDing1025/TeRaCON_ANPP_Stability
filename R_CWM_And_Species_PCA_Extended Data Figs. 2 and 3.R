library(FD);library(ade4); library(ape);library(gridExtra)
library(ggfortify);library(ggrepel)
library(ggplot2);library(RColorBrewer);library(Polychrome)
COMP <- fread('TeRaCON_CWM_Composition.csv')

tiff("Teracon_CWM_PCA_reduced_trait.tiff",width=3200,height=2500,res=300,compression="lzw")
CWM_traits <-autoplot(prcomp(comp[, -c(1:8)],scale=TRUE),
                      data = comp,
                      loadings = TRUE, 
                      loadings.colour = "black",
                      loadings.label = T,
                      size=1.5,loadings.label.size = 4, scale=0,
                      loadings.label.repel=T)+
  xlab(expression(paste('CWMpc1 (44%)'))) +
  ylab(expression(paste('CWMpc2 (25%)'))) +
  guides(size= 'none')+
  theme(panel.border = element_rect(fill = NA, size=0.5),
        panel.background = element_blank())

CWM_traits <- CWM_traits + scale_y_reverse()  # Flip PC2 direction
CWM_traits <- CWM_traits + scale_x_reverse()  # Flip PC1 direction
CWM_traits
dev.off()



camb_colors <- colorRampPalette(c("#1B9E77", "#66C2A5", "#A6D854", "#E6F598"))(8)  # Greens/Blues
cenrich_colors <- colorRampPalette(c("#D95F02", "#FC8D62", "#E7298A", "#FFD92F"))(8)  # Reds/Oranges
my_colors <- c(camb_colors, cenrich_colors)

tiff("Teracon_CWM_PCA_reduced_trait.tiff",width=3200,height=2500,res=300,compression="lzw")
CWM_traits <-autoplot(prcomp(comp[, -c(1:11)],scale=TRUE),
                      data = comp,
                      loadings = TRUE, 
                      loadings.colour = "black",
                      loadings.label = T,
                      size=1.5,loadings.label.size = 4, scale=0,
                      loadings.label.repel=T)+
  geom_point(aes(color = Treat), size = 2) +  
  xlab(expression(paste('CWMpc1 (43.99%)'))) +
  ylab(expression(paste('CWMpc2 (22.61%)'))) +
  scale_color_manual(values = my_colors) + 
  guides(size= 'none')+
  theme(panel.border = element_rect(fill = NA, size=0.5),
        panel.background = element_blank())

CWM_traits <- CWM_traits + scale_x_reverse()  # Flip PC1 direction
#CWM_traits <- CWM_traits + scale_y_reverse()  # Flip PC2 direction
CWM_traits
dev.off()






