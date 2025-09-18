# Load necessary libraries
library(ggplot2)
library(pheatmap)
library(dplyr)
library(tidyr)
setwd("C:/Users/keyuser/Desktop/Akash Proteomics Data/")
raw_counts <- read.csv("C:/Users/keyuser/Desktop/Akash Proteomics Data/IRE1 turbo ID HETAMAP DATA.csv", row.names = 1)



# Convert to data frame
data_imputed <- as.data.frame(raw_counts)






#normalized_counts <- read.csv("C:/Users/keyuser/Desktop/PhD/Projects/riva dabi reanalysis/riva dabi reanalysis may2024/FINAL COUNT FILE WITH mselected samples.csv", row.names = 1)
group_info <- data.frame(
  Group = factor(c("N", "N", "N", "N","OGD","OGD","OGD","OGD"))
)
rownames(group_info) <- colnames(data_imputed)  # Important: rownames must match column names of raw_sig

# Set colors for annotation
ann_colors <- list(
  Group = c(N= "#0072B2", OGD="#CC79A7"))



# Heatmap of z-scored normalized counts
pheatmap(data_imputed, 
         main = "Z-score Heatmap", 
         show_rownames = FALSE, 
         cluster_cols = FALSE)


pheatmap(data_imputed, 
         main = "Z-score Heatmap", 
         show_rownames = FALSE, 
         cluster_cols = FALSE,
         cluster_rows = T,
         color = colorRampPalette(c("blue", "white", "red"))(100))

png("250729_IRE1turboIDheatmap_publication2.png", width = 1400, height =1900, res =  400) 
pheatmap(data_imputed, cluster_rows = T,  main = "IRE1 turbo ID heatmap",show_rownames = F,show_colnames = F,
         cluster_cols = FALSE, fontsize = 8, annotation_col = group_info,annotation_colors = ann_colors,
         color = colorRampPalette(c("blue", "white", "red"))(100))
dev.off() 

