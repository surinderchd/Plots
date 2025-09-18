# Load necessary libraries
library(ggplot2)
library(pheatmap)
library(dplyr)
library(tidyr)
setwd("C:/Users/keyuser/Desktop/Akash Proteomics Data/")
raw_counts <- read.csv("C:/Users/keyuser/Desktop/Akash Proteomics Data/refineheatmapdata.csv", row.names = 1)
# R example
#lowest constant
raw_counts[is.na(raw_counts)] <- min(raw_counts, na.rm = TRUE) * 0.5

#replcae with mean
# Keep only numeric columns
numeric_data <- raw_counts[, sapply(raw_counts, is.numeric)]
data_imputed <- t(apply(numeric_data, 1, function(x) {
  if (all(is.na(x))) return(x)  # skip rows that are all NA
  x[is.na(x)] <- mean(x, na.rm = TRUE)
  return(x)
}))

# Convert to data frame
data_imputed <- as.data.frame(data_imputed)
data_imputed$ProteinID <- raw_counts$ProteinID





group_info <- data.frame(
  Group = factor(c("N", "N", "N", "OGD","OGD","OGD"))
)
rownames(group_info) <- colnames(data_imputed)  # Important: rownames must match column names of raw_sig

# Set colors for annotation
ann_colors <- list(
  Group = c(N= "#0072B2", OGD="#CC79A7"))

# Function to z-score rows
z_score <- function(x) {
  t(scale(t(x)))  # transpose, scale, transpose back
}

z_raw <- z_score(data_imputed)




#z_norm <- z_score(normalized_counts)
summary(z_raw)
anyNA(z_raw) 


z_raw_clean <- z_raw[complete.cases(z_raw) & !rowSums(is.infinite(z_raw)), ]

# Heatmap of z-scored normalized counts
pheatmap(z_raw, 
         main = "Z-score Heatmap", 
         show_rownames = FALSE, 
         cluster_cols = FALSE)


pheatmap(z_raw, 
         main = "Z-score Heatmap", 
         show_rownames = FALSE, 
         cluster_cols = FALSE,
         cluster_rows = F,
         color = colorRampPalette(c("blue", "white", "red"))(100))

png("250729_proteiomicsheatmap_publication2.png", width = 1400, height =1900, res =  400) 
pheatmap(z_raw, cluster_rows = F,  main = "Proteomics heatmap",show_rownames = F,show_colnames = F,
         cluster_cols = FALSE, fontsize = 8, annotation_col = group_info,annotation_colors = ann_colors,
         color = colorRampPalette(c("blue", "white", "red"))(100))
dev.off() 


ggsave("2025.png", width = 8, height =8, dpi = 700)