
# Load required packages
if (!require("stats")) install.packages("stats")
if (!require("pheatmap")) install.packages("pheatmap")
if (!require("ComplexHeatmap")) install.packages("ComplexHeatmap")

library(stats)
library(pheatmap)
library(ComplexHeatmap)

# =============================================================================
# DATA INPUT
# =============================================================================
# Generate example data
set.seed(123)
data <- matrix(rnorm(100), nrow = 10, ncol = 10)
rownames(data) <- paste("Sample", 1:10, sep = "_")
colnames(data) <- paste("Variable", 1:10, sep = "_")

# For your data, use:
# data <- read.delim("clipboard", header = TRUE, row.names = 1)

# =============================================================================
# DISTANCE CALCULATION AND CLUSTERING
# =============================================================================
# Calculate distance matrix
dist_matrix <- dist(data, method = "euclidean")

# Hierarchical clustering
hclust_result <- hclust(dist_matrix, method = "ward.D2")

# =============================================================================
# VISUALIZATION - DENDROGRAM
# =============================================================================
plot(hclust_result, 
     main = "Hierarchical Clustering Dendrogram", 
     xlab = "Samples", 
     sub = "", 
     cex = 0.8)

# Cut tree and mark clusters
cluster_groups <- cutree(hclust_result, k = 3)
rect.hclust(hclust_result, k = 3, border = 2:4)

# =============================================================================
# VISUALIZATION - HEATMAP
# =============================================================================
# Data transformation (if needed)
data_transformed <- log2(data + 1)

# Create heatmap
heatmap_plot <- pheatmap(data_transformed,
                         main = "Hierarchical Clustering Heatmap",
                         color = colorRampPalette(c("blue", "white", "red"))(50),
                         show_rownames = TRUE,
                         show_colnames = TRUE)

# Extract ordered row names
ordered_row_names <- rownames(data_transformed)[heatmap_plot$tree_row$order]

# =============================================================================
# RESULTS EXPORT
# =============================================================================
# Export cluster assignments
cluster_results <- data.frame(Sample = rownames(data), Cluster = cluster_groups)
write.csv(cluster_results, "cluster_assignments.csv")