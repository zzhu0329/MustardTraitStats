
# Load required packages
if (!require("ggplot2")) install.packages("ggplot2")
if (!require("factoextra")) install.packages("factoextra")

library(ggplot2)
library(factoextra)

# =============================================================================
# DATA INPUT
# =============================================================================
# Using built-in dataset for demonstration
data <- iris[, 1:4]

# For your data, use:
# data <- read.delim("clipboard", header = TRUE, row.names = 1)

# =============================================================================
# PCA ANALYSIS
# =============================================================================
pca_result <- prcomp(data, scale. = TRUE)

# =============================================================================
# VISUALIZATION
# =============================================================================
# Score plot
score_plot <- fviz_pca_ind(pca_result, 
             geom.ind = "point",
             palette = "jco",
             addEllipses = FALSE,
             legend.title = "Groups")

print(score_plot)

# Loading plot
loading_plot <- fviz_pca_var(pca_result, 
             addEllipses = FALSE,
             col.var = "contrib",
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
             repel = TRUE)

print(loading_plot)

# =============================================================================
# RESULTS EXPORT
# =============================================================================
# Export scores
scores <- pca_result$x
write.csv(scores, "pca_scores.csv")

# Calculate and export D-values
variance_explained <- pca_result$sdev^2 / sum(pca_result$sdev^2)
D_value <- rowSums(scores[, 1:length(variance_explained)] * variance_explained)
D_value_normalized <- (D_value - min(D_value)) / (max(D_value) - min(D_value))

write.csv(D_value, "D_value.csv")
write.csv(D_value_normalized, "D_value_normalized.csv")

# Variance explanation
cumulative_variance <- cumsum(pca_result$sdev^2 / sum(pca_result$sdev^2))
print("Cumulative variance explained:")
print(cumulative_variance)