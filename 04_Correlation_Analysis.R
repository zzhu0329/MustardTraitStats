
# Load required packages
if (!require("ggplot2")) install.packages("ggplot2")
if (!require("reshape2")) install.packages("reshape2")
if (!require("ggcorrplot")) install.packages("ggcorrplot")
if (!require("corrplot")) install.packages("corrplot")

library(ggplot2)
library(reshape2)
library(ggcorrplot)
library(corrplot)

# =============================================================================
# DATA INPUT
# =============================================================================
# Generate example data
set.seed(123)
data <- data.frame(
  Variable_A = rnorm(100),
  Variable_B = rnorm(100),
  Variable_C = rnorm(100),
  Variable_D = rnorm(100)
)

# For your data, use:
# data <- read.delim("clipboard", row.names = 1)

# =============================================================================
# CORRELATION ANALYSIS
# =============================================================================
# Calculate correlation matrix
cor_matrix <- cor(data, method = "pearson")
cor_matrix_rounded <- round(cor_matrix, 3)

# Calculate p-values
p_matrix <- cor_pmat(data, method = "pearson")
p_matrix_rounded <- round(p_matrix, 3)

# =============================================================================
# VISUALIZATION - BASE R
# =============================================================================
# Upper triangle with significance
corrplot(corr = cor_matrix_rounded, 
         type = "upper", 
         tl.pos = "tp", 
         tl.col = "black",
         p.mat = p_matrix_rounded,
         insig = "label_sig",
         sig.level = c(0.01, 0.05),
         pch.cex = 1,
         pch.col = "black",
         order = "original",
         col = rev(COL2("RdBu")))

# Lower triangle
corrplot(corr = cor_matrix_rounded, 
         type = "lower", 
         add = TRUE,
         tl.pos = "n",
         p.mat = p_matrix_rounded,
         insig = "label_sig",
         sig.level = c(0.01, 0.05),
         pch.cex = 1,
         pch.col = "black",
         order = "original",
         col = rev(COL2("RdBu")))

# =============================================================================
# VISUALIZATION - GGPLOT2
# =============================================================================
melted_cor_matrix <- melt(cor_matrix_rounded)

ggplot_heatmap <- ggplot(data = melted_cor_matrix, 
                         aes(x = Var1, y = Var2, fill = value)) +
  geom_tile() +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white", 
                       midpoint = 0, limit = c(-1, 1)) +
  theme_minimal() +
  labs(title = "Correlation Matrix",
       x = "",
       y = "",
       fill = "Correlation") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(ggplot_heatmap)

# =============================================================================
# RESULTS EXPORT
# =============================================================================
write.csv(cor_matrix_rounded, "correlation_matrix.csv")
write.csv(p_matrix_rounded, "correlation_pvalues.csv")