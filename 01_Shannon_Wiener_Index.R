
# Load required packages
if (!require("vegan")) install.packages("vegan")
if (!require("tidyverse")) install.packages("tidyverse")
library(vegan)
library(tidyverse)

# =============================================================================
# FUNCTION: Calculate Shannon-Wiener Index
# =============================================================================
shannon_wiener_index <- function(species_counts) {
  # Calculate relative abundance
  proportions <- species_counts / sum(species_counts)
  
  # Remove zero abundance species (log(0) is undefined)
  proportions <- proportions[proportions > 0]
  
  # Calculate Shannon-Wiener index
  shannon_index <- -sum(proportions * log(proportions))
  
  return(shannon_index)
}

# =============================================================================
# DATA INPUT
# =============================================================================
# Method 1: Direct matrix input
species_abundance <- matrix(c(5, 2, 0, 0, 0, 0,
                              0, 4, 1, 0, 0, 0,
                              0, 0, 0, 3, 1, 1,
                              1, 0, 0, 0, 5, 2),
                            nrow = 4, byrow = TRUE,
                            dimnames = list(Sites = c("A", "B", "C", "D"),
                                            Species = c("S1", "S2", "S3", "S4", "S5", "S6")))

# Method 2: Read from clipboard (uncomment if needed)
# data <- read.delim("clipboard", header = FALSE)

# =============================================================================
# ANALYSIS
# =============================================================================
# Using vegan package
shannon_vegan <- diversity(species_abundance, index = "shannon")
print("Shannon-Wiener Index (vegan package):")
print(shannon_vegan)

# Using custom function
shannon_custom <- apply(species_abundance, 1, shannon_wiener_index)
print("Shannon-Wiener Index (custom function):")
print(shannon_custom)

# =============================================================================
# DATA CLASSIFICATION (Optional)
# =============================================================================
data_classified <- species_abundance |>
  as.data.frame() |>
  mutate(cl = case_when(
    rowSums(.) <= mean(rowSums(.)) - 2*sd(rowSums(.)) ~ "1",
    rowSums(.) <= mean(rowSums(.)) - 1.5*sd(rowSums(.)) & 
      rowSums(.) > mean(rowSums(.)) - 2*sd(rowSums(.)) ~ "2",
    # ... additional classification rules
    TRUE ~ "10"
  ))

print("Data classification summary:")
print(table(data_classified$cl))