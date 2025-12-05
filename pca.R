# install.packages("tidyverse")
# install.packages("ggplot2")
# install.packages("factoextra")
# install.packages("dplyr")
#install.packages("ggcorrplot")

library(dplyr)
library(tidyverse)
library(ggplot2)
library(ggcorrplot)
# Load data
data <- read.csv("data.csv")  # Or use read.csv("path-to-dataset")

# Drop ID column and keep diagnosis
data <- data %>% select(-id)
diagnosis <- data$diagnosis
data <- data %>% select(-diagnosis)

data <- data %>% select(-X)
# Perform PCA
# 
# pca_result <- prcomp(data, center = TRUE, scale. = FALSE)
# # Create a dataframe with the first 2 principal components
# pca_data <- data.frame(PC1 = pca_result$x[, 1],
#                        PC2 = pca_result$x[, 2],
#                        
#                        Diagnosis = diagnosis)
# 
# # Save the PCA results to CSV
# write.csv(pca_data, "PCA_BreastCancer.csv", row.names = FALSE)
df_numeric <-  data[sapply(data, is.numeric)]

corr_matrix <- cor(df_numeric,  method = "pearson")
corr_strong <- corr_matrix
corr_strong[abs(corr_strong) < 0.80] <- NA  # hide weak correlations

ggcorrplot(corr_strong,
           method = "square",
           type = "lower",
           lab = TRUE,
           lab_size = 3,
           colors = c("blue", "white", "red"),
           title = "Strong Correlations (|r| > 0.80)",
           ggtheme = ggplot2::theme_minimal()) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
