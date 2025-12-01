png("correlation_plots.png", width = 2400, height = 2400, res = 300)
par(mfrow = c(2, 2), mar = c(5, 5, 2, 2)) 

install.packages("Hmisc")   # run once
library(Hmisc)              # load every session
library(corrplot)


#final
# Ensure that only numeric columns are included
data_numeric <- data[sapply(data, is.numeric)]  # Select numeric columns only

# Create correlation matrix and calculate significance levels
cor_matrix <- cor(data_numeric, use = "complete.obs")  # Handle missing values
res <- rcorr(as.matrix(data_numeric))

corrplot(cor_matrix,
         method = "ellipse",
         type = "lower",         # Show only lower triangle
         tl.col = "red",
         addCoef.col = "black",
         number.cex = 0.9,       # Adjust number size
         sig.level = 0.05,
         p.mat = res$P,
         insig = "blank",
         cl.pos = "b"            # Position the legend at the bottom
)

library(corrplot)


# 2022 Analysis
# Ensure that only numeric columns are included
data_numeric_2022 <- X2022[sapply(X2022, is.numeric)]  # Select numeric columns only

# Create correlation matrix and calculate significance levels
cor_matrix_2022 <- cor(data_numeric_2022, use = "complete.obs")  # Handle missing values
res_2022 <- rcorr(as.matrix(data_numeric_2022))

# Plot correlation matrix for 2022
corrplot(cor_matrix_2022,
         method = "ellipse",
         type = "lower",         # Show only lower triangle
         tl.col = "red",         # Color of variable labels
         addCoef.col = "black",  # Color of correlation coefficients
         number.cex = 1.0,         # Adjust number size
         sig.level = 0.05,
         p.mat = res_2022$P,
         insig = "blank",        # Leave blank for non-significant correlations
         cl.pos = "b",           # Position the legend at the bottom
         tl.cex = 1.0)           # Increase size of the labels

library(corrplot)
library(Hmisc)

# Ensure that only numeric columns are included
data_numeric_2022 <- X2022[sapply(X2022, is.numeric)]  # Select numeric columns only

# Create correlation matrix and calculate significance levels
cor_matrix_2022 <- cor(data_numeric_2022, use = "complete.obs")  # Handle missing values
res_2022 <- rcorr(as.matrix(data_numeric_2022))

# Plot correlation matrix for 2022
corrplot(cor_matrix_2022,
         method = "ellipse",      # Use ellipses to show correlation
         type = "lower",          # Only show the lower triangle
         tl.col = "red",          # Color of the text labels
         addCoef.col = "black",   # Color of correlation coefficients
         number.cex = 1.0,        # Adjust the size of the correlation coefficients
         sig.level = 0.05,        # Only show significant results
         p.mat = res_2022$P,      # P-values to calculate significance
         insig = "blank",         # Leave blank for non-significant correlations
         cl.pos = "b",            # Position the legend at the bottom
         tl.cex = 1.0,            # Increase the size of the text labels            # Rotate labels for better readability
         plot.margin = margin(10, 10, 10, 50)  # Adjust margins to give space for labels
)


# 2023 Analysis
# Ensure that only numeric columns are included
data_numeric_2023 <- X2023[sapply(X2023, is.numeric)]  # Select numeric columns only

# Create correlation matrix and calculate significance levels
cor_matrix_2023 <- cor(data_numeric_2023, use = "complete.obs")  # Handle missing values
res_2023 <- rcorr(as.matrix(data_numeric_2023))

# Plot correlation matrix for 2023
corrplot(cor_matrix_2023,
         method = "ellipse",
         type = "lower",         # Show only lower triangle
         tl.col = "red",         # Color of variable labels
         addCoef.col = "black",  # Color of correlation coefficients
         number.cex = 1.5,         # Adjust number size
         sig.level = 0.05,
         p.mat = res_2023$P,
         insig = "blank",        # Leave blank for non-significant correlations
         cl.pos = "b",           # Position the legend at the bottom
         tl.cex = 1.5)           # Increase size of the labels

# 2024 Analysis
# Ensure that only numeric columns are included
data_numeric_2024 <- X2024[sapply(X2024, is.numeric)]  # Select numeric columns only

# Create correlation matrix and calculate significance levels
cor_matrix_2024 <- cor(data_numeric_2024, use = "complete.obs")  # Handle missing values
res_2024 <- rcorr(as.matrix(data_numeric_2024))

# Plot correlation matrix for 2024
corrplot(cor_matrix_2024,
         method = "ellipse",
         type = "lower",         # Show only lower triangle
         tl.col = "red",         # Color of variable labels
         addCoef.col = "black",  # Color of correlation coefficients
         number.cex = 1.5,         # Adjust number size
         sig.level = 0.05,
         p.mat = res_2024$P,
         insig = "blank",        # Leave blank for non-significant correlations
         cl.pos = "b",           # Position the legend at the bottom
         tl.cex = 1.5)           # Increase size of the labels

