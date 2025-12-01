library(dplyr)
library(ggplot2)

install.packages("plyr")
library(plyr)


# Fit the linear model
model <- lm(POXC ~ Cmin24, data = Rready)

#jordanwade
Rready <- subset(Rready, Year=="2024")
EB.model <- lm(POXC ~ Cmin24, data=Rready, na.action=na.exclude)
Rready$residual <- resid(EB.model, na.action=na.exclude) 
Rready
plyr::ddply(Rready, .(trt), summarise, avg.res=mean(residual, na.rm=TRUE))



data <- Rready %>% 
  mutate(residuals = resid(model, na.action=na.exclude),
         # Set the desired order for trt levels
         trt = factor(trt, levels = c("Control", "Annual", "Perennial-1", "Perennial-2")))

# Calculate mean and 95% CI for residuals by Year and Treatment
summary_df <- data %>%
  group_by(Year, trt) %>%
  dplyr::summarize(n = n(),
                   mean = mean(residuals),
                   sd = sd(residuals),
                   ci = qt(0.975, df = n - 1) * sd / sqrt(n),
                   .groups = "drop")  # Avoids message about grouping

summary_df

library(dplyr)



# Load the paletteer package
library(paletteer)

# Extract the color palette
custom_palette <- as.character(paletteer_d("ggsci::springfield_simpsons"))

# Apply the palette to the plot
residuals <- ggplot(summary_df, aes(x = factor(Year), y = mean, fill = trt)) +
  geom_bar(stat = "identity", 
           position = position_dodge(width = 0.6), 
           width = 0.5, 
           color = "black") +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  labs(y = "Residuals", 
       x= "",
       fill = " Cover crop\n treatments") +
  theme_bw() +
  theme(
    text = element_text(size = 14),
    plot.title = element_text(size = 16, face = "bold"),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  ) +
  guides(
    color = "none") +
  scale_fill_manual(values = custom_palette) +  # Apply palette to bars
  scale_color_manual(values = custom_palette) + # Apply palette to error bars
  scale_x_discrete(
    expand = expansion(mult = c(0.05, 0.05))
  )

residuals


library(dplyr)

# Fit the linear model
EB.model <- lm(POXC ~ Cmin24, data = Rready, na.action = na.exclude)

# Add residuals to Rready
Rready <- Rready %>% 
  mutate(residual = resid(EB.model, na.action = na.exclude),
# Set the desired order for trt levels
trt = factor(trt, levels = c("Control", "Annual", "Perennial-1", "Perennial-2")))
Rready

# Calculate mean and 95% CI for residuals by Year and Treatment
summary_df <- Rready %>%
  group_by(Year, trt) %>%
  dplyr::summarize(n = n(),
                   mean = mean(residual)) # Avoids message about grouping

summary_df

# Print summarized results
print(summary_residuals)
