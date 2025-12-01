library(dplyr)
library(ggplot2)

library(dplyr)
library(ggplot2)



# Calculate the new variables
tnn <- Rready$TN * 10
tcc <- Rready$TC * 10
poxcg <- Rready$POXC / 1000
respg <- Rready$Cmin24 / 1000
nagg <- Rready$NAG * 0.001
pmng <- Rready$PMN * 0.001

# Add the new variables to the data frame
Rready <- data.frame(Rready, tnn, tcc, poxcg, respg, nagg, pmng)

# Calculate the percentages for poxcp, respp, nagp, pmnp
poxcp <- (Rready$poxcg * 100) / Rready$TC
respp <- (Rready$respg * 100) / Rready$TC
nagp <- (Rready$nagg * 100) / Rready$TN
pmnp <- (Rready$pmng * 100) / Rready$TN

# Add the new percentage variables to the data frame
Rready <- data.frame(Rready, poxcp, respp, nagp, pmnp)

# Summarize the data to get means and standard errors for each treatment and year
plotdata <- Rready %>% 
  group_by(trt, Year) %>%
  summarize(
    n = n(), 
    mean = mean(poxcp), 
    se = sd(poxcp) / sqrt(n)
  ) %>%
  ungroup()  # Ungroup to avoid issues in facetting

# Define the desired order of levels for the treatments
trt_levels <- c("CT", "T3-A", "T1-P", "T2-P")

# Convert trt to a factor with the desired order
plotdata$trt <- factor(plotdata$trt, levels = trt_levels)

# Define a custom color palette for the treatments
trt_colors <- c("CT" = "skyblue", "T3-A" = "skyblue", "T1-P" = "skyblue", "T2-P" = "skyblue")

# Create the bar plot separated by year with custom colors
ggplot(plotdata, aes(x = trt, y = mean, fill = trt)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.1) + 
  labs(x = "Treatments", y = "POXC(%)") + 
  theme_bw(base_family = "sans") +  # Use a clean theme
  theme(
    axis.text = element_text(size = 12, face = "bold"),  # Axis text size and style
    axis.title.x = element_text(size = 14, face = "bold"),  # X-axis label size and style
    axis.title.y = element_text(size = 14, face = "bold"),  # Y-axis label size and style
    strip.text = element_text(size = 14, face = "bold"),     # Facet label size and style
    legend.position = "none"  # Hide the legend for clarity
  ) +
  scale_fill_manual(values = trt_colors) +  # Apply custom colors
  facet_wrap(~ Year)  # Separate the plot by 'Year'

Respiration
# Summarize the data to get means and standard errors for each treatment and year
plotdata <- Rready %>% 
  group_by(trt, Year) %>%
  summarize(
    n = n(), 
    mean = mean(respp), 
    se = sd(respp) / sqrt(n)
  ) %>%
  ungroup()  # Ungroup to avoid issues in facetting

# Define the desired order of levels for the treatments
trt_levels <- c("CT", "T3-A", "T1-P", "T2-P")

# Convert trt to a factor with the desired order
plotdata$trt <- factor(plotdata$trt, levels = trt_levels)

# Define a custom color palette for the treatments
trt_colors <- c("CT" = "mistyrose", "T3-A" = "mistyrose", "T1-P" = "mistyrose", "T2-P" = "mistyrose")

# Create the bar plot separated by year with custom colors
ggplot(plotdata, aes(x = trt, y = mean, fill = trt)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.1) + 
  labs(x = "Treatments", y = "Mineralizable Carbon (%)") + 
  theme_bw(base_family = "sans") +  # Use a clean theme
  theme(
    axis.text = element_text(size = 12, face = "bold"),  # Axis text size and style
    axis.title.x = element_text(size = 14, face = "bold"),  # X-axis label size and style
    axis.title.y = element_text(size = 14, face = "bold"),  # Y-axis label size and style
    strip.text = element_text(size = 14, face = "bold"),     # Facet label size and style
    legend.position = "none"  # Hide the legend for clarity
  ) +
  scale_fill_manual(values = trt_colors) +  # Apply custom colors
  facet_wrap(~ Year)  # Separate the plot by 'Year'

#nag

# Summarize the data to get means and standard errors for each treatment and year
plotdata <- Rready %>% 
  group_by(trt, Year) %>%
  summarize(
    n = n(), 
    mean = mean(nagp), 
    se = sd(nagp) / sqrt(n)
  ) %>%
  ungroup()  # Ungroup to avoid issues in facetting

# Define the desired order of levels for the treatments
trt_levels <- c("CT", "T3-A", "T1-P", "T2-P")

# Convert trt to a factor with the desired order
plotdata$trt <- factor(plotdata$trt, levels = trt_levels)

# Define a custom color palette for the treatments
trt_colors <- c("CT" = "tan", "T3-A" = "tan", "T1-P" = "tan", "T2-P" = "tan")

# Create the bar plot separated by year with custom colors
ggplot(plotdata, aes(x = trt, y = mean, fill = trt)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.1) + 
  labs(x = "Treatments", y = "NAG(%)") + 
  theme_bw(base_family = "sans") +  # Use a clean theme
  theme(
    axis.text = element_text(size = 12, face = "bold"),  # Axis text size and style
    axis.title.x = element_text(size = 14, face = "bold"),  # X-axis label size and style
    axis.title.y = element_text(size = 14, face = "bold"),  # Y-axis label size and style
    strip.text = element_text(size = 14, face = "bold"),     # Facet label size and style
    legend.position = "none"  # Hide the legend for clarity
  ) +
  scale_fill_manual(values = trt_colors) +  # Apply custom colors
  facet_wrap(~ Year)  # Separate the plot by 'Year'

#pmn

# Summarize the data to get means and standard errors for each treatment and year
plotdata <- Rready %>% 
  group_by(trt, Year) %>%
  summarize(
    n = n(), 
    mean = mean(pmnp), 
    se = sd(pmnp) / sqrt(n)
  ) %>%
  ungroup()  # Ungroup to avoid issues in facetting

# Define the desired order of levels for the treatments
trt_levels <- c("CT", "T3-A", "T1-P", "T2-P")

# Convert trt to a factor with the desired order
plotdata$trt <- factor(plotdata$trt, levels = trt_levels)

# Define a custom color palette for the treatments
trt_colors <- c("CT" = "thistle1", "T3-A" = "thistle1", "T1-P" = "thistle1", "T2-P" = "thistle1")

# Create the bar plot separated by year with custom colors
ggplot(plotdata, aes(x = trt, y = mean, fill = trt)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.1) + 
  labs(x = "Treatments", y = "PMN(%)") + 
  theme_bw(base_family = "sans") +  # Use a clean theme
  theme(
    axis.text = element_text(size = 12, face = "bold"),  # Axis text size and style
    axis.title.x = element_text(size = 14, face = "bold"),  # X-axis label size and style
    axis.title.y = element_text(size = 14, face = "bold"),  # Y-axis label size and style
    strip.text = element_text(size = 14, face = "bold"),     # Facet label size and style
    legend.position = "none"  # Hide the legend for clarity
  ) +
  scale_fill_manual(values = trt_colors) +  # Apply custom colors
  facet_wrap(~ Year)  # Separate the plot by 'Year'



