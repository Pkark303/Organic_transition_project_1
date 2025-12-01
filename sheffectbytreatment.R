library(ggplot2)
library(dplyr)


# Calculate the changes in POXC for 2024-2022 and 2024-2023
POXC_2024_2021 <- Rready_bo$POXC2024 - Rready_bo$POXC2021
POXC_2023_2021 <- Rready_bo$POXC2023 - Rready_bo$POXC2021
POXC_2022_2021 <- Rready_bo$POXC2022 - Rready_bo$POXC2021

# Prepare treatment and block as factors
block <- as.factor(Rready_bo$Block)
Trt <- factor(Rready_bo$trt, levels = c("Control", "Annual", "Perennial-1", "Perennial-2"))  # Specify the desired order

# Combine data into long format for all three comparisons
Rready_long <- data.frame(
  Rready_bo, block, Trt,
  POXC = c(POXC_2022_2021, POXC_2023_2021, POXC_2024_2021),
  Comparison = rep(c("Year 1", "Year 2", "Year 3"), each = nrow(Rready_bo))  # Directly use the years as labels
)

# Ensure Comparison is a factor with correct levels (Explicitly set levels)
Rready_long$Comparison <- factor(Rready_long$Comparison, levels = c("Year 1", "Year 2", "Year 3"))


# Re-calculate the summary statistics with updated Comparison labels
summary_df <- Rready_long %>%
  group_by(Trt, Comparison) %>%
  dplyr::summarize(
    n = n(),
    mean = mean(POXC),
    sd = sd(POXC),
    ci = qt(0.975, df = n - 1) * sd / sqrt(n)
  )


tpoxc <- ggplot(data = summary_df, aes(x = Comparison, y = mean, color = Trt)) + 
  geom_point(size = 5, position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = mean - ci, ymax = mean + ci), width = 0.4, size = 1,
                position = position_dodge(width = 0.5)) +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  theme_bw() +
  labs(y = expression(atop(Delta~POXC, "(mg kg"^-1~"soil)"))) +  # Correct line break and formatting
  theme(axis.title.x = element_blank(),
        axis.text = element_text(size = 16),
        axis.title = element_text(size = 14),
        plot.margin = margin(10, 10, 10, 50)) +  # Increase left margin
  guides(color = guide_legend(title = NULL))  # Remove the title from the legend

# Show plot
tpoxc


#Cmin24

# Calculate the changes in Cmin for 2024-2022, 2024-2023, and 2023-2022
Cmin24_2024_2021 <- Rready_bo$Cmin242024 - Rready_bo$Cmin242021
Cmin24_2023_2021 <- Rready_bo$Cmin242023 - Rready_bo$Cmin242021
Cmin24_2022_2021 <- Rready_bo$Cmin242022 - Rready_bo$Cmin242021

# Prepare treatment and block as factors
block <- as.factor(Rready_bo$Block)
Trt <- factor(Rready_bo$trt, levels = c("Control", "Annual", "Perennial-1", "Perennial-2"))  # Specify the desired order

# Combine data into long format for all three comparisons
Rready_long <- data.frame(
  Rready_bo, block, Trt,
  Cmin24 = c(Cmin24_2022_2021, Cmin24_2023_2021, Cmin24_2024_2021),
  Comparison = rep(c("Year 1", "Year 2", "Year 3"), each = nrow(Rready_bo))
)

# Ensure Comparison is a factor with correct levels (Explicitly set levels)
Rready_long$Comparison <- factor(Rready_long$Comparison, levels = c("Year 1", "Year 2", "Year 3"))

# Calculate mean and 95% CI for each comparison and treatment
summary_df <- Rready_long %>%
  group_by(Trt, Comparison) %>%
  dplyr::summarize(
    n = n(),
    mean = mean(Cmin24),
    sd = sd(Cmin24),
    ci = qt(0.975, df = n - 1) * sd / sqrt(n),
    .groups = "drop"
  )

tcmin <- ggplot(data = summary_df, aes(x = Comparison, y = mean, color = Trt)) + 
  geom_point(size = 5, position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = mean - ci, ymax = mean + ci), width = 0.4, size = 1,
                position = position_dodge(width = 0.5)) +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  theme_bw() +
  labs(y = expression(atop("\u0394Cmin-24", "(mg kg"^-1~"soil)"))) +  # atop splits the text
  theme(axis.title.x = element_blank(),
        axis.text = element_text(size = 16),
        axis.title = element_text(size = 14),
        plot.margin = margin(10, 10, 10, 50)) + 
  guides(color = guide_legend(title = NULL)) 

tcmin


# Calculate the changes in BG for 2024-2021, 2023-2021, and 2022-2021
BG_2024_2021 <- Rready_bo$BG2024 - Rready_bo$BG2021
BG_2023_2021 <- Rready_bo$BG2023 - Rready_bo$BG2021
BG_2022_2021 <- Rready_bo$BG2022 - Rready_bo$BG2021

# Prepare treatment and block as factors
block <- as.factor(Rready_bo$Block)
Trt <- factor(Rready_bo$trt, levels = c("Control", "Annual", "Perennial-1", "Perennial-2")) 

# Combine data into long format for all three comparisons
Rready_long <- data.frame(
  Rready_bo, block, Trt,
  BG = c(BG_2022_2021, BG_2023_2021, BG_2024_2021),
  Comparison = rep(c("Year 1", "Year 2", "Year 3"), each = nrow(Rready_bo))
)

# Ensure Comparison is a factor with correct levels (Explicitly set levels)
Rready_long$Comparison <- factor(Rready_long$Comparison, levels = c("Year 1", "Year 2", "Year 3"))

# Calculate mean and 95% CI for each comparison and treatment
summary_df <- Rready_long %>%
  group_by(Trt, Comparison) %>%
  dplyr::summarize(
    n = n(),
    mean = mean(BG),
    sd = sd(BG),
    ci = qt(0.975, df = n - 1) * sd / sqrt(n),
    .groups = "drop"
  )

bg <- ggplot(data = summary_df, aes(x = Comparison, y = mean, color = Trt)) + 
  geom_point(size = 5, position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = mean - ci, ymax = mean + ci), width = 0.4, size = 1, 
                position = position_dodge(width = 0.5)) +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  theme_bw() +
  labs(y = expression(atop(Delta~BG, 
                           paste("(", mu*g~"p-nitrophenol"~g^-1~"soil hr"^-1, ")")))) + 
  theme(axis.title.x = element_blank(),
        axis.text = element_text(size = 16),
        axis.title = element_text(size = 14),
        plot.margin = margin(10, 10, 10, 50)) + 
  guides(color = guide_legend(title = NULL))   # Remove legend title


# Show plot
bg



#nag
# Calculate the changes in NAG for 2024-2022, 2024-2023, and 2023-2022
NAG_2024_2021 <- Rready_bo$NAG2024 - Rready_bo$NAG2021
NAG_2023_2021 <- Rready_bo$NAG2023 - Rready_bo$NAG2021
NAG_2022_2021 <- Rready_bo$NAG2022 - Rready_bo$NAG2021

# Prepare treatment and block as factors
block <- as.factor(Rready_bo$Block)
Trt <- factor(Rready_bo$trt, levels = c("Control", "Annual", "Perennial-1", "Perennial-2")) 

# Combine data into long format for all three comparisons
Rready_long <- data.frame(
  Rready_bo, block, Trt,
  NAG = c(NAG_2022_2021, NAG_2023_2021, NAG_2024_2021),
  Comparison = rep(c("Year 1", "Year 2", "Year 3"), each = nrow(Rready_bo))
)

# Ensure Comparison is a factor with correct levels (Explicitly set levels)
Rready_long$Comparison <- factor(Rready_long$Comparison, levels = c("Year 1", "Year 2", "Year 3"))

# Calculate mean and 95% CI for each comparison and treatment
summary_df <- Rready_long %>%
  group_by(Trt, Comparison) %>%
  dplyr:: summarize(
    n = n(),
    mean = mean(NAG),
    sd = sd(NAG),
    ci = qt(0.975, df = n - 1) * sd / sqrt(n),
    .groups = "drop"
  )

nag <- ggplot(data = summary_df, aes(x = Comparison, y = mean, color = Trt)) + 
  geom_point(size = 5, position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = mean - ci, ymax = mean + ci), width = 0.4, size=1,
                position = position_dodge(width = 0.5)) +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  theme_bw() +
  labs(y = expression(atop(Delta~NAG, 
                           paste("(", mu*g~"p-nitrophenol"~g^-1~"soil hr"^-1, ")")))) + 
  theme(axis.title.x = element_blank(),
        axis.text = element_text(size = 14),
        axis.title = element_text(size = 12),
plot.margin = margin(10, 10, 10, 50)) +
  guides(color = guide_legend(title = NULL))

nag


#AP
# Calculate the changes in AP for 2024-2022, 2024-2023, and 2023-2022
AP_2024_2021 <- Rready_bo$AP2024 - Rready_bo$AP2021
AP_2023_2021 <- Rready_bo$AP2023 - Rready_bo$AP2021
AP_2022_2021 <- Rready_bo$AP2022 - Rready_bo$AP2021

# Prepare treatment and block as factors
block <- as.factor(Rready_bo$Block)
Trt <- factor(Rready_bo$trt, levels = c("Control", "Annual", "Perennial-1", "Perennial-2")) 

# Combine data into long format for all three comparisons
Rready_long <- data.frame(
  Rready_bo, block, Trt,
  AP = c(AP_2022_2021, AP_2023_2021, AP_2024_2021),
  Comparison = rep(c("Year 1", "Year 2", "Year 3"), each = nrow(Rready_bo))
)

# Ensure Comparison is a factor with correct levels (Explicitly set levels)
Rready_long$Comparison <- factor(Rready_long$Comparison, levels = c("Year 1", "Year 2", "Year 3"))

# Calculate mean and 95% CI for each comparison and treatment
summary_df <- Rready_long %>%
  group_by(Trt, Comparison) %>%
  dplyr::summarize(
    n = n(),
    mean = mean(AP),
    sd = sd(AP),
    ci = qt(0.975, df = n - 1) * sd / sqrt(n),
    .groups = "drop"
  )

ap <- ggplot(data = summary_df, aes(x = Comparison, y = mean, color = Trt)) + 
  geom_point(size = 5, position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = mean - ci, ymax = mean + ci), width = 0.4, size=1,
                position = position_dodge(width = 0.5)) +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  theme_bw() +
  labs(y = expression(atop(Delta~AP, 
                           paste("(", mu*g~"p-nitrophenol"~g^-1~"soil hr"^-1, ")")))) + 
  theme(axis.title.x = element_blank(),
        axis.text = element_text(size = 14),
        axis.title = element_text(size = 12), 
        plot.margin = margin(10, 10, 10, 50),
        axis.title.y = element_text(hjust = 0.5, vjust = 0.5)) + 
  guides(color = guide_legend(title = NULL))

ap

# Calculate the changes in AS for 2024-2022, 2024-2023, and 2023-2022
AS_2024_2021 <- Rready_bo$AS2024 - Rready_bo$AS2021
AS_2023_2021 <- Rready_bo$AS2023 - Rready_bo$AS2021
AS_2022_2021 <- Rready_bo$AS2022 - Rready_bo$AS2021

# Prepare treatment and block as factors
block <- as.factor(Rready_bo$Block)
Trt <- factor(Rready_bo$trt, levels = c("Control", "Annual", "Perennial-1", "Perennial-2")) 

# Combine data into long format for all three comparisons
Rready_long <- data.frame(
  Rready_bo, block, Trt,
  AS = c(AS_2022_2021, AS_2023_2021, AS_2024_2021),
  Comparison = rep(c("Year 1", "Year 2", "Year 3"), each = nrow(Rready_bo))
)

# Ensure Comparison is a factor with correct levels (Explicitly set levels)
Rready_long$Comparison <- factor(Rready_long$Comparison, levels = c("Year 1", "Year 2", "Year 3"))


# Calculate mean and 95% CI for each comparison and treatment
summary_df <- Rready_long %>%
  group_by(Trt, Comparison) %>%
  dplyr::summarize(
    n = n(),
    mean = mean(AS),
    sd = sd(AS),
    ci = qt(0.975, df = n - 1) * sd / sqrt(n),
    .groups = "drop"
  )

as <- ggplot(data = summary_df, aes(x = Comparison, y = mean, color = Trt)) + 
  geom_point(size = 5, position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = mean - ci, ymax = mean + ci), width = 0.4, size=1,
                position = position_dodge(width = 0.5)) +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  theme_bw() +
  labs(y = expression(atop(Delta~AS, 
                           paste("(", mu*g~"p-nitrophenol"~g^-1~"soil hr"^-1, ")")))) + 
  theme(axis.title.x = element_blank(),
        axis.text = element_text(size = 14),
        axis.title = element_text(size = 12), 
        plot.margin = margin(10, 10, 10, 50),
        axis.title.y = element_text(hjust = 0.5, vjust = 0.5)) + 
  guides(color = guide_legend(title = NULL))

as
# Calculate the changes in PMN for 2024-2022, 2024-2023, and 2023-2022
PMN_2022_2021 <- Rready_bo$PMN2022 - Rready_bo$PMN2021
PMN_2023_2021 <- Rready_bo$PMN2023 - Rready_bo$PMN2021
PMN_2024_2021 <- Rready_bo$PMN2024 - Rready_bo$PMN2021

# Prepare treatment and block as factors
block <- as.factor(Rready_bo$Block)
Trt <- factor(Rready_bo$trt, levels = c("Control", "Annual", "Perennial-1", "Perennial-2")) 


# Combine data into long format for all three comparisons
Rready_long <- data.frame(
  Rready_bo, block, Trt,
  PMN = c(PMN_2022_2021, PMN_2023_2021, PMN_2024_2021),
  Comparison = rep(c("Year 1", "Year 2", "Year 3"), each = nrow(Rready_bo))
)

# Ensure Comparison is a factor with correct levels (Explicitly set levels)
Rready_long$Comparison <- factor(Rready_long$Comparison, levels = c("Year 1", "Year 2", "Year 3"))

# Calculate mean and 95% CI for each comparison and treatment
summary_df <- Rready_long %>%
  group_by(Trt, Comparison) %>%
  dplyr::summarize(
    n = n(),
    mean = mean(PMN),
    sd = sd(PMN),
    ci = qt(0.975, df = n - 1) * sd / sqrt(n),
    .groups = "drop"
  )

pmn <- ggplot(data = summary_df, aes(x = Comparison, y = mean, color = Trt)) + 
  geom_point(size = 5, position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = mean - ci, ymax = mean + ci), width = 0.4, size = 1,
                position = position_dodge(width = 0.5)) +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  theme_bw() +
  labs(y = expression(atop(Delta~PMN, 
                           paste("(", mu*g~N~g^-1~"soil week"^-1, ")")))) + 
  theme(axis.title.x = element_blank(),
        axis.text = element_text(size = 16),
        axis.title = element_text(size = 14),
        plot.margin = margin(10, 10, 10, 50)) +
  guides(color = guide_legend(title = NULL))

# Show plot
pmn


# Calculate the changes in TN for 2024-2022, 2024-2023, and 2023-2022
TN_2022_2021 <- Rready_bo$TN2022 - Rready_bo$TN2021
TN_2023_2021 <- Rready_bo$TN2023 - Rready_bo$TN2021
TN_2024_2021 <- Rready_bo$TN2024 - Rready_bo$TN2021

# Prepare treatment and block as factors
block <- as.factor(Rready_bo$Block)
Trt <- factor(Rready_bo$trt, levels = c("Control", "Annual", "Perennial-1", "Perennial-2")) 

# Combine data into long format for all three comparisons
Rready_long <- data.frame(
  Rready_bo, block, Trt,
  TN = c(TN_2022_2021, TN_2023_2021, TN_2024_2021),
  Comparison = rep(c("Year 1", "Year 2", "Year 3"), each = nrow(Rready_bo))
)

# Ensure Comparison is a factor with correct levels (Explicitly set levels)
Rready_long$Comparison <- factor(Rready_long$Comparison, levels = c("Year 1", "Year 2", "Year 3"))

# Calculate mean and 95% CI for each comparison and treatment
summary_df <- Rready_long %>%
  group_by(Trt, Comparison) %>%
  dplyr::summarize(
    n = n(),
    mean = mean(TN),
    sd = sd(TN),
    ci = qt(0.975, df = n - 1) * sd / sqrt(n),
    .groups = "drop"
  )

# Print the summary dataframe to check the calculated values
summary_df

tn <- ggplot(data = summary_df, aes(x = Comparison, y = mean, color = Trt)) + 
  geom_point(size = 5, position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = mean - ci, ymax = mean + ci), width = 0.4, size = 1,
                position = position_dodge(width = 0.5)) +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  theme_bw() +
  labs(y = expression(atop(Delta~TN, 
                           paste("(g kg"^-1~"soil)")))) + 
  theme(axis.title.x = element_blank(),
        axis.text = element_text(size = 14),
        axis.title = element_text(size = 12),
        plot.margin = margin(10, 10, 10, 50)) +
  guides(color = guide_legend(title = NULL))

tn



# Calculate the changes in TC for 2024-2022, 2024-2023, and 2023-2022
TC_2022_2021 <- Rready_bo$TC2022 - Rready_bo$TC2021
TC_2023_2021 <- Rready_bo$TC2023 - Rready_bo$TC2021
TC_2024_2021 <- Rready_bo$TC2024 - Rready_bo$TC2021


# Prepare treatment and block as factors
block <- as.factor(Rready_bo$Block)
Trt <- factor(Rready_bo$trt, levels = c("Control", "Annual", "Perennial-1", "Perennial-2"))

# Combine data into long format for all three comparisons
Rready_long <- data.frame(
  Rready_bo, block, Trt,
  TC = c(TC_2022_2021, TC_2023_2021, TC_2024_2021),
  Comparison = rep(c("Year 1", "Year 2", "Year 3"), each = nrow(Rready_bo))
)

# Ensure Comparison is a factor with correct levels (Explicitly set levels)
Rready_long$Comparison <- factor(Rready_long$Comparison, levels = c("Year 1", "Year 2", "Year 3"))

# Calculate mean and 95% CI for each comparison and treatment
summary_df <- Rready_long %>%
  group_by(Trt, Comparison) %>%
  dplyr::summarize(
    n = n(),
    mean = mean(TC),
    sd = sd(TC),
    ci = qt(0.975, df = n - 1) * sd / sqrt(n),
    .groups = "drop"
  )

summary_df

tc <- ggplot(data = summary_df, aes(x = Comparison, y = mean, color = Trt)) + 
  geom_point(size = 5, position = position_dodge(width = 0.5)) +
  geom_errorbar(aes(ymin = mean - ci, ymax = mean + ci), width = 0.4, size = 1,
                position = position_dodge(width = 0.5)) +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  theme_bw() +
  labs(y = expression(atop(Delta~SOC, "(g kg"^-1~"soil)"))) +  # Ensures proper line break
  theme(axis.title.x = element_blank(),
        axis.text = element_text(size = 14),
        axis.title = element_text(size = 12),
        plot.margin = margin(10, 10, 10, 50)) +
  guides(color = guide_legend(title = NULL))

tc



#combining all figures
library(patchwork)

combined <- tc+ tpoxc + tcmin + bg + tn + pmn+ nag+ 
  plot_layout(guides = "collect") & 
  theme(
    legend.position = "top",       # Position the legend at the top
    legend.key.size = unit(1.5, "cm"),  # Increase the size of the legend keys
    legend.text = element_text(size = 14),  # Increase the size of the legend text
    legend.title = element_text(size = 16)  # Increase the size of the legend title
  )
print(combined)



