install.packages("see")         # for plotting functions
install.packages("parameters")  # for resid_panel and other diagnostics


library(lme4)
library(emmeans)
library(dplyr)



#if the data is not normal
#poxc 2022
library(lme4)
library(lmerTest)
library(emmeans)

# --- Step 1: Box–Cox transform (λ = -1)
Rready_bo <- Rready_bo %>%
  mutate(POXC2022_bc = (POXC2022^(-1) - 1) / (-1),
         Block = as.factor(Block))

# --- Step 2: Mixed model
model_bc <- lmer(POXC2022_bc ~ trt + (1 | Block), data = Rready_bo)

summary(model_bc)
anova(model_bc) 


# Assumption checks
shapiro.test(residuals(model))

# --- Step 3: Tukey post-hoc (gives estimates, SE, t ratio, p-value)
emm_bc <- emmeans(model_bc, ~ trt)
emm_bc

tukey_bc <- pairs(emm_bc, adjust = "tukey")

print(tukey_bc)


# --- Step 5: Raw descriptive means (original POXC scale)
raw_means <- Rready_bo %>%
  group_by(trt) %>%
  summarise(
    mean_POXC2022 = mean(POXC2022, na.rm = TRUE),
    sd_POXC2022   = sd(POXC2022, na.rm = TRUE),
    n             = n(),
    se_POXC2022   = sd_POXC2022 / sqrt(n),
    .groups = "drop"
  )
raw_means

str(Rready_bo)

#TC2022
summary(powerTransform(Rready_bo$AS2024))

library(lme4)
library(lmerTest)
library(car)
library(emmeans)
library(dplyr)

# --- Step 1: Transform TC2022 (1 / sqrt(TC2022))
Rready_bo <- Rready_bo %>%
  mutate(TC2022_tr = 1 / sqrt(TC2022),
         Block = as.factor(Block))

# --- Step 2: Mixed model with Block as random effect
model_tc <- lmer(TC2022_tr ~ trt + (1 | Block), data = Rready_bo)

summary(model_tc)
anova(model_tc) 

# --- Step 4: Tukey post-hoc (on transformed scale)
emm_tc <- emmeans(model_tc, ~ trt)
emm_tc
tukey_tc <- pairs(emm_tc, adjust = "tukey")
print(tukey_tc)

# --- Step 5: Raw descriptive means (original TC2022 scale for reporting)
raw_means_tc <- Rready_bo %>%
  group_by(trt) %>%
  summarise(
    mean_TC2022 = mean(TC2022, na.rm = TRUE),
    sd_TC2022   = sd(TC2022, na.rm = TRUE),
    n           = n(),
    se_TC2022   = sd_TC2022 / sqrt(n),
    .groups = "drop"
  )

print(raw_means_tc)

#nag2023

# Mixed-effects model with block as random effect
model_nag <- lmer(log(NAG2023) ~ trt + (1 | Block), data = Rready_bo)
summary(model_nag)
anova(model_nag) 

# --- Step 4: Tukey post-hoc (on transformed scale)
emm_nag <- emmeans(model_nag, ~ trt)
emm_nag
tukey_nag <- pairs(emm_nag, adjust = "tukey")
print(tukey_nag)

# --- Step 5: Raw descriptive means (original scale)
raw_means_nag <- Rready_bo %>%
  group_by(trt) %>%
  summarise(
    mean_NAG2023 = mean(NAG2023, na.rm = TRUE),
    sd_NAG2023   = sd(NAG2023, na.rm = TRUE),
    n            = n(),
    se_NAG2023   = sd_NAG2023 / sqrt(n),
    .groups = "drop"
  )

print(raw_means_nag)

#NAG2022
library(lme4)
library(lmerTest)
library(car)
library(emmeans)
library(dplyr)

# --- Step 1: Transform NAG2022 (1 / sqrt)
Rready_bo <- Rready_bo %>%
  mutate(NAG2022_tr = 1 / sqrt(NAG2022),
         Block = as.factor(Block))

# --- Step 2: Mixed model with Block as random effect
model_nag22 <- lmer(NAG2022_tr ~ trt + (1 | Block), data = Rready_bo)

summary(model_nag22)
anova(model_nag22) 

# --- Step 4: Tukey post-hoc (on transformed scale)
emm_nag22 <- emmeans(model_nag22, ~ trt)
tukey_nag22 <- pairs(emm_nag22, adjust = "tukey")
print(tukey_nag22)

# --- Step 5: Raw descriptive means (original scale, for reporting)
raw_means_nag22 <- Rready_bo %>%
  group_by(trt) %>%
  summarise(
    mean_NAG2022 = mean(NAG2022, na.rm = TRUE),
    sd_NAG2022   = sd(NAG2022, na.rm = TRUE),
    n            = n(),
    se_NAG2022   = sd_NAG2022 / sqrt(n),
    .groups = "drop"
  )

print(raw_means_nag22)

#AS2024


# --- Step 1: Square transform
Rready_bo <- Rready_bo %>%
  mutate(AS2024_tr = AS2024^2,
         Block = as.factor(Block))

# --- Step 2: Mixed model with Block as random effect
model_as24 <- lmer(AS2024_tr ~ trt + (1 | Block), data = Rready_bo)

# --- Step 3: Type III ANOVA
summary(model_as24)
anova(model_as24) 

# --- Step 4: Tukey post-hoc (on transformed scale)
emm_as24 <- emmeans(model_as24, ~ trt)
tukey_as24 <- pairs(emm_as24, adjust = "tukey")
print(tukey_as24)

# --- Step 5: Raw descriptive means (original scale, for reporting)
raw_means_as24 <- Rready_bo %>%
  group_by(trt) %>%
  summarise(
    mean_AS2024 = mean(AS2024, na.rm = TRUE),
    sd_AS2024   = sd(AS2024, na.rm = TRUE),
    n           = n(),
    se_AS2024   = sd_AS2024 / sqrt(n),
    .groups = "drop"
  )

print(raw_means_as24)



#for the data that is normal

# Mixed-effects model with block as random effect
model <- lmer(AP2024 ~ trt + (1 | Block), data = Rready_bo)
summary(model)
anova(model)  # Type III ANOVA table with F tests


# Diagnostics panel
resid_panel(model,
            plots = c("qq", "hist", "resid", "fitted"),
            smoother = TRUE,
            qqbands = TRUE)

# Assumption checks
shapiro.test(residuals(model_as24))                          # normality of residuals
car::leveneTest(residuals(model) ~ Rready_bo$trt) 

library(emmeans)

# Tukey post hoc comparison (correct adjust)
emmeans_model_tukey <- emmeans(model, pairwise ~ trt, adjust = "tukey")

# View estimated marginal means
emmeans_model_tukey$emmeans

# View pairwise comparisons with Tukey HSD
emmeans_model_tukey$contrasts

# --- Step 5: Raw descriptive means (original POXC scale)
raw_means <- Rready_bo %>%
  group_by(trt) %>%
  summarise(
    mean_TN2023 = mean(TN2023, na.rm = TRUE),
    sd_TN2023   = sd(TN2023, na.rm = TRUE),
    n             = n(),
    se_TN2023   = sd_TN2023 / sqrt(n),
    .groups = "drop"
  )
raw_means

str(Rready_bo)
