
library(tidyverse)

# Summarize Cmin across treatments (trt) and years
cmin_summary <- Rready_bo %>%
  group_by(trt, Year) %>%  # Group by treatment and year
  summarize(
    mean_Cmin = mean(Cmin24, na.rm = TRUE),  # Mean Cmin
    sd_Cmin = sd(Cmin24, na.rm = TRUE),      # Standard deviation
    min_Cmin = min(Cmin24, na.rm = TRUE),    # Minimum value
    max_Cmin = max(Cmin24, na.rm = TRUE),    # Maximum value
    n = n()                                # Sample size
  )

# Display the summary
print(cmin_summary)

# Summarize Cmin across treatments (trt) and years, including CV
cmin_summary <- Rready_bo %>%
  group_by( trt) %>%  # Group by treatment and year
  summarize(
    mean_Cmin = mean(POXC, na.rm = TRUE),  # Mean Cmin
    sd_Cmin = sd(POXC, na.rm = TRUE),      # Standard deviation
    min_Cmin = min(Cm, na.rm = TRUE),    # Minimum value
    max_Cmin = max(Cmin24, na.rm = TRUE),    # Maximum value
    n = n(),                               # Sample size
    CV_Cmin = (sd(Cmin24, na.rm = TRUE) / mean(Cmin24, na.rm = TRUE)) * 100  # Coefficient of variation
  )

# Display the summary
print(cmin_summary)
