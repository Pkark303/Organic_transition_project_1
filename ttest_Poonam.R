# Load necessary library
library(dplyr)

# Read your data
# data <- read.csv("your_data.csv")  # If your data is in a CSV file
# Assuming the data is already loaded into a data frame called `data`

# Filter for Perennial-1 treatment
Annual_data <- Rready_bo %>% 
  filter(trt == "Control")

# Conduct paired t-test
t_test_result <- t.test(Control_data$POXC2024, Control_data$POXC2021, paired = TRUE)

# View results
print(t_test_result)


