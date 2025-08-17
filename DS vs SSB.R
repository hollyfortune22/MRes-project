# Load data
males <- read.csv("Male_Master_Sheet_2025_new.csv")

# Load libraries
library(dplyr)

# Filter for individuals with total_scan_count >= 10 
males_filtered <- males %>%
  filter(total_scan_count >= 10)

# Remove NAs in important columns
males_clean <- na.omit(males_filtered[, c("adjusted_DSB", "adjusted_SSB", "DS")])

# Create log-transformed variables
males_clean$LogSSB <- log(males_clean$adjusted_SSB + 1)
males_clean$LogDSB <- log(males_clean$adjusted_DSB + 1)


# GLM for SSB ~ DS
model_ssb <- glm(LogSSB ~ DS, data = males_clean, family = gaussian())

summary(model_ssb)

# GLM for DSB ~ DS
model_dsb <- glm(LogDSB ~ DS, data = males_clean, family = gaussian())

summary(model_dsb)




