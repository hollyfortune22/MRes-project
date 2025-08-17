# Load libraries
library(dplyr)
library(tidyr)
library(stringr)
library(lubridate)

# Load datasets
adlib <- read.csv("adlib_clean2025.csv", stringsAsFactors = FALSE)
scan_data <- read.csv("scans_cleaned2025.csv", stringsAsFactors = FALSE)
all_ids <- read.csv("2025_ID_list.csv", stringsAsFactors = FALSE)

# Convert dates
adlib$Date <- dmy(adlib$Date)
scan_data$Date <- dmy(scan_data$DATE)

# Extract months
adlib$Month <- format(adlib$Date, "%Y-%m")
scan_data$Month <- format(scan_data$Date, "%Y-%m")

# Get all months in order
all_months <- sort(unique(adlib$Month))

# Prepare scan data in long format
scan_long <- scan_data %>%
  pivot_longer(cols = starts_with("ID"), names_to = "ScanSlot", values_to = "ID") %>%
  filter(!is.na(ID) & ID != "")

# List to store monthly DSB scores
monthly_dsb_scores <- list()

for (m in all_months) {
  cat("Processing month:", m, "\n")
  
  # Cumulative adlib data up to and including this month
  cum_adlib <- adlib %>%
    filter(Month == m, Action == "M") %>%
    filter(!str_detect(Actor1, "JVUN") & !str_detect(Recip1, "JVUN")) %>%
    filter(!(str_detect(Actor1, "MUN") & str_detect(Recip1, "MUN"))) %>%
    filter(Recip1 == "FUN")
  
  # Count DSB actions per Actor1
  id_counts <- cum_adlib %>%
    count(Actor1, name = "raw_DSB_score")
  
  # Cumulative scan counts
  cum_scans <- scan_long %>%
    filter(Month == m) %>%
    group_by(ID) %>%
    summarise(Total_Count = n(), .groups = "drop")
  
  # Merge with full ID list
  dsb_data <- all_ids %>%
    left_join(id_counts, by = c("ID" = "Actor1")) %>%
    left_join(cum_scans, by = "ID") %>%
    mutate(
      raw_DSB_score = replace_na(raw_DSB_score, 0),
      Total_Count = replace_na(Total_Count, 0),
      adjusted_DSB = ifelse(Total_Count <= 1, 0, raw_DSB_score / log10(Total_Count)),
      Month = m
    )
  
  # Save to list
  monthly_dsb_scores[[m]] <- dsb_data
}

# Combine all months
all_monthly_dsb <- bind_rows(monthly_dsb_scores)

# Save to CSV
write.csv(all_monthly_dsb, "monthly_adjusted_DSB_NEW.csv", row.names = FALSE)
