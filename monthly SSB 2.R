# Load libraries
library(dplyr)
library(tidyr)
library(stringr)
library(lubridate)

# Load data
adlib <- read.csv("adlib_clean2025.csv", stringsAsFactors = FALSE)
scan_data <- read.csv("scans_cleaned2025.csv", stringsAsFactors = FALSE)
all_ids <- read.csv("2025_ID_list.csv", stringsAsFactors = FALSE)

# Convert dates
adlib$Date <- dmy(adlib$Date)
scan_data$Date <- dmy(scan_data$DATE)

# Extract months
adlib$Month <- format(adlib$Date, "%Y-%m")
scan_data$Month <- format(scan_data$Date, "%Y-%m")

# Get chronological list of months
all_months <- sort(unique(adlib$Month))

# Prepare long-format scan data (assuming ID columns start with "ID")
scan_long <- scan_data %>%
  pivot_longer(cols = starts_with("ID"), names_to = "ScanSlot", values_to = "ID") %>%
  filter(!is.na(ID) & ID != "")

# Initialize list to store per-month scores
monthly_ssb_scores <- list()

# Loop through each month and calculate SSB scores
for (m in all_months) {
  cat("Processing month:", m, "\n")
  
  # Filter adlib data for current month only
  monthly_adlib <- adlib %>%
    filter(Month == m, Action == "M") %>%
    filter(!str_detect(Actor1, "FUN|JVUN") & !str_detect(Recip1, "FUN|JVUN")) %>%
    filter(!(str_detect(Actor1, "MUN") & str_detect(Recip1, "MUN")))
  
  # Count SSB events per individual (Actor1 + Recip1)
  id_counts <- monthly_adlib %>%
    select(Actor1, Recip1) %>%
    pivot_longer(cols = everything(), values_to = "ID") %>%
    count(ID, name = "raw_SSB_score")
  
  # Scan counts for current month only
  monthly_scan_counts <- scan_long %>%
    filter(Month == m) %>%
    group_by(ID) %>%
    summarise(Total_Count = n(), .groups = "drop")
  
  # Merge with all ID list
  ssb_data <- all_ids %>%
    left_join(id_counts, by = "ID") %>%
    left_join(monthly_scan_counts, by = "ID") %>%
    mutate(
      raw_SSB_score = replace_na(raw_SSB_score, 0),
      Total_Count = replace_na(Total_Count, 0),
      adjusted_SSB = ifelse(Total_Count > 0, raw_SSB_score / log10(Total_Count), 0),
      Month = m
    )
  
  # Save this month's data
  monthly_ssb_scores[[m]] <- ssb_data
}

# Combine all months into one data frame
all_monthly_ssb <- bind_rows(monthly_ssb_scores)

plot(all_monthly_ssb)

# Save to CSV
write.csv(all_monthly_ssb, "monthly_adjusted_SSB_NEW.csv", row.names = FALSE)
