library(tidyverse)

# Function to read a file, clean column names and add RemainStatus
read_and_clean <- function(file) {
  df <- read_csv(file, col_types = cols(.default = "c"))
  
  # Rename columns
  df <- df %>%
    rename_with(~ str_replace_all(., regex("^(n group|ngroup|ActualGroup|Actual Group|LastGroup|Last Group)$"), "LastGroup")) %>%
    rename_with(~ str_replace_all(., regex("^(GROUP|Group|Natal Group|NatalGroup)$", ignore_case = TRUE), "NatalGroup")) %>%
    rename_with(~ str_replace_all(., regex(".*ID.*", ignore_case = TRUE), "ID"))
  
  # Add RemainStatus column
  df <- df %>%
    mutate(
      RemainStatus = if_else(
        is.na(NatalGroup) | is.na(LastGroup), NA_integer_,
        if_else(NatalGroup == LastGroup, 1L, 0L)
      )
    )
  
  return(df)
}

# List all census CSV files in the working directory
csv_files <- list.files(pattern = "_census\\.csv$")

# Read, clean and assign each file to a separate variable
for (file in csv_files) {
  df_name <- tools::file_path_sans_ext(file)  # Strip ".csv"
  assign(df_name, read_and_clean(file), envir = .GlobalEnv)
}


# Creating a table of RemainStatus for each month and year available 

# Get a list of all loaded data frame names
census_df_names <- ls(pattern = "_census$")

# Extract just ID and RemainStatus from each and rename RemainStatus with file name
remain_tables <- map(census_df_names, function(df_name) {
  df <- get(df_name)
  df %>%
    select(ID, RemainStatus) %>%
    rename(!!paste0(df_name, "_RemainStatus") := RemainStatus)
})

# Reduce them all into one wide table by ID
remain_summary <- reduce(remain_tables, full_join, by = "ID")

# Creating column for TotalMonthsRemaining
remain_summary <- remain_summary %>%
  mutate(TotalMonthsRemaining = rowSums(select(., -ID), na.rm = TRUE))

#need to do something about the NA values because it isn't representative

#create column for MonthsDataAvailable

library(dplyr)
library(purrr)

remain_summary <- remain_summary %>%
  mutate(
    MonthsDataAvailable = rowSums(select(., contains("RemainStatus")) == 1, na.rm = TRUE) + 
      rowSums(select(., contains("RemainStatus")) == 0, na.rm = TRUE)
  )





# Checking natal group consistency 
# Extract NatalGroup data for each individual across all months/years
natal_group_tables <- map(census_df_names, function(df_name) {
  df <- get(df_name)
  df %>%
    select(ID, NatalGroup) %>%
    rename(!!paste0(df_name, "_NatalGroup") := NatalGroup)
})

# Reduce them all into one wide table by ID
natal_group_summary <- reduce(natal_group_tables, full_join, by = "ID")

# Create a new column that identifies whether an individual changed their natal group
natal_group_summary <- natal_group_summary %>%
  mutate(
    NatalGroupChange = case_when(
      apply(select(., contains("NatalGroup")), 1, function(x) length(unique(na.omit(x))) > 1) ~ "Changed",
      TRUE ~ "Same"
    )
  )

# Summarize the count of individuals who changed vs those who stayed the same
change_summary <- natal_group_summary %>%
  count(NatalGroupChange)

# View the summary of how many individuals changed groups or stayed the same
print(change_summary)
#so it's actually only 45 individuals who have changed natal groups and 5560 which have same natal group

# Save natal_group_summary as csv file
write_csv(natal_group_summary, "natal_group_summary_new2.csv")

# Removing changed individuals and creating new csv file without them 
# Filter out individuals who changed their natal group from the natal_group_summary
natal_group_same <- natal_group_summary %>%
  filter(NatalGroupChange == "Same")

# Extract the ID of individuals who stayed in the same group
same_group_ids <- natal_group_same$ID

# Filter the remain_summary table to keep only individuals who stayed in the same natal group
remain_summary_cleaned <- remain_summary %>%
  filter(ID %in% same_group_ids)

# Write the cleaned remain_summary to a new CSV file
write_csv(remain_summary_cleaned, "RemainStatus_cleaned_new2.csv")


