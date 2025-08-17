library(dplyr)
library(tidyr)
library(stringr)
library(lubridate)
library(readr)

# Load adlib data
adlib <- read_csv("adlib_clean2025.csv")

# Parse date correctly
adlib$Date <- dmy(adlib$Date)

# Trim whitespace just to be safe
adlib <- adlib %>%
  mutate(across(starts_with("Actor"), str_trim)) %>%
  mutate(across(starts_with("Recip"), str_trim))

# Create unique row identifier
adlib <- adlib %>% mutate(row_id = row_number())

# Long format for actors (groomers)
long_groomers <- adlib %>%
  pivot_longer(cols = starts_with("Actor"), names_to = "actor_slot", values_to = "Giver") %>%
  filter(!is.na(Giver), Giver != "")

# Long format for recipients (groomees)
long_groomees <- adlib %>%
  pivot_longer(cols = starts_with("Recip"), names_to = "recip_slot", values_to = "Receiver") %>%
  filter(!is.na(Receiver), Receiver != "")

# Merge groomer and groomee pairs by row_id (all combinations per event)
groom_dyads <- inner_join(long_groomers, long_groomees, by = "row_id") %>%
  select(Date = Date.x, Giver, Receiver) %>%
  filter(Giver != "", Receiver != "") %>%
  filter(!str_detect(Giver, "MUN"), !str_detect(Receiver, "MUN"))  


head(groom_dyads)

write_csv(groom_dyads, "groom_data.csv")

groom_data <- read_csv("groom_data.csv")

# Create edge list
library(dplyr)
library(readr)

groom_counts <- groom_data %>%
  group_by(giver_id = Giver, receiver_id = Receiver) %>%
  summarise(groom_count = n(), .groups = "drop")

write.csv(groom_counts, "grooming_edge_list.csv", row.names = FALSE)

# Create grooming network and centrality metrics
library(igraph)
library(readr)

# Read the edge list created
edges <- read_csv("grooming_edge_list.csv") 

# Create directed graph from edge list
groom_net <- graph_from_data_frame(edges, directed = TRUE)

# Assign weights to edges (number of grooming events)
E(groom_net)$weight <- edges$groom_count

# Calculate centrality metrics
centrality_df <- data.frame(
  ID = V(groom_net)$name,
  degree = degree(groom_net, mode = "all"),
  out_degree = degree(groom_net, mode = "out"),
  in_degree = degree(groom_net, mode = "in"),
  strength = strength(groom_net, mode = "all", weights = E(groom_net)$weight),
  eigenvector = eigen_centrality(groom_net, directed = TRUE, weights = E(groom_net)$weight)$vector
)

write.csv(centrality_df, "grooming_centrality_metrics.csv", row.names = FALSE) ## This csv file will have the degree column you are interested in for your social score.




# Calculating monthly non-accumulative degree scores
library(dplyr)
library(tidyr)
library(stringr)
library(lubridate)
library(readr)
library(igraph)

# Load and process the original data
adlib <- read_csv("adlib_clean2025.csv")
adlib$Date <- dmy(adlib$Date)

# Trim whitespace
adlib <- adlib %>%
  mutate(across(starts_with("Actor"), str_trim)) %>%
  mutate(across(starts_with("Recip"), str_trim)) %>%
  mutate(row_id = row_number())

# Create Giver–Receiver dyads
long_groomers <- adlib %>%
  pivot_longer(cols = starts_with("Actor"), names_to = "actor_slot", values_to = "Giver") %>%
  filter(!is.na(Giver), Giver != "")

long_groomees <- adlib %>%
  pivot_longer(cols = starts_with("Recip"), names_to = "recip_slot", values_to = "Receiver") %>%
  filter(!is.na(Receiver), Receiver != "")

groom_dyads <- inner_join(long_groomers, long_groomees, by = "row_id") %>%
  select(Date = Date.x, Giver, Receiver) %>%
  filter(Giver != "", Receiver != "") %>%
  filter(!str_detect(Giver, "MUN"), !str_detect(Receiver, "MUN")) %>%
  mutate(Month = format(Date, "%Y-%m"))

# Get sorted list of months
all_months <- sort(unique(groom_dyads$Month))

# Store results
monthly_centrality <- list()

for (month in all_months) {
  message("Processing month: ", month)
  
  # Filter data for just this month (not cumulative!)
  this_month_data <- groom_dyads %>% filter(Month == month)
  
  # Create edge list
  groom_counts <- this_month_data %>%
    group_by(giver_id = Giver, receiver_id = Receiver) %>%
    summarise(groom_count = n(), .groups = "drop")
  
  # Skip if no grooming occurred
  if (nrow(groom_counts) == 0) next
  
  # Create graph
  groom_net <- graph_from_data_frame(groom_counts, directed = TRUE)
  E(groom_net)$weight <- groom_counts$groom_count
  
  # Compute centrality
  centrality_df <- data.frame(
    ID = V(groom_net)$name,
    degree = degree(groom_net, mode = "all"),
    out_degree = degree(groom_net, mode = "out"),
    in_degree = degree(groom_net, mode = "in"),
    strength = strength(groom_net, mode = "all", weights = E(groom_net)$weight),
    eigenvector = eigen_centrality(groom_net, directed = TRUE, weights = E(groom_net)$weight)$vector,
    Month = month
  )
  
  monthly_centrality[[month]] <- centrality_df
}

# Combine into a single data frame
monthly_scores <- bind_rows(monthly_centrality)

# Save
write_csv(monthly_scores, "monthly_degree_scores_NEW.csv")




# Now creating adjusted degree score based on scan count per month 
library(dplyr)
library(tidyr)
library(stringr)
library(lubridate)
library(readr)
library(igraph)

# Load main data
adlib <- read_csv("adlib_clean2025.csv")
adlib$Date <- dmy(adlib$Date)

# Load scan and ID data
scan_data <- read_csv("scans_cleaned2025.csv")
all_ids <- read_csv("2025_ID_list.csv")

# Convert dates and get months for scans
scan_data$Date <- dmy(scan_data$DATE)
scan_data$Month <- format(scan_data$Date, "%Y-%m")

# Prepare scan data in long format
scan_long <- scan_data %>%
  pivot_longer(cols = starts_with("ID"), names_to = "ScanSlot", values_to = "ID") %>%
  filter(!is.na(ID), ID != "")

# Trim whitespace in actors/recipients in main data
adlib <- adlib %>%
  mutate(across(starts_with("Actor"), str_trim)) %>%
  mutate(across(starts_with("Recip"), str_trim)) %>%
  mutate(row_id = row_number())

# Create Giver-Receiver dyads
long_groomers <- adlib %>%
  pivot_longer(cols = starts_with("Actor"), names_to = "actor_slot", values_to = "Giver") %>%
  filter(!is.na(Giver), Giver != "")

long_groomees <- adlib %>%
  pivot_longer(cols = starts_with("Recip"), names_to = "recip_slot", values_to = "Receiver") %>%
  filter(!is.na(Receiver), Receiver != "")

groom_dyads <- inner_join(long_groomers, long_groomees, by = "row_id") %>%
  select(Date = Date.x, Giver, Receiver) %>%
  filter(Giver != "", Receiver != "") %>%
  filter(!str_detect(Giver, "MUN"), !str_detect(Receiver, "MUN")) %>%
  mutate(Month = format(Date, "%Y-%m"))

# Get sorted list of months
all_months <- sort(unique(groom_dyads$Month))

# Store results
monthly_centrality <- list()

for (month in all_months) {
  message("Processing month: ", month)
  
  # Filter data for this month (non-cumulative)
  this_month_data <- groom_dyads %>% filter(Month == month)
  
  # Create edge list with counts
  groom_counts <- this_month_data %>%
    group_by(giver_id = Giver, receiver_id = Receiver) %>%
    summarise(groom_count = n(), .groups = "drop")
  
  # Skip if no grooming
  if (nrow(groom_counts) == 0) next
  
  # Create graph
  groom_net <- graph_from_data_frame(groom_counts, directed = TRUE)
  E(groom_net)$weight <- groom_counts$groom_count
  
  # Compute centrality measures
  centrality_df <- data.frame(
    ID = V(groom_net)$name,
    degree = degree(groom_net, mode = "all"),
    out_degree = degree(groom_net, mode = "out"),
    in_degree = degree(groom_net, mode = "in"),
    strength = strength(groom_net, mode = "all", weights = E(groom_net)$weight),
    eigenvector = eigen_centrality(groom_net, directed = TRUE, weights = E(groom_net)$weight)$vector,
    Month = month
  )
  
  # Get scan counts for this month
  monthly_scan_counts <- scan_long %>%
    filter(Month == month) %>%
    group_by(ID) %>%
    summarise(Total_Count = n(), .groups = "drop")
  
  # Merge with all IDs to include everyone, fill missing with 0
  centrality_adjusted <- all_ids %>%
    rename(ID = ID) %>%
    left_join(centrality_df, by = "ID") %>%
    left_join(monthly_scan_counts, by = "ID") %>%
    mutate(
      degree = replace_na(degree, 0),
      out_degree = replace_na(out_degree, 0),
      in_degree = replace_na(in_degree, 0),
      strength = replace_na(strength, 0),
      eigenvector = replace_na(eigenvector, 0),
      Total_Count = replace_na(Total_Count, 0),
      adjusted_degree = ifelse(Total_Count > 0, degree / log10(Total_Count), 0),
      Month = month
    )
  
  # Store adjusted scores for this month
  monthly_centrality[[month]] <- centrality_adjusted
}

# Combine all months into one data frame
monthly_scores <- bind_rows(monthly_centrality)

# Save to CSV
write_csv(monthly_scores, "monthly_degree_scores_NEW.csv")












