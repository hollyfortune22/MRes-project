library(dplyr)
library(tidyr)
library(lubridate)

# Load adlib dataset
adlib <- read.csv("adlib_clean2025.csv", stringsAsFactors = FALSE)

# Parse dates - assuming dd/mm/yyyy format
adlib$Date <- lubridate::dmy(adlib$Date)

# Create Month variable (YYYY-MM)
adlib$Month <- format(adlib$Date, "%Y-%m")

# Filter relevant actions and recode
adlib <- adlib %>%
  filter(Action %in% c("Ag", "Agg", "Su", "Sub")) %>%
  mutate(Action = recode(Action, "Agg" = "Ag", "Sub" = "Su"))

# Remove JVUN and FUN from Actor1 and Recip1
adlib <- adlib %>%
  filter(!grepl("JVUN|FUN", Actor1), !grepl("JVUN|FUN", Recip1))

# Get all months in chronological order
all_months <- sort(unique(adlib$Month))

# Function to extract interactions (winner-loser pairs)
extract_interactions <- function(df) {
  interactions <- list()
  
  # Aggression: Actor = winner, Recipient = loser
  ag_rows <- filter(df, Action == "Ag")
  for (i in 1:3) {
    for (j in 1:3) {
      winners <- ag_rows[[paste0("Actor", i)]]
      losers <- ag_rows[[paste0("Recip", j)]]
      interactions[[length(interactions) + 1]] <- data.frame(Winner = winners, Loser = losers)
    }
  }
  
  # Submission: Recipient = winner, Actor = loser
  su_rows <- filter(df, Action == "Su")
  for (i in 1:3) {
    for (j in 1:3) {
      winners <- su_rows[[paste0("Recip", j)]]
      losers <- su_rows[[paste0("Actor", i)]]
      interactions[[length(interactions) + 1]] <- data.frame(Winner = winners, Loser = losers)
    }
  }
  
  all_interactions <- bind_rows(interactions) %>%
    filter(!is.na(Winner), !is.na(Loser), Winner != "", Loser != "", !(Winner == "MUN" & Loser == "MUN"))
  
  return(all_interactions)
}

# Function to calculate David's Score
calculate_davids_score <- function(mat) {
  n <- nrow(mat)
  Pij <- matrix(0, n, n)
  rownames(Pij) <- colnames(Pij) <- rownames(mat)
  
  for (i in 1:n) {
    for (j in 1:n) {
      if (i != j) {
        wins <- mat[i, j]
        losses <- mat[j, i]
        total <- wins + losses
        if (total > 0) {
          Pij[i, j] <- wins / total
        }
      }
    }
  }
  
  w <- rowSums(Pij, na.rm = TRUE)
  l <- colSums(Pij, na.rm = TRUE)
  w2 <- Pij %*% w
  l2 <- t(Pij) %*% l
  
  DS <- w + w2 - l - l2
  names(DS) <- rownames(mat)
  return(sort(DS, decreasing = TRUE))
}

# Prepare a list to store results for each month
monthly_scores <- list()

# Loop over each month to calculate snapshot David's Score
for (m in all_months) {
  cat("Processing month:", m, "\n")
  
  # Filter data for the current month only
  month_data <- adlib %>% filter(Month == m)
  
  # Extract winner-loser interactions
  interactions <- extract_interactions(month_data)
  
  # Identify individuals (excluding MUN)
  all_indivs <- unique(c(interactions$Winner, interactions$Loser))
  true_indivs <- setdiff(all_indivs, "MUN")
  
  # Create and populate dominance matrix
  dom_matrix <- matrix(0, nrow = length(true_indivs), ncol = length(true_indivs),
                       dimnames = list(true_indivs, true_indivs))
  
  for (i in 1:nrow(interactions)) {
    winner <- interactions$Winner[i]
    loser <- interactions$Loser[i]
    if (winner %in% true_indivs && loser %in% true_indivs) {
      dom_matrix[winner, loser] <- dom_matrix[winner, loser] + 1
    }
  }
  
  # Calculate David's Scores
  ds <- calculate_davids_score(dom_matrix)
  
  # Store in data frame
  ds_df <- data.frame(ID = names(ds), DavidScore = as.numeric(ds), Month = m, stringsAsFactors = FALSE)
  
  # Add to list
  monthly_scores[[m]] <- ds_df
}

# Combine all monthly scores into one data frame
all_monthly_scores <- bind_rows(monthly_scores)

# Save to CSV
write.csv(all_monthly_scores, "monthly_david_score_NEW.csv", row.names = FALSE)
