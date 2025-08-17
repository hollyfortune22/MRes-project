library(tidyverse)
library(janitor)
library(lubridate)

# Load census data files matching pattern
census_files <- list.files(
  pattern = "^(jan|feb|march|april|may|june|july|aug|sept|oct|nov|dec)?_?(2017|2018|2019|2020|2021|2022|2023|2024|2025)_census\\.csv$",
  ignore.case = TRUE
)

read_and_clean <- function(file) {
  # Extract month part from filename (could be full month or abbreviation)
  month_raw <- str_extract(file, "^[a-zA-Z]+") %>% tolower()
  
  # Convert full month names to 3-letter abbreviation if needed
  month <- if_else(
    str_sub(month_raw, 1, 3) %in% tolower(month.abb),
    str_sub(month_raw, 1, 3),
    # fallback: convert full month name to abbreviation
    case_when(
      month_raw == "january"   ~ "jan",
      month_raw == "february"  ~ "feb",
      month_raw == "march"     ~ "mar",
      month_raw == "april"     ~ "apr",
      month_raw == "may"       ~ "may",
      month_raw == "june"      ~ "jun",
      month_raw == "july"      ~ "jul",
      month_raw == "august"    ~ "aug",
      month_raw == "september" ~ "sep",
      month_raw == "october"   ~ "oct",
      month_raw == "november"  ~ "nov",
      month_raw == "december"  ~ "dec",
      TRUE                     ~ NA_character_
    )
  )
  
  month_num <- match(month, tolower(month.abb))
  year <- as.numeric(str_extract(file, "20\\d{2}"))
  
  df <- read_csv(file, col_types = cols(.default = "c")) %>%
    clean_names() %>%
    rename_with(~ str_replace_all(., regex("^(n_group|ngroup|actual_group|last_group)$"), "last_group")) %>%
    rename_with(~ str_replace_all(., regex("^(group|natal_group)$"), "natal_group")) %>%
    rename_with(~ str_replace_all(., regex(".*id.*"), "id")) %>%
    mutate(
      sex = tolower(sex),
      natal_group = toupper(natal_group),
      last_group = toupper(last_group),
      age = if ("age" %in% names(.)) as.numeric(age) else NA_real_,
      year_month = if_else(!is.na(month_num),
                           paste(year, str_pad(month_num, 2, pad = "0"), sep = "-"),
                           NA_character_)
    )
  
  return(df)
}

all_years_data <- map_dfr(census_files, read_and_clean) %>%
  filter(natal_group %in% c("R", "V"))

# Group-level monthly summary
group_summary <- all_years_data %>%
  group_by(year_month, natal_group) %>%
  summarise(
    natal_group_size = n(),
    prop_female = mean(sex == "f", na.rm = TRUE),
    .groups = "drop"
  )

# Load remaining datasets
remain_status <- read_csv("RemainStatus_cleaned_new2.csv")     
monthly_ssb <- read_csv("monthly_adjusted_SSB_NEW.csv")           
monthly_dsb <- read_csv("monthly_adjusted_DSB_NEW.csv")            
monthly_connectivity <- read_csv("monthly_degree_scores_NEW.csv")  
monthly_ds <- read_csv("monthly_david_score_NEW.csv")              

# Reshape remain_status data (wide to long)
remain_long <- remain_status %>%
  pivot_longer(
    cols = -ID,
    names_to = "month_raw",
    values_to = "status_code"
  )

remain_clean <- remain_long %>%
  mutate(
    # Extract month abbreviations or full month names robustly
    month = str_extract(month_raw, "(jan|feb|mar|apr|may|jun|jul|aug|sep|oct|nov|dec)"),
    month = if_else(is.na(month),
                    str_extract(month_raw, "(january|february|march|april|may|june|july|august|september|october|november|december)"),
                    month),
    month = tolower(month),
    month = str_sub(month, 1, 3),
    
    year = str_extract(month_raw, "20\\d{2}"),
    year_month = paste(year, str_pad(match(month, tolower(month.abb)), 2, pad = "0"), sep = "-"),
    
    remain_status = case_when(
      status_code == 1 ~ "remain",
      status_code == 0 ~ "leave",
      TRUE ~ NA_character_
    )
  ) %>%
  select(ID, year_month, remain_status)

print(remain_clean)

# Rename columns for consistency
monthly_ds <- monthly_ds %>%
  rename(year_month = Month)

monthly_dsb <- monthly_dsb %>%
  rename(year_month = Month)

monthly_ssb <- monthly_ssb %>%
  rename(year_month = Month)

monthly_connectivity <- monthly_connectivity %>%
  rename(year_month = Month)

# Select individual_data with fixed year_month
individual_data <- all_years_data %>%
  select(ID = id, year_month, natal_group, age)

# Merging 
# Start with individual_data
merged_data <- individual_data %>%
  # Join group-level summaries (natal_group_size and prop_female)
  left_join(group_summary, by = c("year_month", "natal_group")) %>%
  
  # Join individual-level datasets by ID and year_month
  left_join(remain_clean, by = c("ID", "year_month")) %>%
  left_join(monthly_ssb, by = c("ID", "year_month")) %>%
  left_join(monthly_dsb, by = c("ID", "year_month")) %>%
  left_join(monthly_connectivity, by = c("ID", "year_month")) %>%
  left_join(monthly_ds, by = c("ID", "year_month")) 

merged_data <- merged_data %>%
  select(-Total_Count.x) %>%      # drop Total_Count.x
  rename(scan_count = Total_Count.y)  # rename Total_Count.y to scan_count

write_csv(merged_data, "everything_model_data_NEW.csv")

# Removing NAs to see how many complete rows of data there are 
merged_data_complete <- merged_data %>%
  drop_na()

# Count unique IDs
num_unique_ids <- merged_data_complete %>%
  distinct(ID) %>%
  nrow()

print(num_unique_ids)
# 164 unique IDs out of 605 observations
# aiming to have at least 100 so this should be fine 

write_csv(merged_data_complete, "everything_model_data_NAs_removed_NEW.csv")








library(brms)
library(dplyr)

# Load data
males <- read.csv("everything_model_data_NAs_removed_NEW.csv")

# Data pre-processing
males <- males %>%
  # Filter based on age and scan count
  filter(age >= 4, age <= 29, scan_count >= 10) %>%
  
  # Make remain_status a factor
  mutate(remain_status = factor(remain_status, levels = c("leave", "remain"))) %>%
  
  # Sort by ID and age to ensure proper timeline ordering
  arrange(ID, age) %>%
  
  # Group by individual to track first leave
  group_by(ID) %>%
  mutate(
    leave_cumsum = cumsum(remain_status == "leave"),
    has_left = any(remain_status == "leave")
  ) %>%
  # Keep all observations before and including first "leave"
  filter(leave_cumsum < 2) %>%
  ungroup()

# brm with spline for age
brm_model_s <- brm(
  remain_status ~ (adjusted_SSB) + (adjusted_DSB) + (adjusted_degree) + 
    s(age) + (DavidScore) +
    (1 | ID) + (1 | natal_group),
  data = males,
  family = bernoulli(link = "logit"),
  chains = 4,
  cores = 4,
  iter = 6000,
  warmup = 1000,
  control = list(adapt_delta = 0.99, max_treedepth = 15),
  seed = 123
)

# View model summary
summary(brm_model_s)


n_distinct(males$ID)
#107 unique males

plot(brm_model_s)

conditional_smooths(brm_model_s)

# Residuals 
# Extract fitted values (posterior mean predicted probabilities)
fitted_probs <- fitted(brm_model_s, summary = TRUE)[, "Estimate"]

# Observed outcomes (converted to 0/1 if needed)
y_obs <- ifelse(males$remain_status == "remain", 1, 0)

# Calculate Pearson residuals
pearson_residuals <- (y_obs - fitted_probs) / sqrt(fitted_probs * (1 - fitted_probs))

# Plot residuals vs fitted probabilities
plot(fitted_probs, pearson_residuals,
     xlab = "Fitted probabilities",
     ylab = "Pearson residuals",
     main = "Residuals vs Fitted values")
abline(h = 0, col = "red", lty = 2)

# Trace plots 
library(bayesplot)

# Extract the Stan fit object directly from the brms model
stanfit <- brm_model_s$fit

# List all parameter names to verify
all_params <- dimnames(rstan::extract(stanfit, permuted = FALSE))$parameters
print(all_params)

# Specify the parameters corresponding to your explanatory variables
params_to_plot <- c("bs_sage_1", "b_adjusted_SSB", "b_adjusted_DSB", "b_adjusted_degree", "b_DavidScore")

# Generate trace plots for the specified parameters
mcmc_trace(stanfit, pars = params_to_plot)




# Plots
library(brms)
library(ggplot2)
library(patchwork)
library(dplyr)

# Custom theme
theme_nature <- function() {
  theme_classic() +
    theme(
      text = element_text(size = 9, family = "Arial"),
      axis.title = element_text(size = 10, face = "bold"),
      axis.text = element_text(size = 9, color = "black"),
      plot.title = element_text(size = 11, face = "bold"),
      panel.grid = element_blank(),
      axis.line = element_line(color = "black", linewidth = 0.5),
      axis.ticks = element_line(color = "black", linewidth = 0.5),
      axis.ticks.length = unit(2, "pt"),
      plot.margin = margin(5, 5, 5, 5, "pt"),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA)
    )
}

# Labels for x-axis
x_labels <- c(
  adjusted_SSB = "Scan-adjusted SSB",
  adjusted_DSB = "Scan-adjusted DSB",
  adjusted_degree = "Scan-adjusted connectivity score",
  age = "Age (years)",
  DavidScore = "David's score"
)

# Function to create fitted plots on log-odds scale
create_fitted_plot <- function(model, var_name, x_label, data) {
  # Create sequence of values for the predictor
  var_range <- range(data[[var_name]], na.rm = TRUE)
  new_data <- data.frame(
    x = seq(var_range[1], var_range[2], length.out = 100)
  )
  names(new_data) <- var_name
  
  # Set other predictors to their means/modes
  other_vars <- setdiff(names(data), var_name)
  for(var in other_vars) {
    if(is.numeric(data[[var]])) {
      new_data[[var]] <- mean(data[[var]], na.rm = TRUE)
    } else {
      new_data[[var]] <- names(sort(table(data[[var]]), decreasing = TRUE))[1]
    }
  }
  
  # Get fitted values on log-odds scale
  fitted_vals <- fitted(model, newdata = new_data, scale = "linear", probs = c(0.025, 0.975))
  
  plot_data <- data.frame(
    x = new_data[[var_name]],
    estimate = fitted_vals[, "Estimate"],
    lower = fitted_vals[, "Q2.5"],
    upper = fitted_vals[, "Q97.5"]
  )
  
  # Constrain confidence intervals to y-axis limits
  plot_data$lower <- pmax(plot_data$lower, 0)  # Don't go below 0
  plot_data$upper <- pmin(plot_data$upper, 20) # Don't go above 20
  
  ggplot(plot_data, aes(x = x, y = estimate)) +
    geom_ribbon(aes(ymin = lower, ymax = upper), 
                fill = "grey70", alpha = 0.4) +
    geom_line(linewidth = 0.8, color = "black") +
    labs(x = x_label, y = "Log-odds of remaining") +
    ylim(0, 20) +
    theme_nature()
}

# Create individual plots using the fitted() method
age_plot_fitted <- create_fitted_plot(brm_model_s, "age", x_labels["age"], males)
ssb_plot_fitted <- create_fitted_plot(brm_model_s, "adjusted_SSB", x_labels["adjusted_SSB"], males)
dsb_plot_fitted <- create_fitted_plot(brm_model_s, "adjusted_DSB", x_labels["adjusted_DSB"], males)
degree_plot_fitted <- create_fitted_plot(brm_model_s, "adjusted_degree", x_labels["adjusted_degree"], males)
david_plot_fitted <- create_fitted_plot(brm_model_s, "DavidScore", x_labels["DavidScore"], males)

# Combine all plots
final_plot_method2 <- wrap_plots(
  list(david_plot_fitted, degree_plot_fitted, ssb_plot_fitted, dsb_plot_fitted, age_plot_fitted), 
  ncol = 2
) +
  plot_annotation(tag_levels = "a") & 
  theme(plot.tag = element_text(face = "bold", size = 11))

# Print the combined plot
print(final_plot_method2)






# brm with splines for all variables 
brm_model_all <- brm(
  remain_status ~ s(adjusted_SSB) + s(adjusted_DSB) + s(adjusted_degree) + 
    s(age) + s(DavidScore) +
    (1 | ID) + (1 | natal_group),
  data = males,
  family = bernoulli(link = "logit"),
  chains = 4,
  cores = 4,
  iter = 6000,
  warmup = 1000,
  control = list(adapt_delta = 0.99, max_treedepth = 15),
  seed = 123
)

# View model summary
summary(brm_model_all)



# Using loo to test which model is better 

library(brms)
library(loo)

# 1. Extract LOO objects
loo_all_splines <- loo(brm_model_all)
loo_age_only    <- loo(brm_model_s)

# 2. Compare models
loo_compare(loo_all_splines, loo_age_only)
# using spline only on age has slightly better predictive performance but not significant
# so either model is fine 





