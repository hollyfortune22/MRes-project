library(dplyr)
library(lubridate)
library(coxme)
library(survival)

males <- read.csv("everything_model_data_NAs_removed_NEW.csv")
males <- males %>%
  filter(age >= 4, age <= 29, scan_count >= 10)

# Convert year_month to Date format
males <- males %>%
  mutate(
    year_month = ymd(paste0(year_month, "-01"))
  )

# Recode 'remain_status' to binary survival outcome
males <- males %>%
  mutate(
    Status = ifelse(remain_status == "leave", 1, 0)
  )

# Create proper 'time' variable: months since first observation for each ID
males <- males %>%
  group_by(ID) %>%
  arrange(year_month) %>%
  mutate(
    first_obs = min(year_month),
    time = as.numeric(difftime(year_month, first_obs, units = "days")) / 30.44  
  ) %>%
  select(-first_obs) %>%  
  ungroup()

# Ensure that each individual has only one event
males <- males %>%
  group_by(ID) %>%
  arrange(time) %>%
  mutate(
    cumulative_event = cumsum(Status)
  ) %>%
  filter(cumulative_event <= 1) %>%
  select(-cumulative_event) %>%
  ungroup()

# Filter out infinite values
males <- males %>%
  filter(!is.infinite(adjusted_SSB),
         !is.infinite(adjusted_DSB), 
         !is.infinite(adjusted_degree),
         !is.infinite(age),
         !is.infinite(natal_group_size),
         !is.infinite(prop_female),
         !is.infinite(DavidScore),
         !is.infinite(time),
         !is.infinite(Status))

# Check time variable looks correct
summary(males$time)
head(males[c("ID", "year_month", "time", "Status")])

cox_model <- coxme(
  Surv(time, Status) ~ adjusted_SSB + adjusted_DSB + adjusted_degree +
    age + natal_group_size + prop_female + DavidScore +
    (1 | ID) + (1 | natal_group),
  data = males
)
summary(cox_model)



# Checking proportional hazards assumption
library(survival)

# Fit Cox PH model 
cox_model_ph <- coxph(Surv(time, Status) ~ adjusted_SSB + adjusted_DSB + adjusted_degree +
                        age + natal_group_size + prop_female + DavidScore,
                      data = males)

# Test proportional hazards assumption
ph_test <- cox.zph(cox_model_ph)

# Print test results
print(ph_test)
#age, group size, prop female and DS violate the assumption that the hazard is constant over time



# So will try to fit a Cox proportional hazards model with time-interaction terms for covariates that violate the PH assumption

# Load required libraries
library(dplyr)
library(lubridate)
library(survival)

# Read and filter the data
males <- read.csv("everything_model_data_NAs_removed_NEW.csv")

males <- males %>%
  filter(age >= 4, age <= 29, scan_count >= 10)

# Convert 'year_month' to Date
males <- males %>%
  mutate(year_month = ymd(paste0(year_month, "-01")))

# Recode 'remain_status' to binary survival outcome (1 = event occurred = left)
males <- males %>%
  mutate(Status = ifelse(remain_status == "leave", 1, 0))

# Create 'time' variable: months since first observation for each ID
males <- males %>%
  group_by(ID) %>%
  arrange(year_month) %>%
  mutate(
    first_obs = min(year_month),
    time = as.numeric(difftime(year_month, first_obs, units = "days")) / 30.44  
  ) %>%
  ungroup() %>%
  select(-first_obs)

# Ensure each ID has at most one event
males <- males %>%
  group_by(ID) %>%
  arrange(time) %>%
  mutate(
    cumulative_event = cumsum(Status)
  ) %>%
  filter(cumulative_event <= 1) %>%
  select(-cumulative_event) %>%
  ungroup()

# Remove infinite or missing values in relevant columns
males <- males %>%
  filter(
    !is.infinite(adjusted_SSB),
    !is.infinite(adjusted_DSB),
    !is.infinite(adjusted_degree),
    !is.infinite(age),
    !is.infinite(natal_group_size),
    !is.infinite(prop_female),
    !is.infinite(DavidScore),
    !is.infinite(time),
    !is.na(adjusted_SSB),
    !is.na(adjusted_DSB),
    !is.na(adjusted_degree),
    !is.na(age),
    !is.na(natal_group_size),
    !is.na(prop_female),
    !is.na(DavidScore),
    !is.na(time),
    !is.na(Status)
  )

# Create log(time) variable for time interaction terms
males <- males %>%
  mutate(log_time = log(time + 0.01))  # small constant to avoid log(0)

# Fit the Cox model with time-interaction terms for non-PH covariates
cox_model_time_adjusted <- coxph(
  Surv(time, Status) ~ 
    adjusted_SSB +
    adjusted_DSB +
    adjusted_degree +
    age + age:log_time +
    DavidScore + DavidScore:log_time +
    natal_group_size + natal_group_size:log_time +
    prop_female + prop_female:log_time,
  data = males
)

# View model summary
summary(cox_model_time_adjusted)

# Re-check proportional hazards assumptions
ph_test_adjusted <- cox.zph(cox_model_time_adjusted)
print(ph_test_adjusted)



# prop_female has extreme coefficients so will investigate

# Checking for collinearity 
# Select relevant numeric variables
numeric_vars <- males[, c("adjusted_SSB", "adjusted_DSB", "adjusted_degree",
                          "age", "DavidScore", "natal_group_size", "prop_female")]

# Correlation matrix
cor_matrix <- cor(numeric_vars, use = "complete.obs")
print(round(cor_matrix, 2))
#no collinearity 





# Running the model with prop_female included but x100 (as percentage)
# Load required libraries
library(dplyr)
library(lubridate)
library(survival)

# Read and filter the data
males <- read.csv("everything_model_data_NAs_removed_NEW.csv")

males <- males %>%
  filter(age >= 4, age <= 29, scan_count >= 10)

# Convert 'year_month' to Date
males <- males %>%
  mutate(year_month = ymd(paste0(year_month, "-01")))

# Recode 'remain_status' to binary survival outcome (1 = event occurred = left)
males <- males %>%
  mutate(Status = ifelse(remain_status == "leave", 1, 0))

# Create 'time' variable: months since first observation for each ID
males <- males %>%
  group_by(ID) %>%
  arrange(year_month) %>%
  mutate(
    first_obs = min(year_month),
    time = as.numeric(difftime(year_month, first_obs, units = "days")) / 30.44  # months
  ) %>%
  ungroup() %>%
  select(-first_obs)

# Ensure each ID has at most one event
males <- males %>%
  group_by(ID) %>%
  arrange(time) %>%
  mutate(
    cumulative_event = cumsum(Status)
  ) %>%
  filter(cumulative_event <= 1) %>%
  select(-cumulative_event) %>%
  ungroup()

# Remove infinite or missing values in relevant columns
males <- males %>%
  filter(
    !is.infinite(adjusted_SSB),
    !is.infinite(adjusted_DSB),
    !is.infinite(adjusted_degree),
    !is.infinite(age),
    !is.infinite(natal_group_size),
    !is.infinite(prop_female),
    !is.infinite(DavidScore),
    !is.infinite(time),
    !is.na(adjusted_SSB),
    !is.na(adjusted_DSB),
    !is.na(adjusted_degree),
    !is.na(age),
    !is.na(natal_group_size),
    !is.na(prop_female),
    !is.na(DavidScore),
    !is.na(time),
    !is.na(Status)
  )

# Create log(time) variable for time interaction terms
males <- males %>%
  mutate(log_time = log(time + 0.01))  # small constant to avoid log(0)

males <- males %>%
  mutate(prop_female = prop_female * 100) #turned into a percentage - but this makes the hazard ratio really small! So need to put it back when I plot it 

# Fit the Cox model with time-interaction terms for non-PH covariates
cox_model_time_adjusted <- coxph(
  Surv(time, Status) ~ 
    adjusted_SSB +
    adjusted_DSB +
    adjusted_degree +
    age + age:log_time +
    DavidScore + DavidScore:log_time +
    natal_group_size + natal_group_size:log_time +
    prop_female + prop_female:log_time,
  data = males
)

# View model summary
summary(cox_model_time_adjusted)

# ph test
ph_test_adjusted <- cox.zph(cox_model_time_adjusted)
print(ph_test_adjusted)


# Back-transforming the hazard ratio and coefficient 
# Extract coefficient and CI from the fitted model
coef_scaled <- coef(cox_model_time_adjusted)["prop_female"]
ci_scaled   <- confint(cox_model_time_adjusted)["prop_female", ]

# Back-transform from "per 1 percentage point" to "per 1.0 proportion" (original scale)
coef_original <- coef_scaled / 100
ci_original   <- ci_scaled / 100

# Hazard ratio & CI in the original scale
HR_original  <- exp(coef_original)
CI_original  <- exp(ci_original)

HR_original
CI_original


# Same for time interaction with prop female
coef_scaled2 <- coef(cox_model_time_adjusted)["log_time:prop_female"]
ci_scaled2   <- confint(cox_model_time_adjusted)["log_time:prop_female", ]

# Divide by 100 to undo the ×100 scaling in the data
coef_original2 <- coef_scaled2 / 100
ci_original2   <- ci_scaled2 / 100

# Hazard ratio & CI in the original scale
HR_original2 <- exp(coef_original2)
CI_original2 <- exp(ci_original2)

HR_original2
CI_original2



# Building forest plot
library(broom)
library(ggplot2)

# Get HRs from model
results <- tidy(cox_model_time_adjusted, exponentiate = TRUE, conf.int = TRUE)

# Filter to keep only main effects (no ":" in term)
main_effects <- results[!grepl(":", results$term), ]

# Back-transform prop_female terms to original proportion scale 
scale_factor <- 100
if ("prop_female" %in% main_effects$term) {
  idx <- main_effects$term == "prop_female"
  main_effects[idx, c("estimate", "conf.low", "conf.high")] <-
    exp(log(main_effects[idx, c("estimate", "conf.low", "conf.high")]) / scale_factor)
}

# Named vector for nicer labels
label_map <- c(
  "prop_female" = "Natal group sex ratio",
  "natal_group_size" = "Natal group size",
  "DavidScore" = "David's score",
  "age" = "Age",
  "adjusted_SSB" = "Scan-adjusted SSB",
  "adjusted_DSB" = "Scan-adjusted DSB",
  "adjusted_degree" = "Scan-adjusted connectivity score"
)

# Replace terms with nicer labels (if term not in map, keep original)
main_effects$term_label <- label_map[main_effects$term]
main_effects$term_label[is.na(main_effects$term_label)] <- main_effects$term[is.na(main_effects$term_label)]

# Add significance column: "*" if CI does NOT include 1
main_effects$signif <- ifelse(main_effects$conf.low > 1 | main_effects$conf.high < 1, "*", "")

# Plot
ggplot(main_effects, aes(x = reorder(term_label, estimate), y = estimate, ymin = conf.low, ymax = conf.high)) +
  geom_pointrange(color = "black", size = 1, fatten = 4, shape = 18) +  # diamond points
  geom_hline(yintercept = 1, linetype = "dashed", color = "red") +
  geom_text(aes(label = signif), hjust = -0.3, vjust = 0.5, size = 8, color = "skyblue", fontface = "bold") +
  coord_flip(clip = "off") +  # allow text outside plot area
  labs(
    x = NULL,
    y = "Hazard Ratio (95% CI)"
  ) +
  theme_classic(base_size = 16) +
  theme(
    text = element_text(family = "Arial", color = "black"),
    axis.text.y = element_text(face = "bold", color = "black"),
    axis.title.y = element_text(size = 12, color = "black"),
    axis.title.x = element_text(size = 12, color = "black"),
    plot.title = element_blank()
  )



