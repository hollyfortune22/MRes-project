# Load data
males <- read.csv("Male_Master_Sheet_2025_new.csv")
remain <- read.csv("RemainStatus_cleaned_new2.csv")

# Load libraries
library(dplyr)
library(brms)

# Merge TotalMonthsRemaining and MonthsDataAvailable from remain into males
males <- merge(males, remain[, c("ID", "TotalMonthsRemaining", "MonthsDataAvailable")],
               by = "ID",
               all.x = TRUE)

# How many males have data on TotalMonthsRemaining?
sum(!is.na(males$TotalMonthsRemaining))  # Expect: 466

# Males who have never left are assigned to 'remain', and males who have are 'leave' 
males <- males %>%
  mutate(RemainStatus = ifelse(TotalMonthsRemaining == MonthsDataAvailable, "remain", "leave"))

# Counting how many leave and how many remain 
males %>% 
  count(RemainStatus)
#333 males leave and 133 remain and 26 NA

# Create Age
males$Age <- 2025 - males$BirthSeason

# Filter for individuals with total_scan_count >= 10 and Age >= 4 and less than or equal to 29
males_filtered <- males[males$total_scan_count >= 10 & males$Age >= 4 & males$Age <= 29, ]

# Remove NAs in important columns
males_clean <- na.omit(males_filtered[, c("adjusted_DSB", "adjusted_SSB", "DS", "RemainStatus")])

#counting how many leave and how many remain 
males_clean %>% 
  count(RemainStatus)
#185 males leave and 38 remain

# Create log-transformed variables
males_clean$LogSSB <- log(males_clean$adjusted_SSB + 1)
males_clean$LogDSB <- log(males_clean$adjusted_DSB + 1)

# Define the two Bayesian GLMs
bf_SSB <- bf(LogSSB ~ RemainStatus)
bf_DSB <- bf(LogDSB ~ RemainStatus + DS)

# Fit joint model
model_joint <- brm(bf_SSB + bf_DSB + set_rescor(FALSE),
                   data = males_clean,
                   family = gaussian())

# View results
summary(model_joint)





# Dot plot
# Load required libraries
library(ggeffects)
library(ggplot2)
library(patchwork)
library(grid)
library(dplyr)

# Generate model predictions
pred_ssb <- ggpredict(model_joint, terms = "RemainStatus", resp = "LogSSB")
pred_dsb <- ggpredict(model_joint, terms = "RemainStatus", resp = "LogDSB")

# Custom theme
theme_nature <- function() {
  theme_classic() +
    theme(
      text = element_text(size = 11, family = "Arial"),
      axis.title = element_text(size = 12, face = "bold"),
      axis.text = element_text(size = 11, color = "black"),
      plot.title = element_text(size = 13, face = "bold"),
      panel.grid = element_blank(),
      axis.line = element_line(color = "black", linewidth = 0.5),
      axis.ticks = element_line(color = "black", linewidth = 0.5),
      axis.ticks.length = unit(2, "pt"),
      plot.margin = margin(5, 5, 5, 5, "pt"),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA)
    )
}

# Color palette
nature_colors <- c("leave" = "black", "remain" = "black")

# Calculate sample sizes for x-axis labels
sample_sizes <- males_clean %>%
  group_by(RemainStatus) %>%
  summarise(N = n()) %>%
  arrange(factor(RemainStatus, levels = c("leave", "remain")))

# Named vector for x-axis with N shown
x_labels_with_n <- setNames(
  paste0(sample_sizes$RemainStatus, "\nN=", sample_sizes$N),
  sample_sizes$RemainStatus
)

# Dotplot for SSB
p1 <- ggplot(pred_ssb, aes(x = x, y = predicted, color = x)) +
  geom_point(size = 4, shape = 18) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.1, size = 1) +
  scale_color_manual(values = nature_colors) +
  scale_x_discrete(labels = x_labels_with_n) +
  labs(x = "Remain Status", y = "Scan-adjusted SSB", title = "a") +
  theme_nature() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(margin = margin(t = 5))
  )

# Dotplot for DSB
p2 <- ggplot(pred_dsb, aes(x = x, y = predicted, color = x)) +
  geom_point(size = 4, shape = 18) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.1, size = 1) +
  scale_color_manual(values = nature_colors) +
  scale_x_discrete(labels = x_labels_with_n) +
  labs(x = "Remain Status", y = "Scan-adjusted DSB", title = "b") +
  theme_nature() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(margin = margin(t = 5))
  )

# Combine plots side by side
combined_plot <- p1 | p2

# Display combined plot
print(combined_plot)





# Trace plots
library(bayesplot)
library(ggplot2)

posterior_array <- as.array(model_joint)

# Create the trace plot
p <- mcmc_trace(posterior_array, facet_args = list(ncol = 3))

# Adjust font size 
p + theme(
  axis.text = element_text(size = 8),        
  axis.title = element_text(size = 10),     
  strip.text = element_text(size = 8),       
  plot.title = element_text(size = 12)      
)



# Checking residuals 
# Load libraries
library(ggplot2)
library(patchwork)
library(brms)
library(loo)

# Posterior predictive checks
p1 <- pp_check(model_joint, resp = "LogSSB") +
  labs(title = NULL) +
  theme_minimal()

p2 <- pp_check(model_joint, resp = "LogDSB") +
  labs(title = NULL) +
  theme_minimal()

# Extract residuals
resid_ssb <- residuals(model_joint, resp = "LogSSB")[, "Estimate"]
resid_dsb <- residuals(model_joint, resp = "LogDSB")[, "Estimate"]

# Q-Q plots
p3 <- ggplot(data.frame(residuals = resid_ssb), aes(sample = residuals)) +
  stat_qq() +
  stat_qq_line(color = "red") +
  labs(title = NULL, x = "Theoretical Quantiles", y = "Sample Quantiles") +
  theme_minimal()

p4 <- ggplot(data.frame(residuals = resid_dsb), aes(sample = residuals)) +
  stat_qq() +
  stat_qq_line(color = "red") +
  labs(title = NULL, x = "Theoretical Quantiles", y = "Sample Quantiles") +
  theme_minimal()

# Boxplots for homoscedasticity
p5 <- ggplot(males_clean, aes(x = RemainStatus, y = resid_ssb)) +
  geom_boxplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(title = NULL, x = "RemainStatus", y = "Residuals (LogSSB)") +
  theme_minimal()

p6 <- ggplot(males_clean, aes(x = RemainStatus, y = resid_dsb)) +
  geom_boxplot() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(title = NULL, x = "RemainStatus", y = "Residuals (LogDSB)") +
  theme_minimal()

# Combine the 6 plots into 3 rows, 2 columns
combined_plots <- (
  (p1 | p2) /
    (p3 | p4) /
    (p5 | p6)
) + plot_annotation(tag_levels = "a")

# Show combined 6-panel plot
print(combined_plots)

# Show 7th plot separately: LOO diagnostics
loo_result <- loo(model_joint)
plot(loo_result) 
