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

#create percentage time remaining column
males <- males %>%
  mutate(percentage_time_remaining = (TotalMonthsRemaining / MonthsDataAvailable) * 100)

# Create Age
males$Age <- 2025 - males$BirthSeason

# Filter for individuals with total_scan_count >= 10 and Age >= 4 and less than or equal to 29
males_filtered <- males[males$total_scan_count >= 10 & males$Age >= 4 & males$Age <= 29, ]

# Remove NAs in important columns
males_clean <- na.omit(males_filtered[, c("adjusted_DSB", "adjusted_SSB", "DS", "percentage_time_remaining")])

# Create log-transformed variables
males_clean$LogSSB <- log(males_clean$adjusted_SSB + 1)
males_clean$LogDSB <- log(males_clean$adjusted_DSB + 1)

# Define the two Bayesian GLMs
bf_SSB <- bf(LogSSB ~ percentage_time_remaining)
bf_DSB <- bf(LogDSB ~ percentage_time_remaining + DS)

# Fit joint model
model_joint <- brm(bf_SSB + bf_DSB + set_rescor(FALSE),
                   data = males_clean,
                   family = gaussian())

# View results
summary(model_joint)

# Extract fixed effects with full precision
fixef(model_joint, digits = 5)

# All model parameters with 5 decimal places
posterior_summary(model_joint, digits = 5, prob = 0.95)

# Extract posterior samples for residual SDs
post_sds <- posterior_samples(model_joint, pars = c("sigma_LogSSB", "sigma_LogDSB"))

# Summarize with mean, sd, 2.5% and 97.5% quantiles
summary_sds <- post_sds %>%
  summarise(
    Estimate_sigma_LogSSB = mean(sigma_LogSSB),
    Est.Error_sigma_LogSSB = sd(sigma_LogSSB),
    Q2.5_sigma_LogSSB = quantile(sigma_LogSSB, 0.025),
    Q97.5_sigma_LogSSB = quantile(sigma_LogSSB, 0.975),
    Estimate_sigma_LogDSB = mean(sigma_LogDSB),
    Est.Error_sigma_LogDSB = sd(sigma_LogDSB),
    Q2.5_sigma_LogDSB = quantile(sigma_LogDSB, 0.025),
    Q97.5_sigma_LogDSB = quantile(sigma_LogDSB, 0.975)
  )

print(summary_sds)





# Plots
# Load libraries
library(ggplot2)
library(ggeffects)
library(patchwork)

# Define theme
theme_nature <- function() {
  theme_classic() +
    theme(
      text = element_text(size = 12, family = "Arial"),
      axis.title = element_text(size = 13, face = "bold"),
      axis.text = element_text(size = 12, color = "black"),
      plot.title = element_text(size = 14, face = "bold"),
      panel.grid = element_blank(),
      axis.line = element_line(color = "black", linewidth = 0.5),
      axis.ticks = element_line(color = "black", linewidth = 0.5),
      axis.ticks.length = unit(2, "pt"),
      plot.margin = margin(5, 5, 5, 5, "pt"),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA)
    )
}

# Get predicted marginal means
pred_ssb <- ggpredict(model_joint, terms = "percentage_time_remaining", resp = "LogSSB")
pred_dsb <- ggpredict(model_joint, terms = "percentage_time_remaining", resp = "LogDSB")

# Panel a: LogSSB
p1 <- ggplot(pred_ssb, aes(x = x, y = predicted)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "gray80", alpha = 0.5) +
  geom_line(color = "black", linewidth = 0.8) +
  geom_point(data = males_clean, 
             aes(x = percentage_time_remaining, y = LogSSB), 
             color = "gray30", alpha = 0.5, size = 1.4) +
  labs(x = "Time Remaining In Natal Group (%)",
       y = "Scan-adjusted SSB",
       title = "a") +
  theme_nature()

# Panel b: LogDSB 
p2 <- ggplot(pred_dsb, aes(x = x, y = predicted)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "gray80", alpha = 0.5) +
  geom_line(color = "black", linewidth = 0.8) +
  geom_point(data = males_clean, 
             aes(x = percentage_time_remaining, y = LogDSB), 
             color = "gray30", alpha = 0.5, size = 1.4) +
  labs(x = "Time Remaining In Natal Group (%)",
       y = "Scan-adjusted DSB",
       title = "b") +
  theme_nature()

# Combine plots side-by-side
combined_plot <- p1 | p2

# Display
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
  strip.text = element_text(size = 7),      
  plot.title = element_text(size = 12)       
)





# Residual plots
# Load libraries
library(ggplot2)
library(patchwork)
library(brms)
library(loo)

# Posterior Predictive Checks
p1 <- pp_check(model_joint, resp = "LogSSB") +
  labs(title = NULL) +
  theme_minimal()

p2 <- pp_check(model_joint, resp = "LogDSB") +
  labs(title = NULL) +
  theme_minimal()

# Extract residuals
resid_ssb <- residuals(model_joint, resp = "LogSSB")[, "Estimate"]
resid_dsb <- residuals(model_joint, resp = "LogDSB")[, "Estimate"]

# Q-Q Plots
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

# Residuals vs. Percentage Time Remaining
p5 <- ggplot(data.frame(x = males_clean$percentage_time_remaining, y = resid_ssb), aes(x = x, y = y)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "loess", se = FALSE, color = "blue", lwd = 1.2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(title = NULL, x = "Percentage Time Remaining", y = "Residuals (LogSSB)") +
  theme_minimal()

p6 <- ggplot(data.frame(x = males_clean$percentage_time_remaining, y = resid_dsb), aes(x = x, y = y)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "loess", se = FALSE, color = "blue", lwd = 1.2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(title = NULL, x = "Percentage Time Remaining", y = "Residuals (LogDSB)") +
  theme_minimal()

# Combine the 6 ggplot2 plots
combined_plots <- (
  (p1 | p2) /
    (p3 | p4) /
    (p5 | p6)
) + plot_annotation(tag_levels = "a")

# Display 6 combined plots
print(combined_plots)

# 7th Plot: Outlier Diagnostics (Pareto k)
loo_result <- loo(model_joint)
plot(loo_result)  # This is not a ggplot, so show it separately 




