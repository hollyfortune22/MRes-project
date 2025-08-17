# Load data
males <- read.csv("Male_Master_Sheet_2025_new.csv")

# Filter to include only individuals with total_scan_count >= 10
males <- subset(males, total_scan_count >= 10)

# Create categories based on SSB and DSB scores
males$category <- ifelse(males$raw_SSB_score > 0 & males$raw_DSB_score > 0, "Same and different-sex",
                         ifelse(males$raw_SSB_score > 0 & males$raw_DSB_score == 0, "Exclusively same-sex",
                                ifelse(males$raw_SSB_score == 0 & males$raw_DSB_score > 0, "Exclusively different-sex",
                                       "No mounting observed")))

# Calculate counts for each category
category_counts <- table(males$category)

# Display results
print("Counts by category:")
print(category_counts)

# Create a summary table (counts only)
summary_table <- data.frame(
  Category = names(category_counts),
  Count = as.numeric(category_counts)
)

print("\nSummary table:")
print(summary_table)


# making plot
library(ggplot2)
library(ggpattern)

# define theme 
theme_nature <- function() {
  theme_classic() +
    theme(
      text = element_text(size = 14, family = "Arial"),
      axis.title = element_text(size = 16, face = "bold"),
      axis.text = element_text(size = 14, color = "black"),
      plot.title = element_text(size = 17, face = "bold"),
      panel.grid = element_blank(),
      axis.line = element_line(color = "black", linewidth = 0.5),
      axis.ticks = element_line(color = "black", linewidth = 0.5),
      axis.ticks.length = unit(2, "pt"),
      plot.margin = margin(5, 5, 5, 5, "pt"),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA)
    )
}

# define colours
custom_colors <- c(
  "Exclusively same-sex"      = "#FFBF00",   
  "Same and different-sex"    = "#FFBF00",   
  "Exclusively different-sex" = "#0072B2",   
  "No mounting observed"      = "#A9A9A9"    
)

# order
summary_table$Category <- factor(
  summary_table$Category,
  levels = c("Exclusively same-sex", 
             "Same and different-sex", 
             "Exclusively different-sex", 
             "No mounting observed")
)

# Add pattern variable (striped only for "Same and different-sex")
summary_table$pattern <- factor(
  ifelse(summary_table$Category == "Same and different-sex", "stripe", "none"),
  levels = c("stripe", "none")
)

# Create bar plot
ggplot(summary_table, aes(x = Category, y = Count, 
                          fill = Category, pattern = pattern)) +
  geom_bar_pattern(
    stat = "identity",
    width = 0.9,
    pattern_fill   = "#0072B2",   
    pattern_color  = "#FFBF00",   
    pattern_density = 0.5,
    pattern_spacing = 0.05,
    pattern_angle   = 45
  ) +
  scale_fill_manual(values = custom_colors) +
  scale_pattern_manual(values = c("stripe" = "stripe", "none" = "none")) +
  scale_x_discrete(labels = function(x) {
    n_labels <- summary_table$Count[match(x, summary_table$Category)]
    paste0(x, "\nN = ", n_labels)
  }) +
  labs(
    x = "Mounting Behaviour",
    y = "Total Males"
  ) +
  theme_nature() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1) 
  )