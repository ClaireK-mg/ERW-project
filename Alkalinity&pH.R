###data analysis with alkalinity#------------------------

alkalinity_dataset <- read_excel("Desktop/ERW+CIC/ERW project/ERW_dataset.xlsx", 
                                   +     sheet = "alkalinity")
View(alkalinity_dataset)  

str(alkalinity_dataset)

 
library(ggplot2)
library(dplyr)

# Clean and prepare the data
alkalinity_clean <- alkalinity_dataset %>%
  # Convert TA from character to numeric
  mutate(
    TA_numeric = as.numeric(TA),
    # Convert date to proper format
    date_proper = as.Date(date_of_collection, format = "%d_%m_%Y"),
    # Make sure Water_type and ERW_trt are proper factors/numeric
    Water_type = as.factor(Water_type),
    ERW_trt = as.numeric(ERW_trt)
  ) %>%
  # Remove any rows with missing TA values
  filter(!is.na(TA_numeric))


library(ggplot2)
library(dplyr)

# Calculate summary statistics AVERAGED across water types
alkalinity_summary_pooled <- alkalinity_clean %>%
  group_by(date_proper, ERW_trt) %>%  
  summarise(
    mean_TA = mean(TA_numeric, na.rm = TRUE),
    se_TA = sd(TA_numeric, na.rm = TRUE) / sqrt(n()),
    n_obs = n(),
    .groups = 'drop'
  )

# Create the professional plot
p1<- ggplot(alkalinity_summary_pooled, aes(x = date_proper, y = mean_TA, 
                                      color = factor(ERW_trt))) +
  # Add error bars
  geom_errorbar(aes(ymin = mean_TA - se_TA, ymax = mean_TA + se_TA), 
                width = 0.3, alpha = 0.7, size = 0.8) +
  
  # Add smooth trend lines
  geom_smooth(method = "loess", span = 0.7, se = FALSE, size = 1.2) +
  
  
  # Add points
  geom_point(size = 3, alpha = 0.8) +
  
  scale_color_manual(values = c("0" = "black",           # Control
                                "5" = "grey60",          # Low ERW
                                "10" = "grey40",         # Low-medium ERW  
                                "20" = "skyblue",        # Medium ERW (blue)
                                "50" = "#2166ac",        # High ERW (darker blue)
                                "100" = "#d73027"),      # Highest ERW (red)
                     name = "ERW (t/ha)") +
  scale_x_date(date_labels = "%b %d", date_breaks = "3 days") +
  scale_y_continuous(breaks = seq(1, 3.5, 0.5)) +
  
  # Labels
  labs(x = "Date of Collection") + 
  labs(y = expression("Total Alkalinity (mEq L"^"-1"*")"),
  title = "Total alkalinity changes over time") +
  
  # Clean theme
  theme_classic() +
  theme(
    panel.grid.major.y = element_line(color = "grey85", size = 0.3),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 11),
    axis.text.y = element_text(size = 11),
    axis.title = element_text(size = 12),
    plot.title = element_text(size = 13, hjust = 0.5),
    legend.title = element_text(size = 11),
    legend.text = element_text(size = 10),
    legend.position = "right"
  )


p1


  
  
---------------------##pH plot#-------------------------

library(ggplot2)
library(dplyr)

# Clean and prepare the data for pH
alkalinity_clean_pH <- alkalinity_dataset %>%
  # Convert initial_pH from character to numeric
  mutate(
    pH_numeric = as.numeric(initial_pH),
    # Convert date to proper format
    date_proper = as.Date(date_of_collection, format = "%d_%m_%Y"),
    # Make sure Water_type and ERW_trt are proper factors/numeric
    Water_type = as.factor(Water_type),
    ERW_trt = as.numeric(ERW_trt)
  ) %>%
  # Remove any rows with missing pH values
  filter(!is.na(pH_numeric))

# Calculate summary statistics AVERAGED across water types
pH_summary_pooled <- alkalinity_clean_pH %>%
  group_by(date_proper, ERW_trt) %>%  
  summarise(
    mean_pH = mean(pH_numeric, na.rm = TRUE),
    se_pH = sd(pH_numeric, na.rm = TRUE) / sqrt(n()),
    n_obs = n(),
    .groups = 'drop'
  )

# Create the pH plot
p2 <- ggplot(pH_summary_pooled, aes(x = date_proper, y = mean_pH, 
                              color = factor(ERW_trt))) +
  # Add error bars
  geom_errorbar(aes(ymin = mean_pH - se_pH, ymax = mean_pH + se_pH), 
                width = 0.3, alpha = 0.7, size = 0.8) +
  
  # Add smooth trend lines
  geom_smooth(method = "loess", span = 0.7, se = FALSE, size = 1.2) +
  
  # Add points
  geom_point(size = 3, alpha = 0.8) +
  
  scale_color_manual(values = c("0" = "black",           # Control
                                "5" = "grey60",          # Low ERW
                                "10" = "grey40",         # Low-medium ERW  
                                "20" = "skyblue",        # Medium ERW (blue)
                                "50" = "#2166ac",        # High ERW (darker blue)
                                "100" = "#d73027"),      # Highest ERW (red)
                     name = "ERW (t/ha)") +
  scale_x_date(date_labels = "%b %d", date_breaks = "3 days") +
  scale_y_continuous(breaks = seq(6, 10, 0.5), limits = c(6, 10)) +  # Adjusted for pH range
  
  # Labels (removed title as discussed)
  labs(x = "Date of Collection", 
       y = "pH") +
  
  # Clean theme
  theme_classic() +
  theme(
    panel.grid.major.y = element_line(color = "grey85", size = 0.3),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 11),
    axis.text.y = element_text(size = 11),
    axis.title = element_text(size = 12),
    legend.title = element_text(size = 11),
    legend.text = element_text(size = 10),
    legend.position = "right"
  )

library(cowplot)
combined_plot <- plot_grid(p1, p2, 
                           ncol = 1, 
                           align = "v",
                           labels = c("A", "B"), 
                           label_size = 12,
                           rel_heights = c(1, 1))

# === Add shared legend ===
# Extract legend from one of the plots
legend <- get_legend(
  p1 + 
    guides(color = guide_legend(nrow = 1)) +
    theme(legend.position = "bottom",
          legend.title = element_text(size = 11),
          legend.text = element_text(size = 10))
)

# Combine plot with legend
final_plot <- plot_grid(combined_plot, legend, 
                        ncol = 1, 
                        rel_heights = c(1, 0.1))

# Display the final combined plot
print(final_plot)

  
  
  
  
  
  
  