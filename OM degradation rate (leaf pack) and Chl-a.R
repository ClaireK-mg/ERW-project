setwd("~/Desktop/ERW+CIC/ERW project")
library(readxl)

View(ERW_dataset2)  
M1 <- lm(OM_degradation_rate ~ ERW_trt + Water_type + ERW_trt:Water_type, data = ERW_dataset2)
summary(M1)
Model1 <- lm(ERW_dataset2$`Respiration(N)` ~ ERW_trt + Water_type + ERW_trt:Water_type, data = ERW_dataset2)
# ----------1st graph--------------------
library(ggplot2)

ggplot(ERW_dataset2, aes(x = factor(ERW_trt), y = OM_degradation_rate, fill = factor(ERW_trt))) +
  geom_boxplot() +
  facet_wrap(~ Water_type) +
  theme_minimal() +
  labs(
    title = "OM Degradation Rate across ERW Treatments",
    x = "ERW Treatment (t/ha)",
    y = "OM Degradation Rate"
  ) +
  scale_fill_brewer(palette = "Set2")



#------------2nd graph____---------------------
library(dplyr)

summary_data <- ERW_dataset2_clean %>%
  group_by(ERW_trt, Water_type) %>%
  summarise(mean_rate = mean(OM_degradation_rate, na.rm = TRUE),
            se = sd(OM_degradation_rate, na.rm = TRUE)/sqrt(n()))

ggplot(summary_data, aes(x = factor(ERW_trt), y = mean_rate, fill = factor(ERW_trt))) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  geom_errorbar(aes(ymin = mean_rate - se, ymax = mean_rate + se), width = 0.2, position = position_dodge(width = 0.9)) +
  facet_wrap(~ Water_type) +
  theme_minimal() +
  labs(
    title = "Mean OM Degradation Rate by ERW Treatment",
    x = "ERW Treatment (t/ha)",
    y = "Mean OM Degradation Rate"
  ) +
  scale_fill_brewer(palette = "Set2")

#-------------3rd graph-----------------------------------
library(emmeans)

M2 <- lm(OM_degradation_rate ~ factor(ERW_trt), data = ERW_dataset2_clean)
summary(M2)
em_trt <- emmeans(M2, "ERW_trt")
pairs(em_trt, adjust = "dunnett")

#--------------diagnotic graph---------------------------
library(ggplot2)

ggplot(ERW_dataset2_clean, aes(x = OM_degradation_rate)) +
  geom_histogram(bins = 20, fill = "skyblue", color = "black") +
  theme_minimal() +
  labs(title = "Distribution of OM Degradation Rate", x = "OM Degradation Rate", y = "Count")

qqnorm(ERW_dataset2_clean$OM_degradation_rate)
qqline(ERW_dataset2_clean$OM_degradation_rate, col = "red")

ggplot(ERW_dataset2_clean, aes(x = ERW_trt, y = OM_degradation_rate, color = Water_type)) +
  geom_point(size = 2) +
  geom_smooth(method = "lm", se = TRUE) +
  theme_minimal() +
  labs(title = "OM Degradation Rate vs ERW Treatment", x = "ERW Treatment (t/ha)", y = "OM Degradation Rate")

model <- lm(OM_degradation_rate ~ ERW_trt * Water_type, data = ERW_dataset2_clean)
plot(model, which = 1)

plot(model, which = 2)  # 正态 Q-Q plot of residuals


#----------#######results from diagnose ------------------------------
Looking at your diagnostic plots, I can see some potential issues with using a simple linear model (lm) for your OM degradation rate data:
  Issues with current lm approach:
  
  Non-normality of residuals: Your Q-Q plot (Image 1) shows clear deviations from normality, especially in the tails with points 50, 100, and 270 being outliers.
Heteroscedasticity: The residuals vs fitted plot (Image 2) shows some evidence of non-constant variance, with residuals spreading out more at higher fitted values.
Bounded response variable: OM degradation rates are naturally bounded (0-1 or 0-100%), but your linear model doesn't account for these constraints.

Better model alternatives:

Generalized Linear Model (GLM) with appropriate family:

If your rates are proportions (0-1): glm(OM_degradation_rate ~ ERW_trt * Water_type, family = binomial)
If rates are continuous but bounded: glm() with gamma or inverse gaussian family


Beta regression: Ideal for proportion data bounded between 0 and 1

betareg(OM_degradation_rate ~ ERW_trt * Water_type)


Generalized Linear Mixed Model (GLMM): If you have random effects or nested structure
Transformation approach:

Log-transform the response if it's right-skewed
Logit transform if it's proportion data



Recommendation: Given that you're studying degradation rates (likely proportions), I'd suggest trying beta regression first, as it's specifically designed for bounded continuous data between 0 and 1. If your data includes 0s or 1s exactly, you might need zero-one-inflated beta regression.
The box plots (Image 6) suggest the treatments do have different effects, so your interaction term seems appropriate regardless of the model choice.




#------------try new model----------------
install.packages("betareg")
library(betareg)
beta_model <- betareg(OM_degradation_rate ~ ERW_trt * Water_type, data = ERW_dataset2)

library(ggeffects)
# Get predictions from beta model
predictions <- ggpredict(beta_model, terms = c("ERW_trt", "Water_type"))
plot(predictions)




##------------------------new plots based on beta regresssion line-----------------------
# Load required libraries
library(ggplot2)
library(betareg)
library(dplyr)

# Assuming your beta regression model is stored as:
# beta_model <- betareg(OM_degradation_rate ~ ERW_trt * Water_type, data = ERW_dataset2_clean)

# Method 1: Manual prediction and plotting
# Create prediction data
pred_data <- expand.grid(
  ERW_trt = seq(0, 100, by = 1),
  Water_type = c("Ground", "River")
)

# Get predictions from beta regression model
pred_data$fitted <- predict(beta_model, newdata = pred_data, type = "response")

# Get confidence intervals (if your betareg supports it)
# pred_intervals <- predict(beta_model, newdata = pred_data, type = "response", 
#                          interval = "confidence")

# Create the plot
plot1 <- ggplot() +
  # Add raw data points
  geom_point(data = ERW_dataset2, 
             aes(x = ERW_trt, y = OM_degradation_rate, color = Water_type),
             size = 3, alpha = 0.7) +
  
  # Add fitted lines from beta regression
  geom_line(data = pred_data, 
            aes(x = ERW_trt, y = fitted, color = Water_type),
            linewidth = 1.2) +
  
  # Customize the plot
  scale_color_manual(values = c("Ground" = "#E31A1C", "River" = "#1F78B4")) +
  labs(
    title = "OM Degradation Rate vs ERW Treatment",
    subtitle = "Fitted using Beta Regression Model",
    x = "ERW Treatment (t/ha)",
    y = "OM Degradation Rate",
    color = "Water Type"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 12),
    axis.title = element_text(size = 12),
    legend.title = element_text(size = 11),
    legend.position = "bottom"
  ) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 0.1))

print(plot1)

# Method 2: Using ggeffects package (easier with confidence intervals)
# Uncomment if you have ggeffects installed
# library(ggeffects)
# 
# # Get predictions with confidence intervals
# predictions <- ggpredict(beta_model, terms = c("ERW_trt [0:100]", "Water_type"))
# 
# # Create plot with confidence bands
# plot2 <- ggplot() +
#   # Add confidence bands
#   geom_ribbon(data = predictions, 
#               aes(x = x, ymin = conf.low, ymax = conf.high, fill = group),
#               alpha = 0.2) +
#   
#   # Add fitted lines
#   geom_line(data = predictions, 
#             aes(x = x, y = predicted, color = group),
#             size = 1.2) +
#   
#   # Add raw data points
#   geom_point(data = ERW_dataset2_clean, 
#              aes(x = ERW_trt, y = OM_degradation_rate, color = Water_type),
#              size = 3, alpha = 0.7) +
#   
#   scale_color_manual(values = c("Ground" = "#E31A1C", "River" = "#1F78B4")) +
#   scale_fill_manual(values = c("Ground" = "#E31A1C", "River" = "#1F78B4")) +
#   labs(
#     title = "OM Degradation Rate vs ERW Treatment",
#     subtitle = "Beta Regression with 95% Confidence Intervals",
#     x = "ERW Treatment (t/ha)",
#     y = "OM Degradation Rate",
#     color = "Water Type",
#     fill = "Water Type"
#   ) +
#   theme_minimal() +
#   theme(
#     plot.title = element_text(size = 14, face = "bold"),
#     plot.subtitle = element_text(size = 12),
#     axis.title = element_text(size = 12),
#     legend.title = element_text(size = 11),
#     legend.position = "bottom"
#   ) +
#   scale_y_continuous(labels = scales::percent_format(accuracy = 0.1))
# 
# print(plot2)

# Method 3: Faceted plot (separate panels for each water type)
plot3 <- ggplot() +
  # Add fitted lines
  geom_line(data = pred_data, 
            aes(x = ERW_trt, y = fitted),
            color = "blue", size = 1.2) +
  
  # Add raw data points
  geom_point(data = ERW_dataset2, 
             aes(x = ERW_trt, y = OM_degradation_rate),
             size = 3, alpha = 0.7, color = "darkred") +
  
  # Facet by water type
  facet_wrap(~Water_type, scales = "free_y") +
  
  labs(
    title = "OM Degradation Rate vs ERW Treatment by Water Type",
    subtitle = "Fitted using Beta Regression Model",
    x = "ERW Treatment (t/ha)",
    y = "OM Degradation Rate"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 12),
    axis.title = element_text(size = 12),
    strip.text = element_text(size = 11, face = "bold")
  ) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 0.1))

print(plot3)



#-------------try glm------------------------------
glm1 <- glm(OM_degradation_rate ~ ERW_trt * Water_type, family = binomial, data = ERW_dataset2)

summary(glm1)



#-----try unimodel to see there is a peak of effectiveness---------
library(lme4)
M2 <-lm(OM_degradation_rate ~ ERW_trt + I(ERW_trt^2) + Water_type + 
     ERW_trt:Water_type, data = ERW_dataset2)
summary(M2)
anova(M2)
# Create prediction data
ERW_range <- seq(min(ERW_dataset2$ERW_trt), max(ERW_dataset2$ERW_trt), length.out = 100)
pred_data <- expand.grid(ERW_trt = ERW_range, 
                         Water_type = c("Ground", "River"))

# Get predictions
pred_data$predicted <- predict(M2, pred_data)

# Plot
ggplot(pred_data, aes(x = ERW_trt, y = predicted, color = Water_type)) +
  geom_line() +
  geom_point(data = ERW_dataset2, aes(y = OM_degradation_rate)) +
  scale_x_continuous(transform = "sqrt") +
  labs(title = "OM Degradation Rate vs ERW Treatment",
       x = "ERW Treatment", y = "OM Degradation Rate")

##to simplize the model, since the quadratic term not significant
M3 <- lm(OM_degradation_rate ~ ERW_trt + Water_type + ERW_trt:Water_type, data = ERW_dataset2)
summary(M3)
anova(M3)

M3 <- lm(OM_degradation_rate ~ ERW_trt + Water_type + ERW_trt:Water_type, data = ERW_dataset2)

# Create prediction data
ERW_range <- seq(min(ERW_dataset2$ERW_trt), max(ERW_dataset2$ERW_trt), length.out = 100)
pred_data <- expand.grid(ERW_trt = ERW_range, 
                         Water_type = c("Ground", "River"))

# Get predictions with confidence intervals
pred_ci <- predict(M3, newdata = pred_data, interval = "confidence")
pred_data$fit <- pred_ci[, "fit"]
pred_data$lwr <- pred_ci[, "lwr"]
pred_data$upr <- pred_ci[, "upr"]

# Create the plot
ggplot() +
  # Add confidence intervals
  geom_ribbon(data = pred_data, 
              aes(x = ERW_trt, y = fit, ymin = lwr, ymax = upr, fill = Water_type),
              alpha = 0.3) +
  # Add prediction lines
  geom_line(data = pred_data, 
            aes(x = ERW_trt, y = fit, color = Water_type), 
            size = 1.2) +
  # Add raw data points
  geom_point(data = ERW_dataset2, 
             aes(x = ERW_trt, y = OM_degradation_rate, color = Water_type), 
             size = 2, alpha = 0.7) +
  scale_color_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2"),
                     name = "Water Type") +
  scale_fill_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2"),
                    name = "Water Type") +
  scale_x_continuous(transform = "sqrt") +
  labs(title = "OM Degradation Rate vs ERW Treatment (95% CI)",
       x = "ERW Treatment (t/ha)", 
       y = "OM Degradation Rate (%)",
       caption = "Shaded areas represent 95% confidence intervals, X-axis is square root transformed.") +
  theme_minimal() +
  theme(plot.title = element_text(size = 14, face = "bold"),
        legend.position = "right")

library(emmeans)
# Test if ERW slopes differ between water types
emtrends(M3, ~ Water_type, var = "ERW_trt")

# This would be post-hoc (multiple pairwise comparisons)
emmeans(M3, pairwise ~ ERW_trt)  # Compare all ERW levels
TukeyHSD(aov(M3))                # Tukey's HSD test

#------leaf OM degradation ends-----------

#-------try new normalized respiration, simply plot first, then see the relationship with erw)----


M4 <- lm(ERW_dataset2$`Respiration(N)` ~ ERW_trt + Water_type + ERW_trt:Water_type, data = ERW_dataset2)
summary(M4)

# Create the plot
library(ggplot2)


ggplot(ERW_dataset2, aes(x = ERW_trt, y = `Respiration(N)`, color = Water_type)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE, size = 1.2) +
  scale_color_manual(values = c("Ground" = "#E74C3C", "River" = "#3498DB"),
                     name = "Water Type") +
  scale_x_continuous(transform = "sqrt") +
  labs(title = "Cotton Strip Respiration vs ERW Treatment",
       x = "ERW treatment (t/ha)", 
       y = "Respiration rate (mg/L/hour)" )+
  theme_minimal() +
  theme(plot.title = element_text(size = 14, face = "bold"),
        legend.position = "right")

library(ggplot2)

# Create prediction data
pred_data <- expand.grid(
  ERW_trt = seq(0, 100, length.out = 100),
  Water_type = c("Ground", "River")
)

# Get predictions with confidence intervals
pred_data$fit <- predict(M4, newdata = pred_data)
pred_ci <- predict(M4, newdata = pred_data, interval = "confidence")
pred_data$lwr <- pred_ci[, "lwr"]
pred_data$upr <- pred_ci[, "upr"]

# Create the plot
ggplot() +
  # Add raw data points
  geom_point(data = ERW_dataset2, 
             aes(x = ERW_trt, y = `Respiration(N)`, color = Water_type), 
             size = 3, alpha = 0.7) +
  # Add prediction lines
  geom_line(data = pred_data, 
            aes(x = ERW_trt, y = fit, color = Water_type), 
            size = 1.2) +
  # Add confidence intervals
  geom_ribbon(data = pred_data, 
              aes(x = ERW_trt, y = fit, ymin = lwr, ymax = upr, fill = Water_type),
              alpha = 0.3) +
  scale_x_continuous(transform = "sqrt") +
  scale_color_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2"),
                     name = "Water Type") +
  scale_fill_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2"),
                    name = "Water Type") +
  labs(title = "Cotton Strip Respiration vs ERW Treatment (with 95% CI)",
       x = "ERW treatment (t/ha)", 
       y = "Normalized Respiration Rate\n(mg/L/h/g dry mass)",
       caption = "Shaded areas represent 95% confidence intervals. X-axis is square root transformed.")+
  theme_minimal() +
  theme(plot.title = element_text(size = 14, face = "bold"),
        legend.position = "right")


ggplot(ERW_dataset2, aes(x = ERW_trt, y = `Respiration(N)`, color = Water_type)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE, color = "black", size = 1) +
  scale_color_manual(values = c("Ground" = "#E74C3C", "River" = "#17A2B8")) +
  facet_wrap(~ Water_type, scales = "free_y") +
  labs(title = "Respiration rate vs ERW (separated by water type)",
       x = "ERW treatment (t/ha)", 
       y = "Respiration rate (mg/L/hour)") +
  theme_minimal() +
  theme(plot.title = element_text(size = 14, face = "bold"),
        strip.text = element_text(size = 12, face = "bold"),
        legend.position = "right")
##------chlorophyll-a -----------------

# Test if ERW treatments influence chlorophyll-a
library(lme4) 
library(readxl)
Chl_dataset <- read_excel("ERW_dataset.xlsx", 
                          +     sheet = "Sheet4")

 # Convert Date to factor
 Chl_dataset$Date <- factor(Chl_dataset$Date)
 Chl_dataset$ERW_trt <- as.numeric(as.character(Chl_dataset$ERW_trt))
 
 # Re-run model
 M5 <- lmer(Chl_a ~ ERW_trt + Water_type + Date + 
              ERW_trt:Water_type + ERW_trt:Date + Water_type:Date +
              (1|Mesocosm), data = Chl_dataset)
 summary(M5) 
 
##-----------------the linear mixed model plot on four dates separately----------------
 # Install and load ggeffects
 install.packages("ggeffects")
 library(ggeffects)
 library(ggplot2)
 
 # Create predictions with 95% CI for each combination
 # ERW effect by Water_type and Date
 pred_erw <- ggpredict(M5, terms = c("ERW_trt [0:100 by=2]", "Water_type", "Date"))
 
 # Create the plot
 ggplot(pred_erw, aes(x = x, y = predicted, color = group, fill = group)) +
   # Add confidence intervals
   geom_ribbon(aes(ymin = conf.low, ymax = conf.high), 
               alpha = 0.3, color = NA) +
   # Add prediction lines
   geom_line(size = 1) +
   # Add original data points
   geom_point(data = Chl_dataset, 
              aes(x = ERW_trt, y = Chl_a, color = Water_type), 
              size = 1, alpha = 0.7, inherit.aes = FALSE) +
   # Facet by Date
   facet_wrap(~facet, labeller = label_both) +
   # Square root transform x-axis
   scale_x_continuous(transform = "sqrt", 
                      breaks = c(0, 10, 25, 50, 100)) +
   # Customize colors
   scale_color_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   scale_fill_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   # Labels
   labs(x = "ERW Treatment (t/ha)", 
        y = "Chlorophyll-a (μg/L)",
        title = "Chlorophyll-a vs ERW Treatment Over Time (with 95% CI)",
        caption = "Shaded areas represent 95% confidence intervals. X-axis is square root transformed.",
        color = "Water Type",
        fill = "Water Type") +
   theme_minimal()
 # Alternative approach using anova()
 anova(M5)  # This will give you F-tests and p-values for main effects

 #---------------------regardless four dates, just one graph to show the trend-------------------
 
 
 
 # Create prediction data without Date faceting
 # Create prediction data without Date faceting
 pred_data_pooled <- expand.grid(
   ERW_trt = seq(0, 100, length.out = 50),
   Water_type = levels(Chl_dataset$Water_type),
   Date = unique(Chl_dataset$Date)[1]
 )
 
 # Get predictions averaging across dates/random effects
 pred_data_pooled$fit <- predict(M5, newdata = pred_data_pooled, re.form = NA)
 
 # Plot without Date faceting (NO RIBBON)
 ggplot() +
   geom_line(data = pred_data_pooled, 
             aes(x = ERW_trt, y = fit, color = Water_type), 
             size = 1) +
   geom_point(data = Chl_dataset, 
              aes(x = ERW_trt, y = Chl_a, color = Water_type), 
              size = 2, alpha = 0.5) +
   scale_x_continuous(transform = "sqrt", breaks = c(0, 10, 25, 50, 100)) +
   scale_color_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   labs(x = "ERW Treatment (t/ha)", 
        y = "Chlorophyll-a (μg/L)",
        title = "Chlorophyll-a vs ERW Treatment (Pooled Across Dates)",
        caption = "Data pooled across all sampling dates. X-axis is square root transformed.") +
   theme_minimal()

 # Install ggeffects if you haven't already
 # install.packages("ggeffects")
 library(ggeffects)
 
 # Get predictions with confidence intervals for pooled data
 pred_effects <- ggpredict(M5, terms = c("ERW_trt [0:100 by=2]", "Water_type"))
 
 # Convert to data frame for ggplot
 pred_df <- as.data.frame(pred_effects)
 
 # Create plot with confidence intervals
 ggplot() +
   # Add confidence intervals
   geom_ribbon(data = pred_df, 
               aes(x = x, ymin = conf.low, ymax = conf.high, fill = group), 
               alpha = 0.3) +
   # Add prediction lines
   geom_line(data = pred_df, 
             aes(x = x, y = predicted, color = group), 
             size = 1) +
   # Add original data points
   geom_point(data = Chl_dataset, 
              aes(x = ERW_trt, y = Chl_a, color = Water_type), 
              size = 2, alpha = 0.5) +
   scale_x_continuous(transform = "sqrt", breaks = c(0, 10, 25, 50, 100)) +
   scale_color_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   scale_fill_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   labs(x = "ERW Treatment (t/ha)", 
        y = "Chlorophyll-a (μg/L)",
        title = "Chlorophyll-a vs ERW Treatment (Pooled Across Dates, 95% CI)",
        caption = "Shaded areas represent 95% confidence intervals. Data pooled across sampling dates. X-axis is square root transformed.",
        color = "Water Type",
        fill = "Water Type") +
   theme_minimal()
 
 
##---------------chlorophyll-a revised plots ends---------------------------- 

 pred_erw <- ggpredict(M5, terms = c("ERW_trt [0:100 by=2]", "Water_type", "Date"))
 
 # Create the plot
 ggplot(pred_erw, aes(x = x, y = predicted, color = group, fill = group)) +
   # Add confidence intervals
   geom_ribbon(aes(ymin = conf.low, ymax = conf.high), 
               alpha = 0.3, color = NA) +
   # Add prediction lines
   geom_line(size = 1) +
   # Add original data points
   geom_point(data = Chl_dataset, 
              aes(x = ERW_trt, y = Chl_a, color = Water_type), 
              size = 1, alpha = 0.7, inherit.aes = FALSE) +
   # Facet by Date
   facet_wrap(~facet, labeller = label_both) +
   # Square root transform x-axis
   scale_x_continuous(transform = "sqrt", 
                      breaks = c(0, 10, 25, 50, 100)) +
   # Customize colors
   scale_color_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   scale_fill_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   # Labels
   labs(x = "ERW Treatment (t/ha)", 
        y = "Chlorophyll-a (μg/L)",
        title = "Chlorophyll-a vs ERW Treatment Over Time (with 95% CI)",
        caption = "Shaded areas represent 95% confidence intervals. X-axis is square root transformed.",
        color = "Water Type",
        fill = "Water Type") +
   theme_minimal()
 # Alternative approach using anova()
 anova(M5)  # This will give you F-tests and p-values for main effects
 
 str(Chl_dataset)
 
 ###-----------------a time series smoothed trend lines with M5---------------------
 
 # Create prediction data for Option A
 pred_temporal <- expand.grid(
   ERW_trt = as.numeric(levels(Chl_dataset$ERW_trt)),  # ERW on x-axis
   Water_type = levels(Chl_dataset$Water_type),
   Date = unique(Chl_dataset$Date)  # Different dates as lines
 )
 
 pred_temporal$Water_type <- factor(pred_temporal$Water_type)
 pred_temporal$Date <- factor(pred_temporal$Date)
 
 # Get M5 predictions
 pred_temporal$fit <- predict(M5, newdata = pred_temporal, re.form = NA)
 
 # Create the plot - ERW vs Chl-a with dates as different lines
 ggplot() +
   # Model predictions - different lines for each date
   geom_line(data = pred_temporal, 
             aes(x = ERW_trt, y = fit, color = Date, linetype = Water_type), 
             size = 1.2) +
   # Original data points
   geom_point(data = Chl_dataset, 
              aes(x = as.numeric(as.character(ERW_trt)), y = Chl_a, color = Date), 
              alpha = 0.6, size = 1.5) +
   # Square root transform x-axis (like your other plots)
   scale_x_continuous(transform = "sqrt", 
                      breaks = as.numeric(levels(Chl_dataset$ERW_trt))) +
   # Colors for dates, line types for water type
   scale_linetype_manual(values = c("Ground" = "solid", "River" = "dashed")) +
   scale_color_viridis_d(name = "Sampling Date") +
   labs(x = "ERW Treatment (t/ha)", 
        y = "Chlorophyll-a (μg/L)",
        title = "ERW Dose-Response Changes Over Time",
        caption = "Lines show model predictions. Solid = Groundwater, Dashed = River water") +
   theme_minimal()
 
 
 
 
 
 
 
 
 
 
 #---------------------regardless four dates, just one graph to show the trend (M6)-------------------
 
 library(ggplot2)
 library(ggeffects)  # or merTools
 
 # Convert ERW_trt to numeric in the main dataset
 Chl_dataset$ERW_trt <- as.numeric(as.character(Chl_dataset$ERW_trt))
 
 # Refit M6 with numeric ERW_trt (for smooth lines)
 M6_smooth <- lmer(Chl_a ~ ERW_trt + Water_type + ERW_trt:Water_type + 
                     (1|Mesocosm) + (1|Date), data = Chl_dataset)
 
 library(ggplot2)
 library(emmeans)
 
 # Method 1: Using emmeans for smooth predictions
 em_smooth <- emmeans(M6_smooth, ~ERW_trt|Water_type, 
                      at = list(ERW_trt = seq(0, 100, length.out = 50)))
 em_df_smooth <- as.data.frame(em_smooth)
 
 # Create the smooth plot
 ggplot() +
   # Add confidence intervals
   geom_ribbon(data = em_df_smooth, 
               aes(x = ERW_trt, ymin = lower.CL, ymax = upper.CL, fill = Water_type), 
               alpha = 0.3) +
   # Add prediction lines (now smooth!)
   geom_line(data = em_df_smooth, 
             aes(x = ERW_trt, y = emmean, color = Water_type), 
             size = 1.2) +
   # Add original data points
   geom_point(data = Chl_dataset, 
              aes(x = ERW_trt, y = Chl_a, color = Water_type), 
              size = 2, alpha = 0.4) +
   scale_x_continuous(transform = "sqrt", 
                      breaks = c(0, 5, 10, 20, 50, 100)) +
   scale_color_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   scale_fill_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   labs(x = "ERW Treatment (t/ha)", 
        y = "Chlorophyll-a (μg/L)",
        title = "Chlorophyll-a vs ERW Treatment (Population-Level Effects, 95% CI)",
        caption = "Smooth lines from mixed model with Date and Mesocosm as random effects.\nShaded areas represent 95% confidence intervals. X-axis square root transformed.",
        color = "Water Type",
        fill = "Water Type") +
   theme_minimal()
 
 
 
 

 
##------------------chl-a four dates analysis separately--------------------
 M6 <- lmer(Chl_a ~ ERW_trt + Water_type + 
              ERW_trt:Water_type +
              (1|Mesocosm) + (1|Date), data = Chl_dataset)
summary(M6)

# Subset data for each date
Chl_May16 <- subset(Chl_dataset, Date == "2025-05-16")
Chl_May19 <- subset(Chl_dataset, Date == "2025-05-19") 
Chl_May22 <- subset(Chl_dataset, Date == "2025-05-22")
Chl_Jun10 <- subset(Chl_dataset, Date == "2025-06-10")

# Separate linear models for each date
M_May16 <- lm(Chl_a ~ ERW_trt + Water_type + ERW_trt:Water_type, data = Chl_May16)
M_May19 <- lm(Chl_a ~ ERW_trt + Water_type + ERW_trt:Water_type, data = Chl_May19)
M_May22 <- lm(Chl_a ~ ERW_trt + Water_type + ERW_trt:Water_type, data = Chl_May22) 
M_Jun10 <- lm(Chl_a ~ ERW_trt + Water_type + ERW_trt:Water_type, data = Chl_Jun10)

# View results for each date
summary(M_May16)
summary(M_May19) 
summary(M_May22)
summary(M_Jun10)
 
#--- to check chl-a changes over time,,, chlorophyll-a distribution plot-----
 # Mean chlorophyll by date
 aggregate(Chl_a ~ Date, data = Chl_dataset, FUN = mean)
 
 # Or with more detail
 library(dplyr)
 Chl_dataset %>% 
   group_by(Date) %>% 
   summarise(mean_Chl = mean(Chl_a, na.rm = TRUE),
             sd_Chl = sd(Chl_a, na.rm = TRUE),
             n = n()) 
 # Which ERW level has highest chlorophyll?
 aggregate(Chl_a ~ ERW_trt, data = Chl_dataset, FUN = mean)
 
 # Or detailed view
 Chl_dataset %>% 
   group_by(ERW_trt) %>% 
   summarise(mean_Chl = mean(Chl_a, na.rm = TRUE),
             sd_Chl = sd(Chl_a, na.rm = TRUE),
             n = n()) %>%
   arrange(desc(mean_Chl))  # Order by highest chlorophyll
 # Plot to see patterns clearly
 ggplot(Chl_dataset, aes(x = factor(ERW_trt), y = Chl_a)) +
   geom_boxplot() +
   labs(title = "Chlorophyll-a by ERW Concentration",
        x = "ERW Treatment (t/ha)", y = "Chlorophyll-a (μg/cm²)")
 
 ggplot(Chl_dataset, aes(x = Date, y = Chl_a, color = factor(ERW_trt))) +
   geom_line(aes(group = factor(ERW_trt)), alpha = 0.7) +
   geom_point() +
   labs(title = "Chlorophyll-a Over Time by ERW Treatment",
        color = "ERW (t/ha)") 

 ggplot(Chl_dataset, aes(x = factor(ERW_trt), y = Chl_a)) +
   geom_violin(alpha = 0.7) + geom_point(alpha = 0.5) +
   labs(title = "Chlorophyll-a Distribution by ERW Concentration",
        x = "ERW Treatment (t/ha)", y = "Chlorophyll-a (μg/cm²)") 

 
#-------change over time------------
 library(ggplot2)
 library(dplyr)
 
 # Summary data
 chl_summary <- Chl_dataset %>%
   group_by(ERW_trt) %>%
   summarise(mean_Chl = mean(Chl_a, na.rm = TRUE),
             se_Chl = sd(Chl_a, na.rm = TRUE)/sqrt(n()))
 
 ggplot(chl_summary, aes(x = ERW_trt, y = mean_Chl)) +
   geom_line() + geom_point(size = 3) +
   geom_errorbar(aes(ymin = mean_Chl - se_Chl, ymax = mean_Chl + se_Chl), width = 2) +
   labs(title = "Mean Chlorophyll-a by ERW Concentration",
        x = "ERW Treatment (t/ha)", y = "Chlorophyll-a (μg/cm²)") 

 ggplot(Chl_dataset, aes(x = Date, y = Chl_a)) +
   geom_boxplot() +
   geom_point(alpha = 0.5, position = position_jitter(width = 0.2)) +
   labs(title = "Chlorophyll-a Changes Over Time",
        x = "Date", y = "Chlorophyll-a (μg/cm²)") +
   theme(axis.text.x = element_text(angle = 45, hjust = 1)) 

 
 library(dplyr)
 
 # Create summary data
 chl_time_summary <- Chl_dataset %>%
   group_by(Date) %>%
   summarise(mean_Chl = mean(Chl_a, na.rm = TRUE),
             se_Chl = sd(Chl_a, na.rm = TRUE)/sqrt(n()),
             .groups = 'drop')
 
 ggplot(chl_time_summary, aes(x = Date, y = mean_Chl, group = 1)) +
   geom_line(size = 1.2, color = "blue") +
   geom_point(size = 3, color = "blue") +
   geom_errorbar(aes(ymin = mean_Chl - se_Chl, ymax = mean_Chl + se_Chl), 
                 width = 0.1, color = "blue") +
   labs(title = "Mean Chlorophyll-a Changes Over Time",
        x = "Date", y = "Chlorophyll-a (μg/cm²)") +
   theme_minimal()

 ggplot(chl_time_summary, aes(x = Date, y = mean_Chl)) +
   geom_col(fill = "lightblue", alpha = 0.7) +
   geom_errorbar(aes(ymin = mean_Chl - se_Chl, ymax = mean_Chl + se_Chl), 
                 width = 0.2) +
   labs(title = "Mean Chlorophyll-a by Date",
        x = "Date", y = "Chlorophyll-a (μg/cm²)") 
#---------------want to have four plots for each date-----------------

 library(ggplot2)
 library(dplyr)
 
 # Check structure
 str(Chl_dataset)
 
 # Make sure Date and Water_type are factors (if not already)
 Chl_dataset$Date <- as.factor(Chl_dataset$Date)
 Chl_dataset$Water_type <- as.factor(Chl_dataset$Water_type)
 Chl_dataset$ERW_trt <- as.factor(Chl_dataset$ERW_trt)
 
 # Looping or facet approach
 
 # Method 1: Facet approach (all plots in one figure)
 ggplot(Chl_dataset, aes(x = ERW_trt, y = Chl_a, fill = Water_type)) +
   geom_boxplot(position = position_dodge(width = 0.8), outlier.shape = NA) +
   geom_jitter(position = position_jitterdodge(jitter.width = 0.2, dodge.width = 0.8), alpha = 0.5) +
   facet_wrap(~ Date, ncol = 2) +
   labs(title = "Chlorophyll-a by ERW Treatment and Water Type for Each Date",
        x = "ERW Treatment (t/ha)", y = "Chlorophyll-a (μg/cm²)", fill = "Water type") +
   theme_bw()
 
 # Method 2: Create separate plots for each date and save as list
 plots_list <- list()
 
 unique_dates <- unique(Chl_dataset$Date)
 
 for (d in unique_dates) {
   p <- ggplot(filter(Chl_dataset, Date == d), aes(x = ERW_trt, y = Chl_a, fill = Water_type)) +
     geom_boxplot(position = position_dodge(width = 0.8), outlier.shape = NA) +
     geom_jitter(position = position_jitterdodge(jitter.width = 0.2, dodge.width = 0.8), alpha = 0.5) +
     labs(title = paste("Chlorophyll-a on", d),
          x = "ERW Treatment (t/ha)", y = "Chlorophyll-a (μg/cm²)", fill = "Water type") +
     theme_bw()
   plots_list[[as.character(d)]] <- p
 }
 
 # Show first plot as example
 plots_list[[1]]
 
library(gridExtra)
 
 # Arrange first four plots
 grid.arrange(plots_list[[1]], plots_list[[2]], 
              plots_list[[3]], plots_list[[4]], 
              ncol = 2)
 
 
 
##------------------------the four plots with prediction-----------------------

 library(ggplot2)
 install.packages('patchwork')
 library(patchwork)
 
 library(ggplot2)
 library(patchwork)
 
 
 
 
 # Convert ERW to numeric in your date subsets
 Chl_May16$ERW_trt <- as.numeric(as.character(Chl_May16$ERW_trt))
 Chl_May19$ERW_trt <- as.numeric(as.character(Chl_May19$ERW_trt))
 Chl_May22$ERW_trt <- as.numeric(as.character(Chl_May22$ERW_trt))
 Chl_Jun10$ERW_trt <- as.numeric(as.character(Chl_Jun10$ERW_trt))
 
 # Refit models with numeric ERW
 M_May16 <- lm(Chl_a ~ ERW_trt + Water_type + ERW_trt:Water_type, data = Chl_May16)
 M_May19 <- lm(Chl_a ~ ERW_trt + Water_type + ERW_trt:Water_type, data = Chl_May19)
 M_May22 <- lm(Chl_a ~ ERW_trt + Water_type + ERW_trt:Water_type, data = Chl_May22)
 M_Jun10 <- lm(Chl_a ~ ERW_trt + Water_type + ERW_trt:Water_type, data = Chl_Jun10)
 

 library(ggplot2)
 library(patchwork)
 
 # Create smooth prediction data with numeric ERW (many points for smooth lines)
 pred_data_smooth <- expand.grid(
   ERW_trt = seq(0, 100, length.out = 50),  # Continuous sequence for smooth lines
   Water_type = levels(Chl_dataset$Water_type)
 )
 
 # Get predictions with confidence intervals from your refitted models
 # May 16
 pred_May16 <- pred_data_smooth
 predictions_May16 <- predict(M_May16, newdata = pred_data_smooth, se.fit = TRUE)
 pred_May16$fit <- predictions_May16$fit
 pred_May16$lower <- pred_May16$fit - 1.96 * predictions_May16$se.fit
 pred_May16$upper <- pred_May16$fit + 1.96 * predictions_May16$se.fit
 
 # May 19
 pred_May19 <- pred_data_smooth
 predictions_May19 <- predict(M_May19, newdata = pred_data_smooth, se.fit = TRUE)
 pred_May19$fit <- predictions_May19$fit
 pred_May19$lower <- pred_May19$fit - 1.96 * predictions_May19$se.fit
 pred_May19$upper <- pred_May19$fit + 1.96 * predictions_May19$se.fit
 
 # May 22
 pred_May22 <- pred_data_smooth
 predictions_May22 <- predict(M_May22, newdata = pred_data_smooth, se.fit = TRUE)
 pred_May22$fit <- predictions_May22$fit
 pred_May22$lower <- pred_May22$fit - 1.96 * predictions_May22$se.fit
 pred_May22$upper <- pred_May22$fit + 1.96 * predictions_May22$se.fit
 
 # June 10
 pred_Jun10 <- pred_data_smooth
 predictions_Jun10 <- predict(M_Jun10, newdata = pred_data_smooth, se.fit = TRUE)
 pred_Jun10$fit <- predictions_Jun10$fit
 pred_Jun10$lower <- pred_Jun10$fit - 1.96 * predictions_Jun10$se.fit
 pred_Jun10$upper <- pred_Jun10$fit + 1.96 * predictions_Jun10$se.fit
 
 # Create individual plots with smooth lines
 plot_May16 <- ggplot() +
   geom_ribbon(data = pred_May16, 
               aes(x = ERW_trt, ymin = lower, ymax = upper, fill = Water_type), 
               alpha = 0.3) +
   geom_line(data = pred_May16, 
             aes(x = ERW_trt, y = fit, color = Water_type), 
             size = 1.2) +
   geom_point(data = Chl_May16, 
              aes(x = ERW_trt, y = Chl_a, color = Water_type), 
              size = 2, alpha = 0.7) +
   scale_x_continuous(transform = "sqrt", 
                      breaks = c(0, 5, 10, 20, 50, 100)) +
   scale_color_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   scale_fill_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   labs(x = "ERW Treatment (t/ha)", y = "Chlorophyll-a (μg/L)", 
        title = "May 16, 2025") +
   theme_minimal() +
   theme(legend.position = "none")
 
 plot_May19 <- ggplot() +
   geom_ribbon(data = pred_May19, 
               aes(x = ERW_trt, ymin = lower, ymax = upper, fill = Water_type), 
               alpha = 0.3) +
   geom_line(data = pred_May19, 
             aes(x = ERW_trt, y = fit, color = Water_type), 
             size = 1.2) +
   geom_point(data = Chl_May19, 
              aes(x = ERW_trt, y = Chl_a, color = Water_type), 
              size = 2, alpha = 0.7) +
   scale_x_continuous(transform = "sqrt", 
                      breaks = c(0, 5, 10, 20, 50, 100)) +
   scale_color_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   scale_fill_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   labs(x = "ERW Treatment (t/ha)", y = "Chlorophyll-a (μg/L)", 
        title = "May 19, 2025") +
   theme_minimal() +
   theme(legend.position = "none")
 
 plot_May22 <- ggplot() +
   geom_ribbon(data = pred_May22, 
               aes(x = ERW_trt, ymin = lower, ymax = upper, fill = Water_type), 
               alpha = 0.3) +
   geom_line(data = pred_May22, 
             aes(x = ERW_trt, y = fit, color = Water_type), 
             size = 1.2) +
   geom_point(data = Chl_May22, 
              aes(x = ERW_trt, y = Chl_a, color = Water_type), 
              size = 2, alpha = 0.7) +
   scale_x_continuous(transform = "sqrt", 
                      breaks = c(0, 5, 10, 20, 50, 100)) +
   scale_color_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   scale_fill_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   labs(x = "ERW Treatment (t/ha)", y = "Chlorophyll-a (μg/L)", 
        title = "May 22, 2025") +
   theme_minimal() +
   theme(legend.position = "none")
 
 plot_Jun10 <- ggplot() +
   geom_ribbon(data = pred_Jun10, 
               aes(x = ERW_trt, ymin = lower, ymax = upper, fill = Water_type), 
               alpha = 0.3) +
   geom_line(data = pred_Jun10, 
             aes(x = ERW_trt, y = fit, color = Water_type), 
             size = 1.2) +
   geom_point(data = Chl_Jun10, 
              aes(x = ERW_trt, y = Chl_a, color = Water_type), 
              size = 2, alpha = 0.7) +
   scale_x_continuous(transform = "sqrt", 
                      breaks = c(0, 5, 10, 20, 50, 100)) +
   scale_color_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   scale_fill_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   labs(x = "ERW Treatment (t/ha)", y = "Chlorophyll-a (μg/L)", 
        title = "June 10, 2025") +
   theme_minimal()
 
 # Combine all plots with shared legend
 combined_plot <- (plot_May16 | plot_May19) / (plot_May22 | plot_Jun10) +
   plot_layout(guides = "collect") +
   plot_annotation(title = "Date-Specific ERW Effects on Chlorophyll-a (with 95% CI)",
                   caption = "Smooth lines from linear models with continuous ERW treatment. Shaded areas represent 95% confidence intervals. X-axis square root transformed.")
 
 # Display the plot
 combined_plot
 
#--------------------in order to have the same y range for four plots-----------------
 # First, determine the overall Y-axis range from all your data
 all_chl_data <- rbind(
   data.frame(Chl_a = Chl_May16$Chl_a),
   data.frame(Chl_a = Chl_May19$Chl_a), 
   data.frame(Chl_a = Chl_May22$Chl_a),
   data.frame(Chl_a = Chl_Jun10$Chl_a)
 )
 
 # Calculate the overall range with some padding
 y_min <- min(all_chl_data$Chl_a, na.rm = TRUE) - 0.1
 y_max <- max(all_chl_data$Chl_a, na.rm = TRUE) + 0.1
 
 # Or set manually for even cleaner look:
 y_limits <- c(0.4, 2.2)  # Adjust these values as needed
 
 # Modified plots with consistent Y-axis
 plot_May16 <- ggplot() +
   geom_ribbon(data = pred_May16, 
               aes(x = ERW_trt, ymin = lower, ymax = upper, fill = Water_type), 
               alpha = 0.3) +
   geom_line(data = pred_May16, 
             aes(x = ERW_trt, y = fit, color = Water_type), 
             size = 1.2) +
   geom_point(data = Chl_May16, 
              aes(x = ERW_trt, y = Chl_a, color = Water_type), 
              size = 2, alpha = 0.7) +
   scale_x_continuous(transform = "sqrt", 
                      breaks = c(0, 5, 10, 20, 50, 100)) +
   scale_y_continuous(limits = y_limits) +  # ADD THIS LINE
   scale_color_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   scale_fill_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   labs(x = "ERW Treatment (t/ha)", y = "Chlorophyll-a (μg/L)", 
        title = "May 16, 2025") +
   theme_minimal() +
   theme(legend.position = "none")
 
 plot_May19 <- ggplot() +
   geom_ribbon(data = pred_May19, 
               aes(x = ERW_trt, ymin = lower, ymax = upper, fill = Water_type), 
               alpha = 0.3) +
   geom_line(data = pred_May19, 
             aes(x = ERW_trt, y = fit, color = Water_type), 
             size = 1.2) +
   geom_point(data = Chl_May19, 
              aes(x = ERW_trt, y = Chl_a, color = Water_type), 
              size = 2, alpha = 0.7) +
   scale_x_continuous(transform = "sqrt", 
                      breaks = c(0, 5, 10, 20, 50, 100)) +
   scale_y_continuous(limits = y_limits) +  # ADD THIS LINE
   scale_color_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   scale_fill_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   labs(x = "ERW Treatment (t/ha)", y = "Chlorophyll-a (μg/L)", 
        title = "May 19, 2025") +
   theme_minimal() +
   theme(legend.position = "none")
 
 plot_May22 <- ggplot() +
   geom_ribbon(data = pred_May22, 
               aes(x = ERW_trt, ymin = lower, ymax = upper, fill = Water_type), 
               alpha = 0.3) +
   geom_line(data = pred_May22, 
             aes(x = ERW_trt, y = fit, color = Water_type), 
             size = 1.2) +
   geom_point(data = Chl_May22, 
              aes(x = ERW_trt, y = Chl_a, color = Water_type), 
              size = 2, alpha = 0.7) +
   scale_x_continuous(transform = "sqrt", 
                      breaks = c(0, 5, 10, 20, 50, 100)) +
   scale_y_continuous(limits = y_limits) +  # ADD THIS LINE
   scale_color_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   scale_fill_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   labs(x = "ERW Treatment (t/ha)", y = "Chlorophyll-a (μg/L)", 
        title = "May 22, 2025") +
   theme_minimal() +
   theme(legend.position = "none")
 
 plot_Jun10 <- ggplot() +
   geom_ribbon(data = pred_Jun10, 
               aes(x = ERW_trt, ymin = lower, ymax = upper, fill = Water_type), 
               alpha = 0.3) +
   geom_line(data = pred_Jun10, 
             aes(x = ERW_trt, y = fit, color = Water_type), 
             size = 1.2) +
   geom_point(data = Chl_Jun10, 
              aes(x = ERW_trt, y = Chl_a, color = Water_type), 
              size = 2, alpha = 0.7) +
   scale_x_continuous(transform = "sqrt", 
                      breaks = c(0, 5, 10, 20, 50, 100)) +
   scale_y_continuous(limits = y_limits) +  # ADD THIS LINE
   scale_color_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   scale_fill_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
   labs(x = "ERW Treatment (t/ha)", y = "Chlorophyll-a (μg/L)", 
        title = "June 10, 2025") +
   theme_minimal()
 
 # Rest of your code stays the same
 combined_plot <- (plot_May16 | plot_May19) / (plot_May22 | plot_Jun10) +
   plot_layout(guides = "collect") +
   plot_annotation(title = "Date-Specific ERW Effects on Chlorophyll-a (with 95% CI)")
 
 combined_plot
 