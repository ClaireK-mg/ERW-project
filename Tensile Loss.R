library(readxl)
tensile_data <- read_excel("Desktop/ERW+CIC/ERW project/ERW_dataset.xlsx", 
                             +     sheet = "Sheet5")
View(tensile_data)

library(ggplot2)
tensile_data$tensile_loss_percent<- tensile_data$tensile_loss*100
ggplot(tensile_data, aes(x = tensile_loss)) +
  geom_histogram(bins = 20, fill = "skyblue", color = "black") +
  theme_minimal() +
  labs(title = "Distribution of tensile loss", x = "tensile loss", y = "Count")

qqnorm(tensile_data$tensile_loss)
qqline(tensile_data$tensile_loss, col = "red")

ggplot(tensile_data, aes(x = ERW_trt, y = tensile_loss, color = Water_type)) +
  geom_point(size = 2) +
  geom_smooth(method = "lm", se = TRUE) +
  theme_minimal() +
  scale_x_continuous(transform = "sqrt") +
  labs(title = "Tensile Loss vs ERW Treatment", x = "ERW Treatment (t/ha)", y = "Tensile Strength Loss")


model <- lm(tensile_loss ~ ERW_trt * Water_type, data = tensile_data)
plot(model, which = 1)

plot(model, which = 2)  # 正态 Q-Q plot of residuals

summary(model)
AIC(model)

# If tensile loss is bounded 0-1
library(betareg)
betareg(tensile_loss ~ ERW_trt * Water_type, data = tensile_data)

# Or Gamma if right-skewed
glm<- glm(tensile_loss ~ ERW_trt * Water_type, data= tensile_data, family=Gamma(link = "log"))
summary(glm)




###------------plot graph------------


library(ggplot2)

# Create prediction data
pred_data <- expand.grid(
  ERW_trt = seq(0, 100, length.out = 100),
  Water_type = c("Ground", "River")
)

# Get predictions with confidence intervals
predictions <- predict(model, newdata = pred_data, 
                       type = "response", se.fit = TRUE)

# Add predictions and confidence intervals to pred_data
pred_data$fit <- predictions$fit
pred_data$se <- predictions$se.fit

# Calculate 95% confidence intervals
pred_data$lower <- pred_data$fit - 1.96 * pred_data$se
pred_data$upper <- pred_data$fit + 1.96 * pred_data$se

# Create the plot - RESET aesthetics in geom_ribbon
ggplot() +
  # Add confidence intervals - with explicit aesthetics
  geom_ribbon(data = pred_data, 
              aes(x = ERW_trt, ymin = lower, ymax = upper, fill = Water_type), 
              alpha = 0.3) +
  # Add prediction lines
  geom_line(data = pred_data, 
            aes(x = ERW_trt, y = fit, color = Water_type), 
            size = 1) +
  # Add original data points (use whichever variable name is correct)
  geom_point(data = tensile_data, 
             aes(x = ERW_trt, y = tensile_loss, color = Water_type), 
             size = 2, alpha = 0.7) +
  scale_x_continuous(transform = "sqrt") +
  # Customize
  scale_color_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
  scale_fill_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
  labs(x = "ERW Treatment (t/ha)", 
       y = "Tensile Strength Loss",
       title = "Cotton Strip Tensile Strength Loss vs ERW Treatment (with 95% CI)",
  caption = "Shaded areas represent 95% confidence intervals. X-axis is square root transformed.") +
  theme_minimal()
summary(model)


# Create the plot - RESET aesthetics in geom_ribbon
ggplot() +
  # Add confidence intervals - with explicit aesthetics
  geom_ribbon(data = pred_data, 
              aes(x = ERW_trt, ymin = lower, ymax = upper, fill = Water_type), 
              alpha = 0.3) +
  # Add prediction lines
  geom_line(data = pred_data, 
            aes(x = ERW_trt, y = fit, color = Water_type), 
            size = 1) +
  # Add original data points
  geom_point(data = tensile_data, 
             aes(x = ERW_trt, y = tensile_loss, color = Water_type), 
             size = 2, alpha = 0.7) +
  scale_x_continuous(transform = "sqrt") +
  # Customize
  scale_color_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
  scale_fill_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2")) +
  labs(x = "ERW Treatment (t/ha)", 
       y = expression("Tensile Strength Loss (% day"^"-1"*")"),  # 修正这里
       title = "Cotton Strip Tensile Strength Loss vs ERW Treatment (with 95% CI)",
       caption = "Shaded areas represent 95% confidence intervals. X-axis is square root transformed.") +
  theme_minimal()

# 把summary放在外面
summary(model)



#-------to add the formula on the plot------------------------------------
# See all coefficients
coef(model)

# See detailed summary with significance
summary(model)
# Create the equation text for your plot
eq_ground <- "Ground: y = 0.000073x + 0.134"
eq_river <- "River: y = 0.000314x + 0.117"
eq_ground
eq_river
