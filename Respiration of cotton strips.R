setwd("~/Desktop/ERW+CIC/ERW project")


#------------------------Respirtation rate with ERW trt and water type （two factors)-------------------
model1 <- lm(Respiration_rate ~ ERW_treatment + Water_type + ERW_treatment:Water_type, data = ERW_dataset)
summary(model1)
library(ggplot2)


ggplot(ERW_dataset, aes(x = ERW_treatment, y = Respiration_rate, color = Water_type)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  theme_minimal() +
  labs(title = "Microbial respiration vs ERW & Water type")

library(ggplot2)

ggplot(ERW_dataset, aes(x = ERW_treatment, y = Respiration_rate)) +
  geom_point(aes(color = Water_type)) +
  geom_smooth(method = "lm", se = TRUE, color = "black") +
  facet_wrap(~ Water_type) +
  theme_minimal() +
  labs(title = "Respiration rate vs ERW (separated by water type)",
       x = "ERW treatment (t/ha)",
       y = "Respiration rate (mg/L/hour)")

--------------end-----------------------------------------------------
  
#--------respiration rate with erw trt on different type of water (seperately)----
unique(ERW_dataset$Water_type)

# Groundwater 模型
model_ground <- lm(Respiration_rate ~ ERW_treatment,
                   data = subset(ERW_dataset, Water_type == "Ground"))
summary(model_ground)

# River 模型
model_river <- lm(Respiration_rate ~ ERW_treatment,
                  data = subset(ERW_dataset, Water_type == "River"))
summary(model_river)



#--------the relationship between respiration and leafpack degradation----
cor(ERW_dataset$Respiration_rate, ERW_dataset$Leaf_degradation_rate)

cor.test(ERW_dataset$Respiration_rate, ERW_dataset$Leaf_degradation_rate)

lm(Leaf_degradation_rate ~ Respiration_rate + ERW_treatment + Water_type, data = ERW_dataset)
summary(lm(Leaf_degradation_rate ~ Respiration_rate + ERW_treatment + Water_type, data = ERW_dataset))



#----------------degradation rate with erw trt and water type-------------------------------

model2 <- lm(Leaf_degradation_rate ~ ERW_treatment + Water_type + ERW_treatment:Water_type, data = ERW_dataset)
summary(model2)



#---------------respiration plot------------------#
ggplot(ERW_dataset2, aes(x = ERW_trt, y = `Respiration(N)`, color = Water_type, fill = Water_type)) +
  geom_point(size = 2, alpha = 0.7) +
  scale_color_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2"),
                     name = "Water Type") +
  scale_fill_manual(values = c("Ground" = "#E69F00", "River" = "#0072B2"),
                    name = "Water Type") +
  scale_x_continuous(transform = "sqrt") +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    x = expression("ERW treatment (t/ha)"),
    y = expression(atop("Normalised Respiration Rate", paste("(mg O"[2], " L"^{-1}, " h"^{-1}, " g"^{-1}, " cotton)")))
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.title = element_blank(),
    plot.title = element_text(hjust = 0.5)
  )
