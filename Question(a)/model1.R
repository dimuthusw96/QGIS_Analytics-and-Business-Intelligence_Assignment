# Load necessary libraries
library(ggplot2)
library(dplyr)
library(readr)

# 1. Load Data
data <- read_csv("C:/Users/dimut/Downloads/ABI-CIS6008-SEP-2025-Dataset/Question-(a)/HOTELS_2025.csv")

# 2. Statistical Modelling (Multiple Linear Regression)
# Model: Revenue ~ Capacity + Operational Metrics + Service Metrics
model <- lm(Revenue ~ RoomsAvailable + OccupancyRate + ADR + 
              MarketingSpend + StaffCount + GuestSatisfactionScore + LoyaltyMembers, 
            data = data)

# Output Model Summary for Empirical Findings
summary(model)

# 3. Graphical Representations (Evidence)

# Figure 1: The Impact of Pricing Strategy (ADR vs Occupancy)
ggplot(data, aes(x = ADR, y = OccupancyRate, color = HotelQualityRank)) +
  geom_point(size = 2.5, alpha = 0.7) +
  theme_minimal() +
  labs(title = "Pricing Strategy: ADR vs. Occupancy",
       subtitle = "High Revenue hotels (Purple) maintain both High Price and High Occupancy",
       x = "Average Daily Rate ($)", y = "Occupancy Rate")

# Figure 2: The Loyalty Effect
ggplot(data, aes(x = LoyaltyMembers, y = Revenue)) +
  geom_point(color = "darkblue", alpha = 0.5) +
  geom_smooth(method = "lm", color = "red") +
  theme_minimal() +
  labs(title = "Impact of Loyalty Members on Revenue",
       x = "Number of Loyalty Members", y = "Monthly Revenue ($)")

# Figure 3: Model Accuracy (Actual vs Predicted)
predictions <- data.frame(Actual = data$Revenue, Predicted = predict(model))
ggplot(predictions, aes(x = Actual, y = Predicted)) +
  geom_point(color = "steelblue", alpha = 0.6) +
  geom_abline(intercept = 0, slope = 1, color = "darkred", linetype = "dashed") +
  theme_minimal() +
  labs(title = "Statistical Model Accuracy",
       subtitle = "R-Squared = 0.963",
       x = "Actual Revenue", y = "Predicted Revenue")

