# Load libraries
library(ggplot2)
library(readr)
library(dplyr)
library(corrplot)

# 1. Load the dataset
# Make sure the file is in your working directory
data <- read_csv("C:/Users/dimut/Downloads/ABI-CIS6008-SEP-2025-Dataset/Question-(a)/HOTELS_2025.csv")

# Set the Quality Rank as a Factor with specific order for better plotting
data$HotelQualityRank <- factor(data$HotelQualityRank, 
                                levels = c("Low", "Medium", "High"))

# -------------------------------------------------------
# Visualization 1: Scatter Plot (Marketing Spend vs Revenue)
# -------------------------------------------------------
ggplot(data, aes(x = MarketingSpend, y = Revenue, color = HotelQualityRank)) +
  geom_point(alpha = 0.7, size = 2) +
  theme_minimal() +
  labs(title = "Impact of Marketing Spend on Revenue",
       subtitle = "Colored by Hotel Quality Rank",
       x = "Marketing Spend ($)",
       y = "Monthly Revenue ($)") +
  scale_color_brewer(palette = "Set1")

# -------------------------------------------------------
# Visualization 2: Box Plot (Revenue by Quality Rank)
# -------------------------------------------------------
ggplot(data, aes(x = HotelQualityRank, y = Revenue, fill = HotelQualityRank)) +
  geom_boxplot() +
  theme_minimal() +
  labs(title = "Revenue Distribution by Hotel Quality",
       x = "Quality Rank",
       y = "Monthly Revenue ($)") +
  scale_fill_brewer(palette = "Pastel1")

# -------------------------------------------------------
# Visualization 3: Correlation Heatmap
# -------------------------------------------------------
# Select only numeric columns
numeric_data <- data %>% select_if(is.numeric)

# Calculate correlation matrix
cor_matrix <- cor(numeric_data)

# Plot heatmap
corrplot(cor_matrix, 
         method = "color", 
         type = "upper", 
         order = "hclust", 
         addCoef.col = "black", # Add numbers
         tl.col = "black",      # Text label color
         tl.srt = 45,           # Text label rotation
         title = "Correlation Matrix of Hotel Metrics",
         mar = c(0,0,1,0))

# -------------------------------------------------------
# Visualization 4: Capacity vs Revenue with Trend Line
# -------------------------------------------------------
ggplot(data, aes(x = RoomsAvailable, y = Revenue)) +
  geom_point(color = "steelblue", alpha = 0.6) +
  geom_smooth(method = "lm", color = "darkred", se = FALSE) + # Adds a linear regression line
  theme_minimal() +
  labs(title = "Relationship: Room Capacity vs. Revenue",
       x = "Number of Rooms Available",
       y = "Monthly Revenue ($)")
# -------------------------------------------------------
# Visualization 5: ADR vs. Occupancy Rate (Pricing Strategy)
# -------------------------------------------------------
ggplot(data, aes(x = ADR, y = OccupancyRate, color = HotelQualityRank)) +
  geom_point(size = 2.5, alpha = 0.7) +
  theme_minimal() +
  labs(title = "Trade-off: ADR (Price) vs. Occupancy Rate",
       subtitle = "High Quality hotels sustain both high price and high demand",
       x = "Average Daily Rate (ADR $)",
       y = "Occupancy Rate (0-1)") +
  scale_color_viridis_d() # Uses a colorblind-friendly palette

# -------------------------------------------------------
# Visualization 6: Guest Satisfaction vs. Revenue
# -------------------------------------------------------
ggplot(data, aes(x = GuestSatisfactionScore, y = Revenue)) +
  geom_point(color = "darkgreen", alpha = 0.5) +
  geom_smooth(method = "lm", color = "black", linetype = "dashed") +
  theme_minimal() +
  labs(title = "Impact of Guest Satisfaction on Revenue",
       x = "Guest Satisfaction Score (1-10)",
       y = "Monthly Revenue ($)")

# -------------------------------------------------------
# Visualization 7: Loyalty Members vs. Occupancy (Bubble Plot)
# -------------------------------------------------------
ggplot(data, aes(x = LoyaltyMembers, y = OccupancyRate, size = Revenue, color = HotelQualityRank)) +
  geom_point(alpha = 0.6) +
  theme_minimal() +
  labs(title = "Loyalty Program Impact on Occupancy",
       subtitle = "Bubble size indicates Revenue",
       x = "Number of Loyalty Members",
       y = "Occupancy Rate") +
  scale_size_continuous(range = c(1, 10)) + # Adjust bubble sizes
  guides(size = "none") # Hide the size legend for cleaner look

# -------------------------------------------------------
# Visualization 8: Staffing Levels vs. Guest Satisfaction
# -------------------------------------------------------
# Create bins for Staff Count to make the boxplot
data$StaffGroup <- cut(data$StaffCount, 
                       breaks = c(0, 20, 40, 60, 100), 
                       labels = c("Low (0-20)", "Medium (21-40)", "High (41-60)", "Very High (60+)"))

ggplot(data, aes(x = StaffGroup, y = GuestSatisfactionScore, fill = StaffGroup)) +
  geom_boxplot() +
  theme_minimal() +
  labs(title = "Does Higher Staffing Improve Satisfaction?",
       x = "Staff Count Range",
       y = "Guest Satisfaction Score") +
  scale_fill_brewer(palette = "Blues") +
  theme(legend.position = "none") # Hide legend as x-axis labels are sufficient

