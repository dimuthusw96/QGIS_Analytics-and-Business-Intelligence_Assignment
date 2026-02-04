# ==============================================================================
# LINEAR REGRESSION MODELS FOR HOSPITALITY DATASET (HOTELS_2025)
# ==============================================================================

# 1. SETUP & DATA LOADING
# ------------------------------------------------------------------------------
# Install necessary packages if not already installed
if(!require(readr)) install.packages("readr")
if(!require(ggplot2)) install.packages("ggplot2")
if(!require(car)) install.packages("car")  # For multicollinearity check

library(readr)
library(ggplot2)
library(car)

# Load the dataset
# Ensure HOTELS_2025.csv is in your working directory
data <- read_csv("C:/Users/dimut/Downloads/ABI-CIS6008-SEP-2025-Dataset/Question-(a)/HOTELS_2025.csv")

# ==============================================================================
# MODEL 1: SIMPLE LINEAR REGRESSION (Single Predictor)
# Analysis: How much does Physical Capacity (Rooms) determine Revenue?
# ==============================================================================

# Build the simple model
simple_model <- lm(Revenue ~ RoomsAvailable, data = data)

# View results
cat("--- Simple Linear Regression Results ---\n")
summary(simple_model)

# Visualize the Simple Regression Line
ggplot(data, aes(x = RoomsAvailable, y = Revenue)) +
  geom_point(color = "steelblue", alpha = 0.6) +
  geom_smooth(method = "lm", color = "red", se = FALSE) +
  labs(title = "Simple Regression: Revenue vs. Rooms Available",
       x = "Rooms Available",
       y = "Monthly Revenue ($)") +
  theme_minimal()

# ==============================================================================
# MODEL 2: MULTIPLE LINEAR REGRESSION (Robust Model)
# Analysis: Impact of Capacity, Price, Occupancy, Marketing, and Service
# ==============================================================================

# Build the robust model with all key variables
# We exclude 'HotelQualityRank' (categorical) because ADR and Occupancy capture it.
multi_model <- lm(Revenue ~ RoomsAvailable + OccupancyRate + ADR + 
                    MarketingSpend + StaffCount + GuestSatisfactionScore + 
                    LoyaltyMembers, 
                  data = data)

# View detailed statistics (Coefficients, R-Squared, P-Values)
cat("\n--- Multiple Linear Regression Results ---\n")
summary(multi_model)

# ==============================================================================
# 3. MODEL DIAGNOSTICS (Assumptions Check)
# ==============================================================================

# A. Multicollinearity Check (Variance Inflation Factor)
# Values > 5 indicate problematic correlation between predictors
cat("\n--- Variance Inflation Factor (VIF) ---\n")
vif(multi_model)

# B. Residual Plots (To check for patterns/bias)
par(mfrow = c(2, 2)) # Split plot area into 4
plot(multi_model)    # Generates 4 standard diagnostic plots
par(mfrow = c(1, 1)) # Reset plot area

# C. Actual vs Predicted Plot (Visualizing Accuracy)
# Create a dataframe with actual and predicted values
results <- data.frame(
  Actual = data$Revenue,
  Predicted = predict(multi_model)
)

# Plot
ggplot(results, aes(x = Actual, y = Predicted)) +
  geom_point(color = "darkgreen", alpha = 0.5) +
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
  labs(title = "Model Accuracy: Actual vs. Predicted Revenue",
       subtitle = "Points on the red line indicate perfect prediction",
       x = "Actual Revenue ($)",
       y = "Predicted Revenue ($)") +
  theme_minimal()

