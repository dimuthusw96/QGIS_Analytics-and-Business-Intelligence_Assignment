# Load necessary libraries
library(ggplot2)
library(dplyr)
library(broom) # For tidying model outputs
library(car)   # For multicollinearity check (VIF)

# 1. Load Data
df <- read.csv("C:/Users/dimut/Downloads/ABI-CIS6008-SEP-2025-Dataset/Question-(a)/HOTELS_2025.csv")

# 2. Build the Multiple Linear Regression Model
# We predict Revenue based on all key operational metrics
model <- lm(Revenue ~ RoomsAvailable + OccupancyRate + ADR + 
              MarketingSpend + StaffCount + GuestSatisfactionScore + LoyaltyMembers, 
            data = df)

# 3. Print Model Summary (Coefficients, R-Squared, P-Values)
summary(model)

# 4. Check for Multicollinearity (Variance Inflation Factor)
# This checks if independent variables are too correlated with each other
vif(model)

# 5. Visualization: Actual vs. Predicted Revenue
# Create a dataframe of predictions
predictions <- data.frame(
  Actual = df$Revenue,
  Predicted = predict(model)
)

ggplot(predictions, aes(x = Actual, y = Predicted)) +
  geom_point(color = "blue", alpha = 0.6) +
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
  theme_minimal() +
  labs(title = "Model Accuracy: Actual vs. Predicted Revenue",
       subtitle = "Points on the dashed line represent perfect prediction",
       x = "Actual Revenue ($)",
       y = "Predicted Revenue ($)")

# 6. Visualization: Feature Importance (Coefficient Plot)
# We tidy the model data to plot coefficients
tidy_model <- tidy(model) %>%
  filter(term != "(Intercept)") %>%
  arrange(desc(abs(estimate)))

ggplot(tidy_model, aes(x = reorder(term, estimate), y = estimate, fill = estimate > 0)) +
  geom_bar(stat = "identity") +
  coord_flip() + # Flip to horizontal bars
  theme_minimal() +
  labs(title = "Impact of Variables on Revenue (Coefficients)",
       x = "Variable",
       y = "Coefficient Estimate") +
  theme(legend.position = "none")

# 7. Visualization: Residuals Plot (Model Diagnostics)
# Checks if the error (residuals) is random. Patterns here suggest a bad model.
ggplot(model, aes(.fitted, .resid)) +
  geom_point() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  theme_minimal() +
  labs(title = "Residuals vs Fitted Values",
       subtitle = "Random scatter indicates a healthy model",
       x = "Fitted Values",
       y = "Residuals")

