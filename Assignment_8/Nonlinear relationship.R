library(ggplot2)
nonlinear_relationship <- read.csv("non_linear_relationship.csv")
# Create a third-degree polynomial model
mod3 <- lm(response ~ predictor +
             I(predictor^2) +
             I(predictor^3),
           data = nonlinear_relationship)

# Display model results
summary(mod3)

# Plot the original data and model
ggplot(nonlinear_relationship, aes(x = predictor, y = response)) +
  geom_point() +
  geom_line(aes(y= predictor), color = "red",
            linewidth = 1) +
  labs(
    title = "Third-Degree Polynomial Regression",
    x = "Predictor",
    y = "Response"
  ) +
  theme_minimal()

# Check model residuals
par(mfrow = c(2, 2))
plot(mod3)

# Cubic model
mod3 <- lm(response ~ predictor +
             I(predictor^2) +
             I(predictor^3), data = nonlinear_relationship)

mod3_Summary <- summary(mod3)
mod3_Summary$r.squared
# Calculate RMSE for the model
RMSE <- function(model) {
  sqrt(mean(residuals(model)^2))
}

RMSE(mod3)