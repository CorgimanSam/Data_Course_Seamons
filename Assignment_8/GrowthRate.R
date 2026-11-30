library(ggplot2)


############################################################
# 2. IMPORT AND PREPARE DATA
############################################################

# Select your CSV file
data <- read.csv("mushroom_growth.csv")

# View the first few rows
head(data)

# Examine the structure of the dataset
str(data)

# Check for missing values
colSums(is.na(data))

# Remove rows containing missing values
data <- na.omit(data)

# Make sure GrowthRate is numeric
data$GrowthRate <- as.numeric(data$GrowthRate)

# Identify numeric independent variables
predictors <- names(data)[sapply(data, is.numeric)]

# Remove GrowthRate from the predictor list
predictors <- setdiff(predictors, "GrowthRate")

# Check that predictors are available
if (length(predictors) < 1) {
  stop("At least one numeric independent variable is required.")
}

# Display the predictors being used
print(predictors)


############################################################
# 3. EXPLORE RELATIONSHIPS BETWEEN VARIABLES
############################################################

# Histogram of GrowthRate
hist(data$GrowthRate,
     main = "Distribution of Growth Rate",
     xlab = "Growth Rate",
     col = "lightblue",
     border = "black")

# Create scatterplots for each numeric predictor
for (variable in predictors) {
  
  plot(data[[variable]], data$GrowthRate,
       main = paste("Growth Rate vs.", variable),
       xlab = variable,
       ylab = "Growth Rate",
       pch = 19,
       col = "blue")
  
  # Add a linear trend line
  abline(lm(GrowthRate ~ data[[variable]]), col = "red", lwd = 2)
}

# Create a correlation matrix
correlation_matrix <- cor(
  data[, c("GrowthRate", predictors)]
)

print(correlation_matrix)


############################################################
# 4. DIVIDE DATA INTO TRAINING AND TESTING SETS
############################################################

# Set seed so results are reproducible
set.seed(123)

# Randomly select 80% of the observations for training
sample_rows <- sample(
  1:nrow(data),
  size = floor(0.80 * nrow(data))
)

training_data <- data[sample_rows, ]

testing_data <- data[-sample_rows, ]

# Check the number of observations
nrow(training_data)
nrow(testing_data)


############################################################
# 5. CREATE FOUR REGRESSION MODELS
############################################################

# Select the first two predictors
x1 <- predictors[1]

# Model 1: Simple linear regression
model1 <- lm(
  as.formula(paste("GrowthRate ~", x1)),
  data = training_data
)


# Model 2: Multiple linear regression
# Uses all numeric independent variables

model2 <- lm(
  as.formula(
    paste("GrowthRate ~", paste(predictors, collapse = " + "))
  ),
  data = training_data
)


# Model 3: Polynomial regression
# Includes a squared term for the first predictor

model3 <- lm(
  as.formula(
    paste(
      "GrowthRate ~",
      paste(predictors, collapse = " + "),
      "+ I(", x1, "^2)"
    )
  ),
  data = training_data
)


# Model 4: Interaction regression
# Examines whether the relationship between two predictors
# influences GrowthRate

if (length(predictors) >= 2) {
  
  x2 <- predictors[2]
  
  model4 <- lm(
    as.formula(
      paste(
        "GrowthRate ~",
        paste(predictors, collapse = " + "),
        "+", x1, ":", x2
      )
    ),
    data = training_data
  )
  
} else {
  
  # If only one predictor exists, use a cubic model instead
  
  model4 <- lm(
    as.formula(
      paste(
        "GrowthRate ~",
        x1,
        "+ I(", x1, "^2) + I(", x1, "^3)"
      )
    ),
    data = training_data
  )
}


############################################################
# 6. CALCULATE MEAN SQUARED ERROR (MSE)
############################################################

# Predict GrowthRate using the testing dataset

prediction1 <- predict(model1, newdata = testing_data)
prediction2 <- predict(model2, newdata = testing_data)
prediction3 <- predict(model3, newdata = testing_data)
prediction4 <- predict(model4, newdata = testing_data)


# Function to calculate Mean Squared Error

calculate_mse <- function(actual, predicted) {
  
  mean((actual - predicted)^2)
  
}


# Calculate MSE for each model

mse1 <- calculate_mse(testing_data$GrowthRate, prediction1)

mse2 <- calculate_mse(testing_data$GrowthRate, prediction2)

mse3 <- calculate_mse(testing_data$GrowthRate, prediction3)

mse4 <- calculate_mse(testing_data$GrowthRate, prediction4)


############################################################
# 7. COMPARE MODELS AND SELECT THE BEST MODEL
############################################################

# Create a table comparing model performance

model_comparison <- data.frame(
  Model = c(
    "Model 1: Simple Linear",
    "Model 2: Multiple Linear",
    "Model 3: Polynomial",
    "Model 4: Interaction"
  ),
  
  MSE = c(mse1, mse2, mse3, mse4)
)

# Display MSE results
print(model_comparison)

# Identify the model with the lowest MSE
best_model_number <- which.min(model_comparison$MSE)

# Select the best model
models <- list(model1, model2, model3, model4)

best_model <- models[[best_model_number]]

# Display the best model
cat("\nBest Model:",
    model_comparison$Model[best_model_number], "\n")

cat("Lowest MSE:",
    model_comparison$MSE[best_model_number], "\n")


############################################################
# 8. EXAMINE THE BEST MODEL
############################################################

# Display regression results
summary(best_model)

# Display model coefficients
coef(best_model)


############################################################
# 9. CREATE HYPOTHETICAL VALUES FOR PREDICTIONS
############################################################

# Create a hypothetical observation using the mean values
# of the independent variables

new_data <- as.data.frame(
  lapply(training_data[predictors], mean)
)

# Increase the first predictor by one standard deviation
new_data[[x1]] <- new_data[[x1]] +
  sd(training_data[[x1]])

# Display the hypothetical independent variable values
print(new_data)


############################################################
# 10. GENERATE PREDICTIONS
############################################################

# Predict GrowthRate using the best model

new_prediction <- predict(
  best_model,
  newdata = new_data,
  interval = "prediction"
)

# Display predicted GrowthRate and prediction interval
print(new_prediction)

# Combine hypothetical values with predicted GrowthRate
prediction_results <- cbind(
  new_data,
  Predicted_GrowthRate = new_prediction[, "fit"]
)

print(prediction_results)


############################################################
# 11. PLOT PREDICTIONS ALONGSIDE REAL DATA
############################################################

# Create a dataset containing real observations

real_plot_data <- data.frame(
  Predictor = testing_data[[x1]],
  GrowthRate = testing_data$GrowthRate,
  Type = "Real Data"
)

# Create a dataset containing the hypothetical prediction

predicted_plot_data <- data.frame(
  Predictor = new_data[[x1]],
  GrowthRate = new_prediction[1, "fit"],
  Type = "Predicted Data"
)

# Combine both datasets

combined_data <- rbind(
  real_plot_data,
  predicted_plot_data
)

# Plot real observations and hypothetical prediction

ggplot(combined_data,
       aes(x = Predictor,
           y = GrowthRate,
           color = Type)) +
  
  geom_point(size = 3) +
  
  geom_smooth(
    data = real_plot_data,
    aes(x = Predictor, y = GrowthRate),
    method = "lm",
    se = TRUE,
    color = "black"
  ) +
  
  labs(
    title = "Real vs. Predicted Growth Rate",
    x = x1,
    y = "Growth Rate",
    color = "Observation Type"
  ) +
  
  theme_minimal()


############################################################
# 12. SAVE RESULTS
############################################################

# Save model comparison table
write.csv(
  model_comparison,
  "GrowthRate_Model_Comparison.csv",
  row.names = FALSE
)

# Save hypothetical predictions
write.csv(
  prediction_results,
  "GrowthRate_Predictions.csv",
  row.names = FALSE
)