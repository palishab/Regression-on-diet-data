# Install and load required libraries
if (!require(ggplot2)) install.packages("ggplot2")
library(ggplot2)

# Set the working directory (update this path)
setwd("C:/MBAn/Fall B/557-Causal Inference through Experimentation/hw3")

# Load the data
data <- read.csv("data_diet.csv")

# Add a column for weight loss
data$weight_loss <- data$weight_pre - data$weight_post

# Summarize average weight loss by treatment group
summary_by_treatment <- aggregate(weight_loss ~ treat, data = data, mean)
print(summary_by_treatment)

# Simple regression model (no blocks or covariates)
model_simple <- lm(weight_loss ~ treat, data = data)
summary(model_simple)

# Regression model with block fixed effects (gender and state)
model_block <- lm(weight_loss ~ treat + female + state, data = data)
summary(model_block)

# Extended regression model with age and pre-weight
model_extended <- lm(weight_loss ~ treat + female + state + age + weight_pre, data = data)
summary(model_extended)

# Compare ATE (Average Treatment Effect) between models
ate_simple <- summary(model_simple)$coefficients["treat", "Estimate"]
ate_block <- summary(model_block)$coefficients["treat", "Estimate"]
ate_extended <- summary(model_extended)$coefficients["treat", "Estimate"]

cat("ATE (Simple Model):", ate_simple, "\n")
cat("ATE (Block Model):", ate_block, "\n")
cat("ATE (Extended Model):", ate_extended, "\n")

# Visualize weight loss by treatment group
ggplot(data, aes(x = as.factor(treat), y = weight_loss)) +
  geom_boxplot() +
  labs(x = "Treatment Group", y = "Weight Loss", title = "Weight Loss by Treatment Group")

# Save the updated dataset
write.csv(data, "data_diet_updated.csv", row.names = FALSE)

model_block <- lm(weight_loss ~ treat + female + state, data = data)
summary(model_block)

