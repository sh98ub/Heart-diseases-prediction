
install.packages("lattice")
install.packages("caret")
install.packages("class")
install.packages("rpart")
install.packages("ggplot2")
install.packages("rpart.plot")

# Load Libraries
library(lattice)
library(caret)
library(class)          # K-Nearest Neighbors
library(rpart)          # Decision Trees
library(ggplot2)        # For plots and graphs
library(rpart.plot)     # For decision tree visualization

# Load and Prepare Data
setwd("C:/Users/Shubham/Downloads")
heart_data <- read.csv("heart.csv")

# Check structure and summary
str(heart_data)
summary(heart_data)

# Convert target variable to factor
heart_data$target <- factor(heart_data$target, levels = c(0, 1))

# Splitting the data into training and testing sets
set.seed(123)
trainIndex <- sample(seq_len(nrow(heart_data)), size = 0.7 * nrow(heart_data))
trainData <- heart_data[trainIndex, ]
testData <- heart_data[-trainIndex, ]

# Train Logistic Regression Model
logistic_model <- glm(target ~ ., data = trainData, family = binomial)

# Train K-Nearest Neighbors Model
train_features <- scale(trainData[, -ncol(trainData)]) # Scale features
test_features <- scale(testData[, -ncol(testData)])
train_labels <- trainData$target

knn_predictions <- knn(train = train_features, test = test_features, cl = train_labels, k = 5)

# Train Decision Tree Model
decision_tree_model <- rpart(target ~ ., data = trainData, method = "class")

# Function to Evaluate Models and Plot Confusion Matrix
evaluate_model <- function(model, testData, model_name, knn = FALSE) {
  # Ensure knn is properly checked as a logical value
  if (isTRUE(knn)) {
    predictions <- model
  } else {
    predictions <- predict(model, testData, type = ifelse(model_name == "Logistic Regression", "response", "class"))
    if (model_name == "Logistic Regression") {
      predictions <- ifelse(predictions > 0.5, 1, 0)  # Convert probabilities to binary
    }
    predictions <- as.factor(predictions)
  }
  
  # Confusion Matrix
  conf_matrix <- table(Predicted = predictions, Actual = testData$target)
  print(conf_matrix)
  
  accuracy <- mean(predictions == testData$target) * 100
  accuracy <- round(accuracy, 2)
  
  cat("Model:", model_name, "Accuracy:", accuracy, "%\n")
  
  # Prepare Data for Confusion Matrix Plot
  conf_matrix_df <- as.data.frame(as.table(conf_matrix))  # Convert table to data frame
  
  # Plot Confusion Matrix
  p <- ggplot(conf_matrix_df, aes(x = Actual, y = Predicted, fill = Freq)) +
    geom_tile(color = "white") +
    geom_text(aes(label = Freq), color = "black", size = 5) +
    scale_fill_gradient(low = "white", high = "blue") +
    labs(
      title = paste("Confusion Matrix -", model_name),
      x = "Actual",
      y = "Predicted"
    ) +
    theme_minimal()
  
  print(p)  # Display the plot
  
  return(accuracy)
}

# Function to Visualize Predictions for Logistic Regression and KNN
visualize_predictions <- function(testData, predictions, model_name) {
  visualization_data <- cbind(testData, Predicted = as.numeric(predictions))
  
  p <- ggplot(visualization_data, aes(x = age, y = trestbps, color = as.factor(Predicted))) +
    geom_point(alpha = 0.7, size = 3) +
    labs(
      title = paste("Prediction Visualization -", model_name),
      x = "Age",
      y = "Resting Blood Pressure (trestbps)",
      color = "Predicted Class"
    ) +
    theme_minimal()
  
  print(p)
}

# Evaluate and Plot for Each Model
logistic_acc <- evaluate_model(logistic_model, testData, "Logistic Regression")
visualize_predictions(testData, ifelse(predict(logistic_model, testData, type = "response") > 0.5, 1, 0), "Logistic Regression")

knn_acc <- evaluate_model(knn_predictions, testData, "KNN", knn = TRUE)
visualize_predictions(testData, knn_predictions, "KNN")

decision_tree_acc <- evaluate_model(decision_tree_model, testData, "Decision Tree")
rpart.plot(decision_tree_model, main = "Decision Tree Visualization")


# Compare Accuracy
accuracy_df <- data.frame(
  Model = c("Logistic Regression", "KNN", "Decision Tree"),
  Accuracy = c(logistic_acc, knn_acc, decision_tree_acc)
)

# Print Accuracy Comparison
print(accuracy_df)

# Plot Accuracy Comparison
ggplot(accuracy_df, aes(x = Model, y = Accuracy, fill = Model)) +
  geom_bar(stat = "identity") +
  ylim(0, 100) +
  ggtitle("Model Accuracy Comparison") +
  xlab("Classification Model") +
  ylab("Accuracy (%)") +
  geom_text(aes(label = paste(Accuracy, "%")), vjust = -0.5, size = 5) +
  theme_minimal()

# Visualize Decision Tree


