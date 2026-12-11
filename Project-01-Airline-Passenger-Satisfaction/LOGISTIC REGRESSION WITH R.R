#########PART 1: SETUP##################
getwd()
setwd("C:\\Users\\ALI ASIF\\Documents\\MY DOCUMENTS\\DATA ANALYSIS TOOLS\\PGD DSBA\\DATASET HQ")


# Load necessary library
library(readxl)

# Load Excel file
file_path <- "Airline Passenger Satisfaction SELECTED COLUMNS.xlsx"
sheet_name <- "Sheet1"  

# Read Excel file into a dataframe
df <- read_excel(file_path, sheet = sheet_name)

######################PART 2: LOAD FEATURE AND TARGET COLUMNS#########
colnames(df)


# Specify the columns you want to select
selected_columns <- c("Flight Distance", "Departure Delay in Minutes", "Arrival Delay in Minutes", "AgeofPassenger", "Rating Binary")

# Subset dataframe to include only the selected columns
df_subset <- df[, selected_columns]
df_subset

################PART 3 Fit a logistic regression model################

# `Rating Binary` is the binary outcome variable, and others are predictors

model <- glm(`Rating Binary` ~ ., data = df_subset, family = binomial)

##################PART 4 GET RESULTS##################################
# Display the statistical summary of the model
summary(model)

# Predict probabilities
predicted_probs <- predict(model, type = "response")

# Convert probabilities to binary outcome using a threshold (0.5 here)
predicted_classes <- ifelse(predicted_probs > 0.5, 1, 0)

# Confusion matrix
confusion_matrix <- table(Actual = df_subset$`Rating Binary`, Predicted = predicted_classes)

# Calculate sensitivity, specificity, and overall accuracy
sensitivity <- confusion_matrix[2, 2] / (confusion_matrix[2, 1] + confusion_matrix[2, 2])
specificity <- confusion_matrix[1, 1] / (confusion_matrix[1, 1] + confusion_matrix[1, 2])
accuracy <- sum(diag(confusion_matrix)) / sum(confusion_matrix)

#############PART 5 Print results##################################

print(paste("Sensitivity: ", sensitivity))
print(paste("Specificity: ", specificity))
print(paste("Accuracy: ", accuracy))

#############PART 6 VISUALIZE THE CONFUSION MATRIX###################

# Load necessary library
library(ggplot2)
library(reshape2)

# Convert confusion matrix to long format for ggplot
confusion_matrix_melted <- melt(confusion_matrix)

names(confusion_matrix_melted)


ggplot(data = confusion_matrix_melted, aes(x = Predicted, y = Actual, fill = value)) +
  geom_tile() +
  geom_text(aes(label = value), color = "white", size = 8) +
  scale_fill_gradient(low = "blue", high = "red") +
  labs(x = "Predicted", y = "Actual", fill = "Count") +
  theme_minimal() +
  theme(
    axis.text.x = element_text(size = 12),  # Adjust x-axis text size
    axis.text.y = element_text(size = 12),  # Adjust y-axis text size
    plot.title = element_text(size = 14),  # Adjust title text size, if any
    legend.text = element_text(size = 12)   # Adjust legend text size
  )


###############THE END###########################################