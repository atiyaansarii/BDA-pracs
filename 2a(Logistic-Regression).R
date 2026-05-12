# Load dataset
college <- read.csv("https://raw.githubusercontent.com/csquared/udacity-dlnd/master/nn/binary.csv")

head(college)
nrow(college)

# Install & load package
install.packages("caTools")
library(caTools)

# Split data
split <- sample.split(college, SplitRatio = 0.75)
split

training_reg <- subset(college, split == "TRUE")
test_reg <- subset(college, split == "FALSE")

# Train model
fit_logistic_model <- glm(admit ~ .,
                          data = training_reg,
                          family = "binomial")

# Predict
predict_reg <- predict(fit_logistic_model,
                       test_reg,
                       type = "response")

predict_reg

# Visualization (graphs will appear)
cdplot(as.factor(admit) ~ gpa, data = college)
cdplot(as.factor(admit) ~ gre, data = college)
cdplot(as.factor(admit) ~ rank, data = college)

# Convert probabilities to 0/1
predict_reg <- ifelse(predict_reg > 0.5, 1, 0)
predict_reg

#Evaluating model accuracy 
table(test_reg$admit,predict_reg)