#Multiple Linear Regression
#1. mtcars dataset

#built in data
data(mtcars)
head(mtcars)
str(mtcars)

#model the MLR
model <- lm(mpg ~ hp + wt + cyl, data = mtcars)
#invesitigate the properties of the model
summary(model)


#split data into train and test sets
data.train<- mtcars[1:22,]
data.test<- mtcars[23:32,]
#modelling
relation <-lm(mpg ~ hp +wt+cyl, data = data.train)
summary(relation)
# Prediction
a <- data.frame(hp = data.test$hp, wt = data.test$wt, cyl = data.test$cyl)
result <- predict(relation, a)
print(round(result, digits = 2))

mape <- mean(abs((data.test$mpg - result)/ data.test$mpg )*100)
paste("The error - MAPE is: ", round(mape,digit=2),"%")



#Class Activity
# Create dataset
experience <- c(1,2,3,4,5,6,7,8,9,10)
salary <- c(2500,2700,3000,3400,3900,4400,5000,5600,6200,6900)

df <- data.frame(experience, salary)

# Split data into training (70%) and testing (30%) sets
# Randomly select row indices for training
train_indices <- sample(1:nrow(df), size = 0.7 * nrow(df))

train_data <- df[train_indices, ]
test_data <- df[-train_indices, ]

# Apply the lm() function
relation <- lm(salary ~ experience, data = train_data)
print(relation)

# Prediction
a <- data.frame(x = test_data$experience)
colnames(a) <- "experience"

result <- predict(relation, a)
print(result)

# Plot
plot(test_data$experience,
     test_data$salary,
     col = "red",
     pch = 16,
     xlab = "Experience (Years)",
     ylab = "Monthly Salary")

abline(lm(salary ~ experience, data = train_data), col="blue")








