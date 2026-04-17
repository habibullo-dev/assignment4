# Assignment 4
# Simulating data and building multiple regression models

set.seed(123)

# 1. Simulate data
n <- 120   # at least 100 observations

x1 <- runif(n, min = 1000, max = 10000)      # Income (USD)
x2 <- sample(1:6, n, replace = TRUE)         # Household members
x3 <- sample(c(0, 1), n, replace = TRUE)     # University degree: 0 = No, 1 = Yes

# Error terms
e1 <- rnorm(n, mean = 0, sd = 500)
e2 <- rnorm(n, mean = 0, sd = 500)
e3 <- rnorm(n, mean = 0, sd = 500)

# 2. Create dependent variables
# Model 1: Income (+), Household size (+), Degree (-)
Y1 <- 2000 + 0.6 * x1 + 500 * x2 - 800 * x3 + e1

# Model 2: Income (-), Household size (+), Degree (+)
Y2 <- 12000 - 0.4 * x1 + 700 * x2 + 1500 * x3 + e2

# Model 3: Income (+), Household size (-), Degree (+)
Y3 <- 1500 + 0.5 * x1 - 600 * x2 + 1000 * x3 + e3

# 3. Combine into one dataset
data <- data.frame(x1, x2, x3, Y1, Y2, Y3)

# View first rows
head(data)

# 4. Build regression models
model1 <- lm(Y1 ~ x1 + x2 + x3, data = data)
model2 <- lm(Y2 ~ x1 + x2 + x3, data = data)
model3 <- lm(Y3 ~ x1 + x2 + x3, data = data)

# 5. Show model summaries
summary(model1)
summary(model2)
summary(model3)

# 6. Plots
par(mfrow = c(3, 3))

# ----- Y1 -----
plot(data$x1, data$Y1,
     main = "Income vs Y1",
     xlab = "Income (x1)",
     ylab = "Y1")
abline(lm(Y1 ~ x1, data = data), col = "red", lwd = 2)

plot(data$x2, data$Y1,
     main = "Household Size vs Y1",
     xlab = "Household Members (x2)",
     ylab = "Y1")
abline(lm(Y1 ~ x2, data = data), col = "blue", lwd = 2)

boxplot(Y1 ~ x3, data = data,
        main = "Degree vs Y1",
        xlab = "University Degree (x3)",
        ylab = "Y1",
        names = c("No", "Yes"))

# ----- Y2 -----
plot(data$x1, data$Y2,
     main = "Income vs Y2",
     xlab = "Income (x1)",
     ylab = "Y2")
abline(lm(Y2 ~ x1, data = data), col = "red", lwd = 2)

plot(data$x2, data$Y2,
     main = "Household Size vs Y2",
     xlab = "Household Members (x2)",
     ylab = "Y2")
abline(lm(Y2 ~ x2, data = data), col = "blue", lwd = 2)

boxplot(Y2 ~ x3, data = data,
        main = "Degree vs Y2",
        xlab = "University Degree (x3)",
        ylab = "Y2",
        names = c("No", "Yes"))

# ----- Y3 -----
plot(data$x1, data$Y3,
     main = "Income vs Y3",
     xlab = "Income (x1)",
     ylab = "Y3")
abline(lm(Y3 ~ x1, data = data), col = "red", lwd = 2)

plot(data$x2, data$Y3,
     main = "Household Size vs Y3",
     xlab = "Household Members (x2)",
     ylab = "Y3")
abline(lm(Y3 ~ x2, data = data), col = "blue", lwd = 2)

boxplot(Y3 ~ x3, data = data,
        main = "Degree vs Y3",
        xlab = "University Degree (x3)",
        ylab = "Y3",
        names = c("No", "Yes"))