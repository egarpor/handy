
## -----------------------------------------------------------------------------
## Name: 02-lm-i.R
## Description: Script for Chapter 2 of "Predictive Modeling"
## Link: https://egarpor.github.io/PM-UC3M/
## License: https://creativecommons.org/licenses/by-nc-nd/4.0/
## Author: Eduardo García-Portugués
## Version: 6.2.0
## -----------------------------------------------------------------------------

## ----lscheck-1----------------------------------------------------------------
# Generates 50 points: N(0, 1) predictor and N(0, 0.5^2) error
set.seed(34567)
x <- rnorm(n = 50)
eps <- rnorm(n = 50, sd = 0.5)

# Responses
y_lin <- -0.5 + 1.5 * x + eps
y_qua <- -0.5 + 1.5 * x^2 + eps
y_exp <- -0.5 + 1.5 * 2^x + eps

# Data
least_squares <- data.frame(x = x, y_lin = y_lin, y_qua = y_qua, y_exp = y_exp)

## ----lscheck-2, fig.cap = '(ref:lscheck-2-title)'-----------------------------
# Call lm
lm(y_lin ~ x, data = least_squares)
lm(y_qua ~ x, data = least_squares)
lm(y_exp ~ x, data = least_squares)

# The lm object
mod <- lm(y_lin ~ x, data = least_squares)
mod

# We can produce a plot with the linear fit easily
plot(x, y_lin)
abline(coef = mod$coefficients, col = 2)

# Access coefficients with $coefficients
mod$coefficients

# Compute the minimized RSS
sum((y_lin - mod$coefficients[1] - mod$coefficients[2] * x)^2)
sum(mod$residuals^2)

# mod is a list of objects whose names are
names(mod)

## ----lmcov--------------------------------------------------------------------
# Covariance
Sxy <- cov(x, y_lin)

# Variance
Sx2 <- var(x)

# Coefficients
beta1 <- Sxy / Sx2
beta0 <- mean(y_lin) - beta1 * mean(x)
c(beta0, beta1)

# Output from lm
mod <- lm(y_lin ~ x, data = least_squares)
mod$coefficients

## ----wintab-1, eval = FALSE---------------------------------------------------
# # Read data
# wine <- read.table(file = "wine.csv", header = TRUE, sep = ",")

## ----wintab-2, fig.margin = FALSE, fig.fullwidth = TRUE, out.width = .tex_web('85%', '100%'), fig.cap = '(ref:wintab-2-title)'----
# Numerical -- marginal distributions
summary(wine)

# Graphical -- pairwise relations with linear and "smooth" regressions
car::scatterplotMatrix(wine, col = 1, regLine = list(col = 2),
                       smooth = list(col.smooth = 4, col.spread = 4))

## ----wintab-3-----------------------------------------------------------------
# Set row names to Year -- useful for outlier identification
row.names(wine) <- wine$Year
wine$Year <- NULL

## ----pred---------------------------------------------------------------------
# Price ~ AGST
mod_agst <- lm(Price ~ AGST, data = wine)

# Summary of the model
summary(mod_agst)

# The summary is also an object
sum_mod_agst <- summary(mod_agst)
names(sum_mod_agst)

# R^2
sum_mod_agst$r.squared

## ----mods, echo = FALSE-------------------------------------------------------
mod_france_pop <- lm(Price ~ FrancePop, data = wine)
mod_age <- lm(Price ~ Age, data = wine)
mod_winter_rain <- lm(Price ~ WinterRain, data = wine)
mod_harvest_rain <- lm(Price ~ HarvestRain, data = wine)

## ----lscheck3d-1, echo = FALSE------------------------------------------------
# Generates 50 points from a N(0, 1): predictors and error
set.seed(34567) # Fixes the seed for the random generator
x1 <- rnorm(50)
x2 <- rnorm(50)
x3 <- x1 + rnorm(50, sd = 0.05) # Make variables dependent
eps <- rnorm(50)

# Responses
y_lin <- -0.5 + 0.5 * x1 + 0.5 * x2 + eps
y_qua <- -0.5 + x1^2 + 0.5 * x2 + eps
y_exp <- -0.5 + 0.5 * exp(x2) + x3 + eps

# Data
least_squares_3D <- data.frame(x1 = x1, x2 = x2, x3 = x3, y_lin = y_lin,
                               y_qua = y_qua, y_exp = y_exp)

## ----lscheck3d-2, eval = FALSE------------------------------------------------
# load(file = "least_squares_3D.RData")

## ----ls3dcheck-3--------------------------------------------------------------
# Output from lm
mod <- lm(y_lin ~ x1 + x2, data = least_squares_3D)
mod$coefficients

# Matrix X
X <- cbind(1, least_squares_3D$x1, least_squares_3D$x2)

# Vector Y
Y <- least_squares_3D$y_lin

# Coefficients
beta <- solve(t(X) %*% X) %*% t(X) %*% Y
# %*% multiplies matrices
# solve() computes the inverse of a matrix
# t() transposes a matrix
beta

## ----fitres, eval = FALSE-----------------------------------------------------
# # Fitted values
# mod$fitted.values
# 
# # Residuals
# mod$residuals

## ----datamarg-----------------------------------------------------------------
set.seed(212542)
n <- 100
x1 <- rnorm(n, sd = 2)
x2 <- rnorm(n, mean = x1, sd = 3)
y <- 1 + 2 * x1 - x2 + rnorm(n, sd = 1)
data <- data.frame(x1 = x1, x2 = x2, y = y)

## ----case1-1------------------------------------------------------------------
# Regression on all the predictors
mod_wine1 <- lm(Price ~ Age + AGST + FrancePop + HarvestRain + WinterRain,
                data = wine)

# A shortcut
mod_wine1 <- lm(Price ~ ., data = wine)
mod_wine1

# Summary
summary(mod_wine1)

## ----case1-2------------------------------------------------------------------
# Fit
mod_wine1 <- lm(Price ~ ., data = wine)

# Summary
sum_mod_wine1 <- summary(mod_wine1)
sum_mod_wine1

# Contains the estimation of sigma ("Residual standard error")
sum_mod_wine1$sigma

# Which is the same as
sqrt(sum(mod_wine1$residuals^2) / mod_wine1$df.residual)

## ----case1-3------------------------------------------------------------------
mod_wine2 <- lm(Price ~ . - FrancePop, data = wine)
summary(mod_wine2)

## ----case1-4------------------------------------------------------------------
car::compareCoefs(mod_wine1, mod_wine2)

## ----case1-5------------------------------------------------------------------
# Fit a new model
mod_wine3 <- lm(Price ~ Age + WinterRain, data = wine)
summary(mod_wine3)

# Confidence intervals at 95%
# CI: (lwr, upr)
confint(mod_wine3)

# Confidence intervals at other levels
confint(mod_wine3, level = 0.90)
confint(mod_wine3, level = 0.99)

# Compare with previous models
confint(mod_wine1)
confint(mod_wine2)
confint(mod_wine3)

## ----case1-5b-----------------------------------------------------------------
# By default, scale centers (subtracts the mean) and scales (divides by the
# standard deviation) the columns of a matrix
wine_cen <- data.frame(scale(wine, center = TRUE, scale = FALSE))

# Regression with centered response and predictors
mod_wine3_cen <- lm(Price ~ Age + WinterRain, data = wine_cen)

# Summary
summary(mod_wine3_cen)

## ----case1-6, error = TRUE----------------------------------------------------
try({
# Fit a linear model for the price on WinterRain, HarvestRain, and AGST
mod_wine4 <- lm(Price ~ WinterRain + HarvestRain + AGST, data = wine)
summary(mod_wine4)

# Data for which we want a prediction
# Important! You have to name the column with the predictor's name!
weather <- data.frame(WinterRain = 500, HarvestRain = 123, AGST = 18)
weather_bad <- data.frame(500, 123, 18)

# Prediction of the mean

# Prediction of the mean at 95% -- the defaults
predict(mod_wine4, newdata = weather)
predict(mod_wine4, newdata = weather_bad) # Error

# Prediction of the mean with 95% confidence interval (the default)
# CI: (lwr, upr)
predict(mod_wine4, newdata = weather, interval = "confidence")
predict(mod_wine4, newdata = weather, interval = "confidence", level = 0.95)

# Other levels
predict(mod_wine4, newdata = weather, interval = "confidence", level = 0.90)
predict(mod_wine4, newdata = weather, interval = "confidence", level = 0.99)

# Prediction of the response

# Prediction of the mean at 95% -- the defaults
predict(mod_wine4, newdata = weather)

# Prediction of the response with 95% confidence interval
# CI: (lwr, upr)
predict(mod_wine4, newdata = weather, interval = "prediction")
predict(mod_wine4, newdata = weather, interval = "prediction", level = 0.95)

# Other levels
predict(mod_wine4, newdata = weather, interval = "prediction", level = 0.90)
predict(mod_wine4, newdata = weather, interval = "prediction", level = 0.99)

# Predictions for several values
weather2 <- data.frame(WinterRain = c(500, 200), HarvestRain = c(123, 200),
                       AGST = c(17, 18))
predict(mod_wine4, newdata = weather2, interval = "prediction")
})

## ----simpleAnova--------------------------------------------------------------
# This function computes the simplified anova from a linear model
simple_anova <- function(object, ...) {

  # Compute anova table
  tab <- anova(object, ...)

  # Obtain number of predictors
  p <- nrow(tab) - 1

  # Add predictors row
  predictors_row <- colSums(tab[1:p, 1:2])
  predictors_row <- c(predictors_row, predictors_row[2] / predictors_row[1])

  # F-quantities
  Fval <- predictors_row[3] / tab[p + 1, 3]
  pval <- pf(Fval, df1 = p, df2 = tab$Df[p + 1], lower.tail = FALSE)
  predictors_row <- c(predictors_row, Fval, pval)

  # Simplified table
  tab <- rbind(predictors_row, tab[p + 1, ])
  row.names(tab)[1] <- "Predictors"
  return(tab)

}

## ----case1-7------------------------------------------------------------------
# Models
mod_wine1 <- lm(Price ~ ., data = wine)
mod_wine2 <- lm(Price ~ . - FrancePop, data = wine)

# Simplified table
simple_anova(mod_wine1)
simple_anova(mod_wine2)
# The null hypothesis of no linear dependence is emphatically rejected in
# both models

# R's ANOVA table -- warning this is not what we saw in lessons
anova(mod_wine1)

## ----R2bad-1, fig.cap = '(ref:R2bad-1-title)'---------------------------------
# Simple linear model

# Create data that:
# 1) does not follow a linear model
# 2) the error is heteroscedastic
x <- seq(0.15, 1, l = 100)
set.seed(123456)
eps <- rnorm(n = 100, sd = 0.25 * x^2)
y <- 1 - 2 * x * (1 + 0.25 * sin(4 * pi * x)) + eps

# Great R^2!?
reg <- lm(y ~ x)
summary(reg)

# scatterplot is a quick alternative to
# plot(x, y)
# abline(coef = reg$coef, col = 3)

# But prediction is obviously problematic
car::scatterplot(y ~ x, col = 1, regLine = list(col = 2), smooth = FALSE)

## ----R2bad-2------------------------------------------------------------------
# Multiple linear model

# Create data that:
# 1) does not follow a linear model
# 2) the error is heteroscedastic
x1 <- seq(0.15, 1, l = 100)
set.seed(123456)
x2 <- runif(100, -3, 3)
eps <- rnorm(n = 100, sd = 0.25 * x1^2)
y <- 1 - 3 * x1 * (1 + 0.25 * sin(4 * pi * x1)) + 0.25 * cos(x2) + eps

# Great R^2!?
reg <- lm(y ~ x1 + x2)
summary(reg)

## ----R2bad-4, eval = knitr:::is_html_output()---------------------------------
# But prediction is obviously problematic
car::scatter3d(y ~ x1 + x2, fit = "linear")
rgl::rglwidget()

## ----R2bad-3, eval = FALSE----------------------------------------------------
# # Generate data
# p <- 198
# p0 <- 10
# n <- 200
# set.seed(3456732)
# beta <- c(rep(c(-1, 1), length.out = p0), rep(0, p - p0))
# X <- matrix(rnorm(n * p), nrow = n, ncol = p)
# Y <- 1 + drop(X %*% beta + rnorm(n, sd = 3))
# data <- data.frame(y = Y, x = X)
# 
# # Regression on the ten meaningful predictors
# summary(lm(y ~ ., data = data[, 1:(p0 + 1)]))
# 
# # Adding 20 "garbage" variables
# # R^2 increases and adjusted R^2 decreases
# summary(lm(y ~ X[, 1:(p0 + 20)], data = data))

## ----R2Adjneg-----------------------------------------------------------------
# Three independent variables
set.seed(234599)
x1 <- rnorm(100)
x2 <- rnorm(100)
y <- 1 + rnorm(100)

# Negative adjusted R^2
summary(lm(y ~ x1 + x2))

## ----R2danger-2---------------------------------------------------------------
# Model with intercept
mod1 <- lm(Sepal.Length ~ Petal.Width, data = iris)
mod1

# Model without intercept
mod0 <- lm(Sepal.Length ~ 0 + Petal.Width, data = iris)
mod0

# Recall the different way of obtaining the estimators
X1 <- cbind(1, iris$Petal.Width)
X0 <- cbind(iris$Petal.Width) # No column of ones!
Y <- iris$Sepal.Length
beta_hat1 <- solve(crossprod(X1)) %*% t(X1) %*% Y
beta_hat0 <- solve(crossprod(X0)) %*% t(X0) %*% Y
beta_hat1
beta_hat0

# Summaries: higher R^2 for the model with no intercept!?
summary(mod1)
summary(mod0)

# Wait a moment... let's see the actual fit
plot(Sepal.Length ~ Petal.Width, data = iris)
abline(mod1, col = 2) # Obviously, much better
abline(mod0, col = 3)

# Compute the R^2 manually for mod1
SSE1 <- sum(mod1$residuals^2)
SST1 <- sum((mod1$model$Sepal.Length - mean(mod1$model$Sepal.Length))^2)
1 - SSE1 / SST1

# Compute the R^2 manually for mod0
SSE0 <- sum(mod0$residuals^2)
SST0 <- sum((mod0$model$Sepal.Length - mean(mod0$model$Sepal.Length))^2)
1 - SSE0 / SST0
# It is negative!

# Recall that the mean of the residuals is not zero!
mean(mod0$residuals)

# What summary really returns if there is no intercept
n <- nrow(iris)
p <- 1
r0 <- 1 - sum(mod0$residuals^2) / sum(mod0$model$Sepal.Length^2)
r0_adj <- 1 - sum(mod0$residuals^2) / sum(mod0$model$Sepal.Length^2) *
  n / (n - p)
r0
r0_adj

# What if we centered the data previously?
iris_cen <- data.frame(scale(iris[, -5], center = TRUE, scale = FALSE))
mod_cen1 <- lm(Sepal.Length ~ Petal.Width, data = iris_cen)
mod_cen0 <- lm(Sepal.Length ~ 0 + Petal.Width, data = iris_cen)

# No problem, "correct" R^2
summary(mod_cen1)
summary(mod_cen0)

# But only if we center predictor and response...
summary(lm(iris$Sepal.Length ~ 0 + iris_cen$Petal.Width))

## ----case1-8------------------------------------------------------------------
# Fit models
mod_wine1 <- lm(Price ~ ., data = wine)
mod_wine2 <- lm(Price ~ . - FrancePop, data = wine)
mod_wine3 <- lm(Price ~ Age + WinterRain, data = wine)

# Summaries
summary(mod_wine1)
summary(mod_wine2)
summary(mod_wine3)

