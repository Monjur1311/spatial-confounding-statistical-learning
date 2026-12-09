# 01 regularization
jcdata <- read.csv("data/dataJC.csv")


names(jcdata)

dim(jcdata)
# Number of rows and columns
dim(jcdata)

# Variable names
names(jcdata)

# First six observations
head(jcdata)

# Data structure
str(jcdata)

# Descriptive statistics
summary(jcdata)

# Missing values
colSums(is.na(jcdata))
df <- jcdata[, c(
  "earny4",
  "assignment",
  "female",
  "age",
  "white",
  "black",
  "hispanic",
  "educ",
  "educmis",
  "geddegree",
  "hsdegree",
  "english",
  "cohabmarried",
  "haschild",
  "everwkd",
  "mwearn",
  "hhsize",
  "hhsizemis",
  "educmum",
  "educmummis",
  "educdad",
  "educdadmis",
  "welfarechild",
  "welfarechildmis",
  "health",
  "healthmis",
  "smoke",
  "smokemis",
  "alcohol",
  "alcoholmis"
)]

dim(df)

summary(df)
summary(df$earny4)

mean(df$earny4)


hist(
  df$earny4,
  breaks = 50,
  col = "steelblue",
  main = "Distribution of Fourth-Year Earnings",
  xlab = "Earnings"
)
ols <- lm(earny4 ~ ., data = df)

summary(ols)
round(cor(df), 2)

library(car)

vif(ols)

library(corrplot)

corrplot(
  cor(df),
  method = "color",
  type = "upper",
  tl.cex = 0.6
)

set.seed(123)

df <- na.omit(df)

train_id <- sample(
  seq_len(nrow(df)),
  size = floor(0.8 * nrow(df))
)

train <- df[train_id, ]
test <- df[-train_id, ]

X <- model.matrix(earny4 ~ ., data = df)[, -1]
Y <- df$earny4

X_train <- X[train_id, ]
Y_train <- Y[train_id]

X_test <- X[-train_id, ]
Y_test <- Y[-train_id]

dim(train)
dim(test)

ols_train <- lm(earny4 ~ ., data = train)


library(glmnet)

set.seed(123)

foldid <- sample(
  rep(1:10, length.out = length(Y_train))
)

ridge <- cv.glmnet(
  X_train,
  Y_train,
  alpha = 0,
  foldid = foldid
)

ridge$lambda.min

coef(ridge, s = "lambda.min")

plot(ridge)

lasso <- cv.glmnet(
  X_train,
  Y_train,
  alpha = 1,
  foldid = foldid
)

lasso$lambda.min

coef(lasso, s = "lambda.min")

plot(lasso)

elastic <- cv.glmnet(
  X_train,
  Y_train,
  alpha = 0.5,
  foldid = foldid
)

elastic$lambda.min

coef(elastic, s = "lambda.min")

plot(elastic)

cv_results <- data.frame(
  Model = c("Ridge", "Lasso", "Elastic Net"),
  
  Lambda = c(
    ridge$lambda.min,
    lasso$lambda.min,
    elastic$lambda.min
  ),
  
  CV_MSE = c(
    min(ridge$cvm),
    min(lasso$cvm),
    min(elastic$cvm)
  )
)

print(cv_results)
pred_ols <- predict(
  ols_train,
  newdata = test
)

pred_ridge <- predict(
  ridge,
  newx = X_test,
  s = "lambda.min"
)

pred_lasso <- predict(
  lasso,
  newx = X_test,
  s = "lambda.min"
)

pred_elastic <- predict(
  elastic,
  newx = X_test,
  s = "lambda.min"
)
MSE <- function(y, pred) {
  mean((y - pred)^2)
}

RMSE <- function(y, pred) {
  sqrt(mean((y - pred)^2))
}

R2 <- function(y, pred) {
  1 - sum((y - pred)^2) /
    sum((y - mean(y))^2)
}
results <- data.frame(
  
  Model = c(
    "OLS", "Ridge", "Lasso", "Elastic Net"
  ),
  
  MSE = c(
    MSE(Y_test, pred_ols),
    MSE(Y_test, pred_ridge),
    MSE(Y_test, pred_lasso),
    MSE(Y_test, pred_elastic)
  ),
  
  RMSE = c(
    RMSE(Y_test, pred_ols),
    RMSE(Y_test, pred_ridge),
    RMSE(Y_test, pred_lasso),
    RMSE(Y_test, pred_elastic)
  ),
  
  R_squared = c(
    R2(Y_test, pred_ols),
    R2(Y_test, pred_ridge),
    R2(Y_test, pred_lasso),
    R2(Y_test, pred_elastic)
  )
)

print(results)

comparison <- data.frame(
  Variable = names(coef(ols_train)),
  
  OLS = as.numeric(coef(ols_train)),
  
  Ridge = as.numeric(
    coef(ridge, s = "lambda.min")
  ),
  
  Lasso = as.numeric(
    coef(lasso, s = "lambda.min")
  ),
  
  Elastic_Net = as.numeric(
    coef(elastic, s = "lambda.min")
  )
)

print(comparison)

subset(
  comparison,
  Lasso == 0 & Variable != "(Intercept)"
)

results[which.min(results$RMSE), ]
vif(ols)

print(cv_results)

print(results)

print(comparison)
write.csv(results, "outputs/tables/01_regularization_results.csv", row.names = FALSE)

write.csv(cv_results, "outputs/tables/01_regularization_cv_results.csv", row.names = FALSE)

write.csv(comparison, "outputs/tables/01_regularization_comparison.csv", row.names = FALSE)

