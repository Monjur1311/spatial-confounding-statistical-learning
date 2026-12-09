# 02 semiparametric
linear <- lm(
  earny4 ~ age + educ,
  data = df
)

quadratic <- lm(
  earny4 ~ age + I(age^2) + educ,
  data = df
)

cubic <- lm(
  earny4 ~ age + I(age^2) + I(age^3) + educ,
  data = df
)

summary(linear)
summary(quadratic)
summary(cubic)

age_grid <- data.frame(
  age = seq(
    min(df$age),
    max(df$age),
    length.out = 200
  ),
  educ = mean(df$educ)
)

plot(
  df$age,
  df$earny4,
  pch = 19,
  col = rgb(0, 0, 0, 0.1),
  xlab = "Age",
  ylab = "Fourth-year earnings",
  main = "Linear vs Polynomial Regression"
)

lines(
  age_grid$age,
  predict(linear, age_grid),
  col = "blue",
  lwd = 3
)

lines(
  age_grid$age,
  predict(quadratic, age_grid),
  col = "red",
  lwd = 3
)

lines(
  age_grid$age,
  predict(cubic, age_grid),
  col = "darkgreen",
  lwd = 3
)

legend(
  "topleft",
  legend = c("Linear", "Quadratic", "Cubic"),
  col = c("blue", "red", "darkgreen"),
  lwd = 3
)
df$age_spline <- pmax(0, df$age - 20)

spline_model <- lm(
  earny4 ~ age + age_spline + educ,
  data = df
)

summary(spline_model)
b <- coef(spline_model)

before_20 <- b["age"]

after_20 <- b["age"] + b["age_spline"]

print(before_20)
print(after_20)



library(mgcv)

gam_model <- gam(
  earny4 ~ educ + s(age, k = 5),
  data = df,
  method = "REML"
)

summary(gam_model)
plot(
  gam_model,
  shade = TRUE,
  se = TRUE,
  main = "Smooth Effect of Age on Earnings"
)
linear_train <- lm(
  earny4 ~ age + educ,
  data = train
)

quadratic_train <- lm(
  earny4 ~ age + I(age^2) + educ,
  data = train
)

gam_train <- gam(
  earny4 ~ educ + s(age, k = 5),
  data = train,
  method = "REML"
)

pred_linear <- predict(linear_train, test)

pred_quadratic <- predict(quadratic_train, test)

pred_gam <- predict(gam_train, test)

results2 <- data.frame(
  Model = c("Linear", "Quadratic", "GAM"),
  
  MSE = c(
    mean((test$earny4 - pred_linear)^2),
    mean((test$earny4 - pred_quadratic)^2),
    mean((test$earny4 - pred_gam)^2)
  )
)

results2$RMSE <- sqrt(results2$MSE)

results2$R2 <- 1 - results2$MSE /
  mean((test$earny4 - mean(test$earny4))^2)

print(results2)
summary(linear)

summary(quadratic)

summary(spline_model)

summary(gam_model)

print(results2)

age <- c(24, 18, 18, 17, 21)

educ <- c(12, 8, 10, 10, 12)

Y <- c(265.1883, 216.8358, 11.8560,
       18.2964, 221.1477)

# Design matrix
Z <- cbind(1, educ, age,
           pmax(0, age - 20))

# Penalty matrix
S <- diag(c(0, 0, 0, 1))

# Smoothing parameter
lambda <- 10

# Hat matrix
H <- Z %*%
  solve(t(Z) %*% Z + lambda*S) %*%
  t(Z)

print(H)

library(mgcv)

gam_model <- gam(
  earny4 ~ educ + s(age, k = 5),
  data = df,
  method = "REML"
)

summary(gam_model)

gam_model$sp
# Diagonal elements
diag(H)

# Total EDF
EDF <- sum(diag(H))

print(EDF)

# EDF of the age function
smooth_EDF <- EDF - 2

print(smooth_EDF)
gam_model$sp
gam_model$sig2
summary(gam_model)$s.table
gam.vcomp(gam_model)
gam_low <- gam(
  earny4 ~ educ + s(age, k = 5),
  data = df,
  sp = 0.01
)

gam_medium <- gam(
  earny4 ~ educ + s(age, k = 5),
  data = df,
  sp = 10
)



gam_high <- gam(
  earny4 ~ educ + s(age, k = 5),
  data = df,
  sp = 10000
)

data.frame(
  Model = c("Low lambda",
            "Medium lambda",
            "High lambda",
            "REML"),
  
  Lambda = c(0.01, 10, 10000,
             gam_model$sp[1]),
  
  EDF = c(
    summary(gam_low)$s.table[1, 1],
    summary(gam_medium)$s.table[1, 1],
    summary(gam_high)$s.table[1, 1],
    summary(gam_model)$s.table[1, 1]
  )
)

par(mfrow = c(2, 2))

plot(gam_low,
     main = "Low lambda",
     ylim = c(-80, 100))

plot(gam_medium,
     main = "Medium lambda",
     ylim = c(-80, 100))

plot(gam_high,
     main = "High lambda",
     ylim = c(-80, 100))

plot(gam_model,
     main = "REML",
     ylim = c(-80, 100))

par(mfrow = c(1, 1))

gam.check(gam_model)
length(unique(df$age))
gam_model$sp

gam_model$sig2

gam_model$edf

gam.vcomp(gam_model)

gam.check(gam_model)

write.csv(results2, "outputs/tables/02_semiparametric_results2.csv", row.names = FALSE)

