# 06 spatial confounding
library(mgcv)

set.seed(123)

n <- 400

coord_x <- runif(n, 0, 10)
coord_y <- runif(n, 0, 10)


f <- 3 * sin(coord_x / 2) +
  2 * cos(coord_y / 2)

X <- -0.8 * f + rnorm(n, 0, 1)

cor(X, f)

beta_true <- -2

Y <- 30 + beta_true * X +
  f + rnorm(n, 0, 1)

sim_data <- data.frame(
  Y, X, f, coord_x, coord_y
)

par(mfrow = c(1, 3))

cols <- colorRampPalette(
  c("blue", "white", "red")
)(100)

sp_plot <- function(z, title) {
  plot(
    coord_x, coord_y,
    col = cols[cut(z, 100, labels = FALSE)],
    pch = 19,
    main = title,
    xlab = "Coordinate X",
    ylab = "Coordinate Y"
  )
}

sp_plot(X, "Explanatory variable")
sp_plot(f, "Hidden spatial effect")
sp_plot(Y, "Outcome")

par(mfrow = c(1, 1))

ols <- lm(Y ~ X, data = sim_data)

summary(ols)
spatial <- gam(
  Y ~ X + s(coord_x, coord_y, k = 40),
  data = sim_data,
  method = "REML"
)

summary(spatial)

oracle <- lm(
  Y ~ X + f,
  data = sim_data
)

summary(oracle)

results <- data.frame(
  Model = c("OLS", "Spatial GAM", "Oracle"),
  
  Beta = c(
    coef(ols)["X"],
    coef(spatial)["X"],
    coef(oracle)["X"]
  )
)

results$True_Beta <- beta_true

results$Error <- results$Beta - beta_true

results$Absolute_Error <- abs(results$Error)

print(results)
lambda_values <- c(
  0.001, 0.01, 0.1, 1,
  10, 100, 1000, 10000
)

beta_estimates <- sapply(
  lambda_values,
  function(lam) {
    
    model <- gam(
      Y ~ X + s(coord_x, coord_y, k = 40),
      data = sim_data,
      sp = lam
    )
    
    coef(model)["X"]
  }
)

data.frame(
  Lambda = lambda_values,
  Beta = beta_estimates,
  Error = beta_estimates - beta_true
)

plot(
  lambda_values,
  beta_estimates,
  log = "x",
  ylim = range(c(beta_estimates, beta_true, coef(ols)["X"])),
  type = "b",
  pch = 19,
  xlab = "Smoothing parameter (lambda)",
  ylab = "Estimated beta",
  main = "Regularization and Spatial Confounding"
)

abline(h = beta_true,
       col = "red", lty = 2, lwd = 2)

abline(h = coef(ols)["X"],
       col = "blue", lty = 2)

abline(v = spatial$sp,
       col = "darkgreen", lty = 3)

legend(
  "bottomleft",
  legend = c("True beta", "OLS", "REML lambda"),
  col = c("red", "blue", "darkgreen"),
  lty = c(2, 2, 3)
)

write.csv(results, "outputs/tables/06_spatial_confounding_results.csv", row.names = FALSE)

