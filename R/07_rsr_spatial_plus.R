# 07 rsr spatial plus
library(mgcv)
if (!exists("sim_data")) source("R/06_spatial_confounding.R")
ols <- lm(Y ~ X, data = sim_data)

spatial <- gam(
  Y ~ X + s(coord_x, coord_y, k = 40),
  data = sim_data,
  method = "REML"
)

oracle <- lm(Y ~ X + f, data = sim_data)


library(mgcv)

sm <- smoothCon(
  s(coord_x, coord_y, k = 40),
  data = sim_data,
  absorb.cons = TRUE
)[[1]]

B <- sm$X
S <- sm$S[[1]]


Xmat <- model.matrix(
  ~ X,
  data = sim_data
)



B_rsr <- qr.resid(qr(Xmat), B)
round(t(Xmat) %*% B_rsr, 8)

Z <- cbind(Xmat, B_rsr)

p <- ncol(Xmat)
q <- ncol(B_rsr)

P <- matrix(0, p + q, p + q)

P[(p + 1):(p + q),
  (p + 1):(p + q)] <- S

lambda <- spatial$sp[1]

gamma_rsr <- solve(
  crossprod(Z) + lambda * P,
  crossprod(Z, sim_data$Y)
)

beta_rsr <- gamma_rsr[2]

beta_rsr
coef(ols)["X"]

x_model <- gam(
  X ~ s(coord_x, coord_y, k = 40),
  data = sim_data,
  method = "REML"
)

summary(x_model)


sim_data$X_res <- residuals(x_model)
spatial_plus <- gam(
  Y ~ X_res +
    s(coord_x, coord_y, k = 40),
  data = sim_data,
  method = "REML"
)

summary(spatial_plus)

coef(spatial_plus)["X_res"]

results <- data.frame(
  Model = c(
    "OLS",
    "Spatial GAM",
    "RSR",
    "Spatial+",
    "Oracle"
  ),
  
  Beta = c(
    coef(ols)["X"],
    coef(spatial)["X"],
    beta_rsr,
    coef(spatial_plus)["X_res"],
    coef(oracle)["X"]
  )
)

results$True_Beta <- -2

results$Error <- results$Beta + 2

results$Absolute_Error <- abs(results$Error)

print(results)

barplot(
  results$Beta,
  names.arg = results$Model,
  col = c("grey", "orange", "purple",
          "darkgreen", "steelblue"),
  ylim = c(min(results$Beta, -2) - 0.3, 0),
  ylab = "Estimated coefficient",
  main = "Spatial Confounding: Model Comparison"
)

abline(
  h = -2,
  col = "red",
  lwd = 2,
  lty = 2
)

stopifnot(isTRUE(all.equal(unname(beta_rsr), unname(coef(ols)["X"]), tolerance = 1e-7)))

write.csv(results, "outputs/tables/07_rsr_spatial_plus_results.csv", row.names = FALSE)

