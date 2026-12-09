# 04 spatial dependence
# Unemployment rates
Y <- c(2, 4, 8, 10)

# Spatial weights matrix
W <- matrix(c(
  0, 1, 0, 0,
  1, 0, 1, 0,
  0, 1, 0, 1,
  0, 0, 1, 0
), nrow = 4, byrow = TRUE)

# Center the variable
z <- Y - mean(Y)

# Number of observations
n <- length(Y)

# Sum of spatial weights
S0 <- sum(W)

# Numerator
numerator <- t(z) %*% W %*% z

# Denominator
denominator <- sum(z^2)

# Moran's I
I <- (n / S0) * (numerator / denominator)

print(I)


library(spdep)
data(oldcol, package = "spdep")
coords <- as.matrix(COL.OLD[, c("X", "Y")])

head(COL.OLD)

summary(COL.OLD)
W <- nb2listw(COL.nb, style = "W")
moran.test(COL.OLD$CRIME, W)


moran.plot(
  COL.OLD$CRIME,
  W,
  xlab = "Crime rate",
  ylab = "Spatially lagged crime rate",
  main = "Moran Scatter Plot"
)

ols_model <- lm(
  CRIME ~ INC + HOVAL,
  data = COL.OLD
)

summary(ols_model)

lm.morantest(ols_model, W)

location <- c(0, 1, 5, 10)

# Distance matrix
D <- as.matrix(dist(location))

# Spatial parameters
sigma2 <- 100
phi <- 5

# Spatial covariance matrix
Sigma <- sigma2 * exp(-D / phi)

round(Sigma, 2)

library(MASS)

set.seed(123)

# Generate 100 spatial locations
s <- seq(0, 20, length.out = 100)

# Distance matrix
D <- as.matrix(dist(s))

# Covariance parameters
sigma2 <- 100
phi <- 5

# Spatial covariance matrix
Sigma <- sigma2 * exp(-D / phi)

# Generate five spatial functions
f <- mvrnorm(
  n = 5,
  mu = rep(0, 100),
  Sigma = Sigma
)

# Plot
matplot(
  s, t(f),
  type = "l",
  lty = 1,
  lwd = 2,
  xlab = "Spatial location",
  ylab = "Spatial effect",
  main = "Gaussian Process"
)

abline(h = 0, lty = 2)


