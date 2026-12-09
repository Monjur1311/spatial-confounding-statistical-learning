# 03 bayesian
# Original Job Corps observations

age <- c(24, 18, 18, 17, 21)

Y <- c(265.1883, 216.8358, 11.8560,
       18.2964, 221.1477)

# Step 1: Center the variables

x <- age - mean(age)
y <- Y - mean(Y)

# Step 2: OLS coefficient

A <- sum(x^2)
D <- sum(x*y)

beta_OLS <- D/A

# Step 3: Prior parameters

mu0 <- 0
tau2 <- 100

# Assumed residual variance

sigma2 <- 10000

# Step 4: Posterior variance

V_post <- 1/(1/tau2 + A/sigma2)

# Step 5: Posterior mean

mu_post <- V_post * (mu0/tau2 + D/sigma2)

# Step 6: Posterior standard deviation

SD_post <- sqrt(V_post)

# Step 7: Credible interval

lower <- mu_post - 1.96*SD_post
upper <- mu_post + 1.96*SD_post

# Step 8: Ridge coefficient

lambda <- sigma2/tau2

beta_Ridge <- D/(A + lambda)

# Step 9: Compare results

data.frame(
  OLS = beta_OLS,
  Prior_mean = mu0,
  Posterior_mean = mu_post,
  Posterior_variance = V_post,
  Posterior_SD = SD_post,
  Lower = lower,
  Upper = upper,
  Ridge = beta_Ridge
)

b <- seq(-60, 100, length.out = 1000)

prior <- dnorm(
  b,
  mean = mu0,
  sd = sqrt(tau2)
)

likelihood <- dnorm(
  b,
  mean = beta_OLS,
  sd = sqrt(sigma2/A)
)

posterior <- dnorm(
  b,
  mean = mu_post,
  sd = SD_post
)

plot(b, prior,
     type = "l",
     col = "blue",
     lwd = 2,
     ylim = c(0, max(prior, likelihood, posterior)),
     xlab = "Regression coefficient",
     ylab = "Density",
     main = "Bayesian Job Corps Regression")

lines(b, likelihood,
      col = "orange", lwd = 2)

lines(b, posterior,
      col = "darkgreen", lwd = 2)

legend("topright",
       legend = c("Prior", "Likelihood", "Posterior"),
       col = c("blue", "orange", "darkgreen"),
       lwd = 2)

# Original Job Corps observations

age <- c(24, 18, 18, 17, 21)
educ <- c(12, 8, 10, 10, 12)

Y <- c(265.1883, 216.8358, 11.8560,
       18.2964, 221.1477)

# Step 1: Center the variables

X <- cbind(
  age - mean(age),
  educ - mean(educ)
)

y <- Y - mean(Y)

# Step 2: Prior mean vector

mu0 <- matrix(c(0, 0), ncol = 1)

# Step 3: Prior covariance matrix

V0 <- diag(c(100, 100))

# Step 4: Residual variance

sigma2 <- 10000

# Step 5: Matrix multiplication

XtX <- t(X) %*% X
XtY <- t(X) %*% y

print(XtX)
print(XtY)

# Step 6: Prior precision

prior_precision <- solve(V0)

# Step 7: Likelihood precision

likelihood_precision <- XtX / sigma2

# Step 8: Posterior covariance

V_post <- solve(
  prior_precision + likelihood_precision
)

print(V_post)

# Step 9: Posterior mean

mu_post <- V_post %*% (
  prior_precision %*% mu0 +
    XtY / sigma2
)

print(mu_post)

# Step 10: Posterior standard deviation

SD_post <- sqrt(diag(V_post))

# Step 11: Credible intervals

lower <- mu_post - 1.96 * SD_post
upper <- mu_post + 1.96 * SD_post

# Step 12: OLS and Ridge

beta_OLS <- solve(XtX, XtY)

lambda <- sigma2 / 100

beta_Ridge <- solve(
  XtX + lambda * diag(2),
  XtY
)

# Step 13: Recover intercept

beta0 <- mean(Y) -
  mu_post[1] * mean(age) -
  mu_post[2] * mean(educ)

# Step 14: Results

data.frame(
  Variable = c("Age", "Education"),
  OLS = as.vector(beta_OLS),
  Ridge = as.vector(beta_Ridge),
  Bayesian = as.vector(mu_post),
  Posterior_SD = SD_post,
  Lower = as.vector(lower),
  Upper = as.vector(upper)
)

print(beta0)

library(MASS)

set.seed(123)

samples <- mvrnorm(
  n = 10000,
  mu = as.vector(mu_post),
  Sigma = V_post
)

colnames(samples) <- c("Age", "Education")

head(samples)
colMeans(samples)
cov(samples)
apply(samples, 2, quantile,
      probs = c(0.025, 0.975))
# Probability that age coefficient is positive

mean(samples[, "Age"] > 0)

# Probability that education coefficient is positive

mean(samples[, "Education"] > 0)

# Probability that both are positive

mean(
  samples[, "Age"] > 0 &
    samples[, "Education"] > 0
)
plot(
  samples[, "Age"],
  samples[, "Education"],
  pch = 16,
  cex = 0.4,
  col = rgb(0, 0, 1, 0.1),
  xlab = "Age coefficient",
  ylab = "Education coefficient",
  main = "Joint Posterior Distribution"
)

abline(h = 0, v = 0, lty = 2)

points(
  mu_post[1],
  mu_post[2],
  col = "red",
  pch = 19,
  cex = 2
)
# Both coefficients positive
mean(samples[, "Age"] > 0 &
       samples[, "Education"] > 0)

# Age positive, education negative
mean(samples[, "Age"] > 0 &
       samples[, "Education"] < 0)

# Age negative, education positive
mean(samples[, "Age"] < 0 &
       samples[, "Education"] > 0)

# Both coefficients negative
mean(samples[, "Age"] < 0 &
       samples[, "Education"] < 0)
mean(samples[, "Age"] > 0)

mean(samples[, "Education"] > 0)

# Generate the ellipse

angle <- seq(0, 2*pi, length.out = 200)

circle <- rbind(cos(angle), sin(angle))

ellipse <- t(
  sqrt(qchisq(0.95, df = 2)) *
    t(chol(V_post)) %*% circle
)

ellipse <- sweep(
  ellipse, 2, as.vector(mu_post), "+"
)

# Add ellipse to your existing plot

lines(ellipse[, 1],
      ellipse[, 2],
      col = "darkgreen",
      lwd = 3)


