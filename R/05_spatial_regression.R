# 05 spatial regression

library(gstat)
library(spdep)

data(oldcol, package = "spdep")
coords <- as.matrix(COL.OLD[, c("X", "Y")])

ols_model <- lm(
  CRIME ~ INC + HOVAL,
  data = COL.OLD
)

sp_data <- data.frame(
  COL.OLD,
  residual = residuals(ols_model),
  coord_x = coords[, 1],
  coord_y = coords[, 2]
)

emp_var <- variogram(
  residual ~ 1,
  locations = ~ coord_x + coord_y,
  data = sp_data
)

print(emp_var)

print(plot(
  emp_var,
  main = "Empirical Variogram of OLS Residuals"
))
fit_var <- fit.variogram(
  emp_var,
  model = vgm(
    psill = 100,
    model = "Exp",
    range = 5,
    nugget = 20
  )
)

print(fit_var)

print(plot(emp_var, fit_var))



library(spdep)
library(spatialreg)
library(mgcv)

data(oldcol, package = "spdep")
coords <- as.matrix(COL.OLD[, c("X", "Y")])

W <- nb2listw(COL.nb, style = "W")

ols_model <- lm(
  CRIME ~ INC + HOVAL,
  data = COL.OLD
)

summary(ols_model)
sar_model <- lagsarlm(
  CRIME ~ INC + HOVAL,
  data = COL.OLD,
  listw = W
)

summary(sar_model)

summary(
  impacts(sar_model, listw = W, R = 1000),
  zstats = TRUE
)

sem_model <- errorsarlm(
  CRIME ~ INC + HOVAL,
  data = COL.OLD,
  listw = W
)

summary(sem_model)
sp_data <- COL.OLD

sp_data$coord_x <- coords[, 1]
sp_data$coord_y <- coords[, 2]

head(sp_data)

spatial_gam <- gam(
  CRIME ~ INC + HOVAL +
    s(coord_x, coord_y, bs = "tp", k = 15),
  data = sp_data,
  method = "REML"
)

summary(spatial_gam)

plot(
  spatial_gam,
  scheme = 2,
  rug = TRUE,
  main = "Estimated Spatial Effect"
)

vis.gam(
  spatial_gam,
  view = c("coord_x", "coord_y"),
  plot.type = "persp",
  theta = 45,
  phi = 30,
  color = "heat"
)

results <- data.frame(
  Model = c("OLS", "SAR", "SEM", "Spatial GAM"),
  
  Income = c(
    coef(ols_model)["INC"],
    coef(sar_model)["INC"],
    coef(sem_model)["INC"],
    coef(spatial_gam)["INC"]
  ),
  
  Housing = c(
    coef(ols_model)["HOVAL"],
    coef(sar_model)["HOVAL"],
    coef(sem_model)["HOVAL"],
    coef(spatial_gam)["HOVAL"]
  ),
  
  AIC = c(
    AIC(ols_model),
    AIC(sar_model),
    AIC(sem_model),
    AIC(spatial_gam)
  )
)

print(results)

get_moran <- function(model) {
  
  test <- moran.test(
    residuals(model),
    W
  )
  
  c(
    Moran_I = unname(test$estimate[1]),
    P_value = test$p.value
  )
}

rbind(
  OLS = get_moran(ols_model),
  SAR = get_moran(sar_model),
  SEM = get_moran(sem_model),
  Spatial_GAM = get_moran(spatial_gam)
)

write.csv(results, "outputs/tables/05_spatial_regression_results.csv", row.names = FALSE)

