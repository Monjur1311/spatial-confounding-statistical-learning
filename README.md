# Spatial Confounding and Regularization in R

**Monjur Morshed | Independent methodological research portfolio**

## Research question
How does spatial regularization affect covariate coefficient estimation when a latent spatial process is correlated with the covariate? How do spatial GAMs, restricted spatial regression (RSR), and Spatial+ compare?

## Design
The main experiment simulates 400 locations with seed 123, a latent surface `f = 3 sin(x/2) + 2 cos(y/2)`, covariate `X = -0.8 f + noise`, and outcome `Y = 30 - 2 X + f + noise`. The known coefficient is -2. Compare OLS, spatial GAM, RSR, Spatial+, and an oracle model observing f. Vary the GAM smoothing parameter from 0.001 to 10000.

The Columbus crime example illustrates spatial diagnostics, SAR, SEM and spatial GAMs. Optional Job Corps exercises illustrate predictive regularization, splines and Bayesian foundations. These are separate datasets, not a pooled analysis.

## Preliminary observations
In the original simulation plot, estimated beta was approximately -2 at small penalties and -2.8 at very large penalties. These are approximate readings from a single run, not Monte Carlo bias estimates. RSR preserves the OLS coefficient under the Gaussian linear model with orthogonal spatial basis and unpenalized fixed effects. Spatial+ residualizes the covariate; its success depends on identification and smoothing assumptions. No universal superiority is claimed.

## Reproduce
Install R and run from the repository root:

```r
install.packages(c("mgcv", "MASS", "spdep", "spatialreg", "gstat", "car", "corrplot", "glmnet"))
source("run_all.R")
```

The main spatial analysis does not require external data. For optional Job Corps sections, place an authorized copy of `dataJC.csv` in `data/`. The Bayesian teaching section uses five hard-coded observations from the original exercise. Review their redistribution permission before public release; remove that section if necessary.

## Repository structure
- `R/01_regularization.R`: predictive regression and cross-validation
- `R/02_semiparametric.R`: polynomial, spline and GAM models; EDF and REML
- `R/03_bayesian.R`: conjugate Gaussian regression and posterior draws
- `R/04_spatial_dependence.R`: Moran's I and Gaussian process examples
- `R/05_spatial_regression.R`: variograms, SAR, SEM, spatial GAM
- `R/06_spatial_confounding.R`: simulation and penalty sensitivity
- `R/07_rsr_spatial_plus.R`: estimator comparison
- `outputs/`: generated PDF plots, CSV tables and session information

## Limitations and next steps
This is an exploratory methodological portfolio, not a published study. Repeat simulations across confounding strengths and spatial scales; report empirical bias, variance, RMSE and interval coverage. SAR coefficients are not directly comparable to marginal impacts. The RSR implementation uses the GAM smoothing parameter as a teaching choice. The full pipeline (`run_all.R`) was executed end to end in R 4.3.3 without errors; sections 01–02 were checked with a synthetic stand-in for `dataJC.csv` because the real file is not redistributed. Generated figures, tables and `session-info.txt` are in `outputs/`.

## Reference
Dupont, E., Wood, S. N., & Augustin, N. H. (2022). Spatial+: A novel approach to spatial confounding. *Biometrics*, 78, 1279–1290. https://doi.org/10.1111/biom.13656
