KOMA - Large Macroeconomic Model
================

[![Project Status:
Active](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![CRAN
status](https://www.r-pkg.org/badges/version/koma)](https://CRAN.R-project.org/package=koma)
[![R-CMD-check](https://github.com/TimothyMerlin/koma/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/TimothyMerlin/koma/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://github.com/TimothyMerlin/koma/actions/workflows/pkgdown.yaml/badge.svg)](https://github.com/TimothyMerlin/koma/actions/workflows/pkgdown.yaml)
[![codecov](https://codecov.io/gh/TimothyMerlin/koma/branch/main/graph/badge.svg?token=8X0PR1F6TP)](https://app.codecov.io/gh/TimothyMerlin/koma)
[![Lifecycle:
stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)

**koma** estimates and forecasts macroeconomic simultaneous equation
models (SEMs) with Bayesian methods. You write the model as a system of
behavioral equations and accounting identities, for example GDP and its
components, and koma forecasts it as a whole, so that the identities
hold in every simulated path.

It is made for forecasters and researchers who work with structural
macroeconomic models and want to

- get density forecasts that include the uncertainty of the
  coefficients,
- bring in outside information through priors, restrictions on future
  values (conditional forecasts) and residual adjustments (add factors),
- keep every step from the data to the forecast in a reproducible
  script.

The models are estimated with a Metropolis-within-Gibbs Markov chain
Monte Carlo (MCMC) sampler.

## Installation

Install the released version from CRAN:

``` r
install.packages("koma")
```

Or install the latest **development version** from GitHub:

``` r
pak::pak("TimothyMerlin/koma")
```

## Example

A small model of the Swiss economy with four behavioral equations and an
identity for GDP with illustrative weights:

``` r
library(koma)

sys_eq <- system_of_equations(
  "consumption ~ gdp + consumption.L(1) + interest_rate,
  investment ~ gdp + investment.L(1) + interest_rate,
  exports ~ world_gdp + exchange_rate + exports.L(1),
  imports ~ gdp + exchange_rate + imports.L(1),
  gdp == 0.55*consumption + 0.20*investment + 0.30*exports - 0.05*imports",
  exogenous_variables = c("interest_rate", "world_gdp", "exchange_rate")
)

dates <- list(
  estimation = list(start = c(1996, 1), end = c(2019, 4)),
  forecast = list(start = c(2023, 1), end = c(2023, 4))
)
```

The model is estimated on growth rates. koma computes them from the
levels, except for the interest rate, which is used as it is. The
endogenous series end in the quarter before the forecast:

``` r
series <- c(sys_eq$endogenous_variables, sys_eq$exogenous_variables)
ts_data <- lapply(
  small_open_economy[series], as_ets,
  series_type = "level", method = "diff_log"
)
ts_data$interest_rate <- as_ets(
  small_open_economy$interest_rate,
  series_type = "rate", method = "none"
)
ts_data[sys_eq$endogenous_variables] <- lapply(
  ts_data[sys_eq$endogenous_variables], window,
  end = c(2022, 4)
)
```

Estimate the model and forecast it, here with consumption growth set to
0.5% in the first quarter:

``` r
set.seed(1)
estimates <- estimate(ts_data, sys_eq, dates)
forecasts <- forecast(
  estimates, dates,
  restrictions = list(consumption = list(value = 0.5, horizon = 1))
)
summary(forecasts, variables = "gdp")
#> =====================================
#> gdp      Mean   Median  5%      95%  
#> -------------------------------------
#> 2023 Q1  0.568   0.568  -1.226  2.271
#> 2023 Q2  0.291    0.29   -1.79  2.239
#> 2023 Q3  0.497   0.461  -1.552   2.61
#> 2023 Q4  0.403   0.424  -1.623  2.405
#> =====================================
#> 
#> Mean, Median, Quantiles
```

See [Getting
started](https://timothymerlin.github.io/koma/articles/koma-getting-started.html)
for a step-by-step version.

## Documentation

- **Getting started** → [Getting started with
  koma](https://timothymerlin.github.io/koma/articles/koma-getting-started.html)
- **Equation syntax** → [Equation syntax
  reference](https://timothymerlin.github.io/koma/articles/koma-equations.html)
- **Extended time series** → [Extended time series
  (ets)](https://timothymerlin.github.io/koma/articles/koma-extended-timeseries.html)
- **Parallelization** → [Executing koma in
  parallel](https://timothymerlin.github.io/koma/articles/koma-parallel.html)
- **Example: Klein model** → [Estimating Klein’s Model
  I](https://timothymerlin.github.io/koma/articles/koma-klein.html)
- **Example: small macro model** → [Estimating small macro model for
  Switzerland](https://timothymerlin.github.io/koma/articles/koma-small-macro-model.html)
- **Example: error correction** → [Error correction in a small open
  economy
  model](https://timothymerlin.github.io/koma/articles/koma-error-correction.html)
- **Residual adjustments** → [Residual adjustments (add factors) in
  forecasts](https://timothymerlin.github.io/koma/articles/koma-residual-adjustments.html)
- **Annual growth** → [Year-over-year growth rates as
  regressors](https://timothymerlin.github.io/koma/articles/koma-annual-growth.html)
- **Diagnostics** → [MCMC diagnostics for an estimated
  SEM](https://timothymerlin.github.io/koma/articles/koma-diagnostics.html)
- **HPD intervals** → [Highest probability density (HDR and
  HDI)](https://timothymerlin.github.io/koma/articles/koma-hpd.html)

See the [full documentation site](https://timothymerlin.github.io/koma/)
for the complete function reference.

## Related packages

|  | koma | [bimets](https://CRAN.R-project.org/package=bimets) | [systemfit](https://CRAN.R-project.org/package=systemfit) | [BVAR](https://CRAN.R-project.org/package=BVAR) | [bsvars](https://CRAN.R-project.org/package=bsvars) |
|----|:--:|:--:|:--:|:--:|:--:|
| Model class | SEM | SEM | SEM | VAR | structural VAR |
| Accounting identities | ✓ | ✓ | – | – | – |
| Bayesian estimation | ✓ | – | – | ✓ | ✓ |
| Density forecasts with coefficient uncertainty | ✓ | – | – | ✓ | ✓ |
| Restrictions on future values | ✓ | ✓ ¹ | – | ✓ | ✓ |
| Residual adjustments (add factors) | ✓ | ✓ | – | – | – |
| Correlated errors across equations | – | – | ✓ | ✓ | ✓ |
| Nonlinear equations or identities | – | ✓ | ✓ | – | – |
| Impulse responses or multipliers | – | ✓ | – | ✓ | ✓ |

¹ Deterministic: the equation of the variable is replaced by the given
values.

- **bimets** is the closest package. It estimates SEMs with classical
  methods and has more simulation tools, such as rational expectations
  and optimal control.
- **systemfit** is the better choice to estimate and test a system of
  equations with two- or three-stage least squares, without forecasting
  it as a system.
- **BVAR** and **bsvars** fit when the variables should depend on each
  other’s lags without specifying single equations or identities.
- [**qpmR**](https://CRAN.R-project.org/package=qpmR) covers quarterly
  projection models with model-consistent expectations, which koma does
  not support.

## Citation

To cite koma in publications, use the output of `citation("koma")`. The
estimation method follows a working paper by Rathke and Sarferaz.

## Contributing

Contributions are welcome! See
[CONTRIBUTING.md](https://github.com/TimothyMerlin/koma/blob/main/CONTRIBUTING.md)
for the development setup and pull request process. Bug reports and
feature requests are welcome via [GitHub
issues](https://github.com/TimothyMerlin/koma/issues).

Please note that koma has a [code of
conduct](https://github.com/TimothyMerlin/koma/blob/main/CODE_OF_CONDUCT.md).
By contributing, you agree to follow it.

Generative AI was used in the development of koma, see [Use of
generative
AI](https://github.com/TimothyMerlin/koma/blob/main/CONTRIBUTING.md#use-of-generative-ai).
