# Key empirical findings

- Paired return observations: 6,464 (2000-07-04 to 2026-07-03).
- Pearson return correlation: 0.8489.
- Marginal models: NIFTY 50 ARMA(2,3)-eGARCH(2,1), skewed Student-t; NIFTY Bank AR(2)-eGARCH(1,2), Student-t.
- Best working in-sample copula by AIC/BIC: Student-t.
- Best out-of-sample copula log-likelihood: Student-t (792.4100).
- Lowest out-of-sample finite-threshold joint-probability MAE: Gumbel (0.002190).
- Largest asymptotic lower-tail dependence: Clayton (0.8082).
- Simultaneous high-volatility regime: 1,011 observations (19.56%); normal regime: 4,159 (80.44%).
- Empirical 5% joint downside frequency: 2.717% in normal regime and 4.352% in high-volatility regime.
- Risk tables: see `tables/marginal_expected_shortfall.csv`, `tables/covar.csv`, and `tables/coes.csv`.

The different model rankings are not contradictory: log-likelihood, finite-threshold probability error, and asymptotic tail dependence measure different properties.
