# Modelling Dependence and Joint Downside Risk Between NIFTY 50 and NIFTY Bank

**An ARMA–eGARCH and Copula-Based Approach**

## Project overview
This project studies the dependence and joint downside risk between the NIFTY 50 and NIFTY Bank indices. It combines separate time-series models for each index with copula models for their dependence.

## Data
- Period: 3 July 2000 to 3 July 2026 (common aligned price dates).
- Common aligned price observations: 6,465.
- Usable paired log-return observations: 6,464, from 2000-07-04 to 2026-07-03.
- The analysis uses the aligned log-return columns in `data/processed/paired_log_returns.csv`.
- The workbook also contains the original alignment and unmatched-date tabs.

**Data note:** The workbook supplied for this project is included as a processed research input. Confirm the original market-data provider's redistribution terms before making the raw workbook public.

## Method
1. Fit separate ARMA–eGARCH marginal models.
2. Use skewed Student-t innovations for NIFTY 50 and Student-t innovations for NIFTY Bank.
3. Transform standardized residuals to uniform PIT variables.
4. Estimate Gaussian, Student-t, Clayton and Gumbel copulas.
5. Compare in-sample information criteria and chronological out-of-sample predictive log-likelihood.
6. Compare normal and simultaneous high-volatility regimes.
7. Calculate marginal VaR/ES and conditional CoVaR/CoES measures.

## Marginal specifications
- NIFTY 50: ARMA(2,3) + eGARCH(2,1), skewed Student-t innovations.
- NIFTY Bank: AR(2) + eGARCH(1,2), Student-t innovations.

## Main findings
- The Student-t copula has the lowest working in-sample AIC and BIC among the four fitted families.
- It also has the highest recorded out-of-sample copula log-likelihood (792.4100).
- Gumbel has the lowest recorded out-of-sample MAE for the selected finite-threshold joint downside probabilities; therefore, the preferred model depends on the evaluation criterion.
- Clayton has the largest asymptotic lower-tail dependence coefficient among the fitted copulas.
- Estimated dependence and joint downside risk are higher in the simultaneous high-volatility regime.
- CoES exceeds the corresponding CoVaR estimates, as expected for an expected-loss measure conditional on the joint distress event.

## Repository structure
```text
.
├── data/
│   └── processed/
│       ├── paired_log_returns.csv
│       └── NIFTY50_NIFTYBANK_Aligned.xlsx
├── results/
│   └── tables/
├── report/
│   └── research_report.docx
├── R/
├── python/
├── docs/
├── README.md
└── REPRODUCIBILITY_STATUS.md
```

## Results files
See `results/tables/` for the descriptive statistics, copula estimates, out-of-sample comparisons, regime results and risk measures.

## Source code
The `R/` and `python/` directories contain reconstructed scripts based on the documented methodology.
They are explicitly labelled as reconstructed, not the original analysis scripts. The rolling
out-of-sample forecast implementation still requires validation against the historical run.

## Reproducibility status
The original full R/Python source scripts were not present among the currently accessible project files when this repository package was assembled. The reported results are preserved in the accompanying tables, but the source pipeline must be added and run from a clean session before claiming full code-level reproducibility. Do not treat reconstructed scripts as the original analysis code.

## Important interpretation
The out-of-sample copula log-likelihood evaluates the copula density of the test PIT pairs using dependence parameters estimated on the training sample. The marginal ARMA–eGARCH parameters are held fixed while conditional forecasts are updated using information available through the previous observation.

## Citation
If you use this project, cite the repository after its public release and include the data provider's citation requirements.
