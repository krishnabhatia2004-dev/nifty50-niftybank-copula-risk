# Modelling Dependence and Joint Downside Risk Between NIFTY 50 and NIFTY Bank

**An ARMA–eGARCH and copula-based study of dependence, tail risk and volatility regimes**

## Research report

The full research report is available in both formats:

- **[Read / download the research report (PDF)]()**
- **[Download the editable research report (Word)](report/NIFTY50_NIFTYBank_Research_Report.docx)**

## Project overview

This project examines the dependence structure and joint downside risk of the NIFTY 50 and NIFTY Bank indices using historical observations from **3 July 2000 to 3 July 2026**.

The analysis goes beyond ordinary correlation. It first models the individual return and volatility dynamics of each index, then uses copulas to study how the two indices move together, including their behaviour in the tails of the distributions. It also compares dependence in normal- and high-volatility regimes and evaluates several financial risk measures.

The aligned dataset contains **6,465 common price observations** and **6,464 paired log-return observations**.

## Methodology

The empirical workflow consists of the following stages:

1. **Data preparation:** Align the two index price series on common dates and calculate logarithmic returns.
2. **Preliminary analysis:** Examine descriptive statistics, serial dependence and ARCH effects.
3. **Marginal modelling:** Fit an ARMA(2,3)–eGARCH(2,1) model with skewed Student-t innovations for NIFTY 50, and an AR(2)–eGARCH(1,2) model with Student-t innovations for NIFTY Bank.
4. **PIT transformation:** Obtain standardised residuals from the fitted marginal models and transform them into uniform variables using the Probability Integral Transform.
5. **Copula estimation:** Estimate and compare Gaussian, Student-t, Clayton and Gumbel copulas.
6. **Model comparison:** Compare in-sample fit using AIC and BIC, and assess dependence using Kendall's tau and lower- and upper-tail dependence.
7. **Out-of-sample evaluation:** Use a chronological 80:20 training/testing split and compare test log-likelihood and finite-threshold joint downside probability errors.
8. **Volatility-regime analysis:** Compare copula parameters and downside behaviour across normal- and high-volatility observations.
9. **Risk measurement:** Calculate Value at Risk (VaR), Expected Shortfall (ES), Conditional Value at Risk (CoVaR) and Conditional Expected Shortfall (CoES).

## R and Python implementation

**R was used for the principal econometric workflow**, including data preparation, marginal ARMA–eGARCH estimation, PIT construction, copula estimation, out-of-sample evaluation, volatility-regime analysis and risk-measure calculations.

**Python was used specifically for the Student-t copula probability calculations.** The Python notebook evaluates bivariate Student-t probabilities for selected lower-tail thresholds, checks numerical stability by increasing the numerical integration / simulation evaluation budget, and compares the normal- and high-volatility Student-t copula parameter estimates. The Python implementation is supplementary to the main R workflow.

The Python support files are in the `python/` directory. The original analysis notebook may also be included there when added to the repository.

## Main findings

- The two indices exhibit strong positive dependence.
- The Student-t copula has the lowest in-sample AIC and BIC and the highest out-of-sample test log-likelihood among the four fitted copulas.
- The Clayton copula has the strongest estimated asymptotic lower-tail dependence.
- The Gumbel copula produces the smallest MAE and MSE in the reported out-of-sample finite-threshold joint downside probability comparison.
- Estimated dependence parameters and several tail-dependence measures are higher in the high-volatility regime.
- The empirical frequency of joint downside observations at the 5% threshold is higher in the high-volatility regime.
- VaR, ES, CoVaR and CoES estimates indicate substantially greater downside and conditional risk during high-volatility periods.

These findings are criterion-specific: no single copula is best under every model-fit, tail-dependence and finite-threshold probability criterion.


```


## Use of AI

ChatGPT, powered by **GPT-6 (OpenAI)**, was used as an AI-assisted tool during model construction and preparation of the research materials. Assistance included discussing econometric methods, supporting code development and review, interpreting outputs, and organising the written report. The empirical specifications, calculations, source code, references and conclusions remain subject to verification by the project author.

## Suggested citation

*Modelling Dependence and Joint Downside Risk Between NIFTY 50 and NIFTY Bank: An ARMA–eGARCH and Copula-Based Approach.* Research report accompanying this repository.
