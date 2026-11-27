# Reproducibility status

The project report and result tables preserve the documented empirical findings. The original complete R/Python scripts were not present in the accessible project files during packaging.

The following details are documented and should guide recovery of the source pipeline:
- NIFTY 50: ARMA(2,3)-eGARCH(2,1), skewed Student-t innovations.
- NIFTY Bank: AR(2)-eGARCH(1,2), Student-t innovations.
- Copulas: Gaussian, Student-t, Clayton and Gumbel.
- Out-of-sample evaluation: chronological 80:20 split; expanding-window one-step-ahead conditional forecasts with marginal parameters fixed at training estimates; copula parameters also fixed at training estimates.
- Regime analysis: simultaneous conditional-volatility ranks above each index's 75th percentile define the high-volatility regime.
- Risk measures: marginal VaR/ES and event-conditioned CoVaR/CoES.

Before describing the repository as fully reproducible, add the original scripts or independently reconstruct, document and test the complete pipeline against all stored result tables. Do not claim that reconstructed scripts are the original scripts.
