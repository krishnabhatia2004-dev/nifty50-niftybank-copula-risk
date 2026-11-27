# Source-code provenance

The original full R/Python scripts were not present in the accessible project files at packaging time.
The scripts in `R/` and `python/` are reconstructed implementations based on the documented model
specifications and analysis design. They are not represented as the original scripts and have not been
validated to reproduce every stored historical result exactly.

In particular, `R/06_oos_split_template.R` records the split and forecast design but intentionally does
not claim to reproduce the historical rolling one-step-ahead conditional forecasts. Before public release
as a fully reproducible research repository, validate the complete pipeline and reconcile each generated
table with the saved empirical results.
