"""
Numerical utilities for the bivariate Student-t copula.
Reconstructed helper code; it is not the original project script.
"""
import numpy as np
from scipy.stats import multivariate_t, t


def student_t_copula_cdf(u, v, rho, df, maxpts=200_000, random_state=1234):
    """Evaluate C(u,v) by mapping PIT values to t quantiles and integrating."""
    u = np.clip(np.asarray(u, dtype=float), 1e-10, 1 - 1e-10)
    v = np.clip(np.asarray(v, dtype=float), 1e-10, 1 - 1e-10)
    x, y = t.ppf(u, df), t.ppf(v, df)
    shape = np.array([[1.0, rho], [rho, 1.0]])
    pts = np.column_stack([np.ravel(x), np.ravel(y)])
    out = np.array([
        multivariate_t.cdf(
            p, loc=np.zeros(2), shape=shape, df=df,
            maxpts=maxpts, random_state=random_state
        ) for p in pts
    ])
    return out.reshape(np.broadcast(u, v).shape)


def symmetric_joint_downside_probability(q, cdf):
    """Return C(q,q), the joint lower-tail probability at equal PIT threshold q."""
    return float(cdf(q, q))


if __name__ == "__main__":
    # Smoke test only; numerical integration is stochastic/approximate.
    for threshold in (0.01, 0.025, 0.05):
        p = student_t_copula_cdf(threshold, threshold, rho=0.8229, df=5.2371)
        print(f"q={threshold:.3%}: C(q,q)={float(p):.8f}")
