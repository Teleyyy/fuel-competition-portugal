# Registered-execution contract

Before execution, require owner-approved identifiers for the primary estimand, analytical sample, exposure, model specification, inference design, material exclusions, and causal interpretation. The machine-readable specification records exact outcome transformation, formula, fixed effects, weights, treatment coding, estimator, covariance, finite-sample settings, software/environment, and expected outputs.

Execution preserves attrition and dropped-regressor reports, convergence/finite-output checks, exact cluster counts, interval type, random seeds/folds where relevant, and exploration versus registered status. Registered robustness specifications remain labeled; new exploratory runs cannot replace them after results are seen.

Never silently balance a panel, trim unsupported observations, recode changing dose, change FE/covariance, or substitute another estimator because the requested implementation fails. Return a compatibility or decision packet instead.
