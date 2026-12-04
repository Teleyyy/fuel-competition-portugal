# Design-preflight contract

Preflight may diagnose feasibility without estimating coefficients.

Record the proposed estimand, economic unit, outcome, exposure, population/period, identifying variation, fixed effects, weights, treatment path, controls, covariance/inference, and intended claim strength. Mark each as approved, proposed, open, or blocked with its decision reference.

Check:

- whether the target varies within the proposed fixed effects;
- sample/feature alignment, missingness, singleton behavior, and effective clusters;
- support for interactions and treatment paths;
- spillover/interference risks separately from covariance;
- estimator/API compatibility without changing the design;
- whether event dates have independent historical evidence;
- whether comparison specifications use a common sample and equivalent economic contrasts.

An absorbed target, unsupported estimator, unverified event timing, or missing primary inference decision blocks registered execution but can yield a successful preflight report.
