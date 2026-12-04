# Finding contract

Every finding contains:

- `severity`: `critical`, `major`, or `minor`;
- affected artifact and claim;
- concrete evidence and reproduction status;
- why the issue matters;
- responsible producing domain (`research-data-governance`, `station-identity-and-labeling`, `spatial-competition-measurement`, or `applied-econometrics`);
- proposed repair that does not silently change scientific intent;
- acceptance test and closure evidence;
- status and remaining limitation.

Use `critical` for integrity failures or invalid principal claims, `major` for material numerical/coverage/inference failures, and `minor` for localized defects without demonstrated principal-claim impact. Missing evidence is an incomplete review unless a defect is independently demonstrated.

The auditor does not perform upstream repair. It assigns responsibility, verifies the accepted repair, and checks affected descendants. Close a finding only when its acceptance test has evidence; plausible output is not closure.
