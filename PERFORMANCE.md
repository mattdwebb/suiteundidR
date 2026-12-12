# Reusable UNDID calculations

`prepare_undid()` compiles state-period means, covariate means, and local
nuisance regressions. `evaluate_undid()` reuses these primitives for one
cohort-preserving assignment or whole-state deletion. `delete_undid()` returns
all original-state deletion records, including support and failures. Treat a
prepared object as immutable; prepare again after changing data or options.

Assignment-specific controls, target standardization, support, and weights are
reconstructed. DID-INT pooled or time-specific slopes are recomputed after a
deletion; UN-DID local comparison slopes remain specific to each state and period
pair. No nonlinear nuisance update is approximated.

The ordinary estimator now uses these primitives internally. A sparse-panel
correction also rebuilds the period grid when a deleted state was the sole owner
of a period. This changes previously inconsistent standalone jackknife estimates
for that edge case to agree with physical row deletion. Tests compare the scalar,
every surviving cell, and support diagnostics against fresh estimation.

Native analytic variance is still explicitly unavailable. Jackknife inference
retains every input state and permits any supported surviving aggregate.
