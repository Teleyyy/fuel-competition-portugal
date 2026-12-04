# Behavioral-overlap contract

Load this reference only in `behavioral-overlap` mode.

BCO is a price-free, model-implied shared-demand quantity, not observed shared customers. Implementation requires owner-approved origin/destination population, OD weights, destination allocation, route/detour definition, decay, cutoff, outside option, normalization, zero-demand behavior, direction/access treatment, and approximation policy.

Tests must follow the approved formula rather than generic assumptions. Check bounds, zero denominators, scaling behavior, pair orientation, feasible multi-leg routes, graph coverage, and approximation error. Symmetry is required only if the approved definition is symmetric. Negative apparent detours require diagnosis rather than automatic clipping.

Price independence needs both dependency review and a perturbation test: changing only price values must not alter the primary construction. Human tuning against price outcomes also violates the boundary even if the executable formula has no price column.
