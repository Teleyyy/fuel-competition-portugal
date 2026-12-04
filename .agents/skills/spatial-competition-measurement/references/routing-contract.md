# Routing contract

Load this reference for routed distance/time, route-cache, or routing QA work.

Record the OSM/network extract date and hash, engine/version, algorithm, profile source and hash, optimization objective, build configuration, coordinate order, snap behavior, request indices, units, and cache key.

Every directed pair has one explicit status:

- `routed`: a route produced by the declared graph/profile;
- `unreachable`: no route under that graph/profile;
- `fallback`: a non-routed estimate returned or substituted under an explicitly approved policy;
- `unresolved`: response or provenance is insufficient.

Do not replace `unreachable` with zero, treat `fallback` as routed, or symmetrize directions automatically. OSRM table distance follows the selected route for its routing objective; it is not necessarily the globally shortest-distance road path. Profile duration is modeled network time, not observed congestion.

QA includes axis/CRS/unit checks, snap displacement, duplicated coordinates, one-way cases, disconnected pairs, batch/permutation invariance, candidate recall, boundary coverage, and status counts. Preserve the original response and pair-keyed reconstruction.
