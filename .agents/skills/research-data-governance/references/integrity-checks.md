# Integrity checks

Load this reference only for a concrete ingestion, join, equivalence, or manifest task.

## File and parsing identity

Record relative path, byte size, SHA-256, format, source/acquisition metadata, and the parser/configuration used. A known filename or plausible count is not identity. Preserve identifier strings and source values.

Require `source rows = accepted rows + rejected rows`. Store rejected rows with source position and reason. A successful parser that skipped rows is not a complete canonical ingest.

## Keys and joins

Declare the expected cardinality before materializing a join. Check duplicate keys on both sides and prospective row multiplication. Report separately:

- matched left records and matched right keys;
- left anti-join: left keys absent from right;
- right anti-join: right keys absent from left;
- output rows and multiplicity distribution.

For this project, `Stations.Id -> StationId` is a field mapping, not proof of historical station identity. The verified Q2 counts are documented in `docs/PILOT_PROVENANCE.md`; recompute them when inputs differ.

## Equivalence and lineage

Row counts and schema parity are necessary but insufficient. Compare keys and typed values, allowing order differences only when order is not part of the contract. Derived manifests should identify input hashes, configuration/override hashes, code commit plus dirty state, environment signature, approval IDs, output hashes, verification status, and warnings.
