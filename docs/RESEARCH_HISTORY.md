# How the research evolved

**Question.** How much do local rival counts, road proximity and retailer identity tell us about the price differences between Portuguese fuel stations? This history follows the project's durable decisions and artifacts.

| Period | Work and consequence |
| --- | --- |
| September–October 2026 | Kept the original DGEG extracts separate from working files. Reconciled station identifiers, coordinates and reported brands, and distinguished locations from administrative records. Built a national QGIS view and three fixed zooms for Porto, the Tagus crossing and the Douro. |
| Late October–early November | Built spatial measures using straight-line distances, road distances and cumulative or disjoint thresholds. Compared the same annual price observations wherever possible. Added population, road-access classifications and eventually modelled traffic. Kept merger-screening distances distinct from measured price relationships. |
| Early–mid November | Investigated cost shocks and station openings. Combined administrative status, public reporting, imagery and first observed prices into evidence tiers. The difference between sales start and first reporting, and overlap in comparison groups, constrained what could be inferred from entries. The entry work is preserved as an exploratory branch. |
| Mid November | Consolidated the empirical design around a common control ladder (D-076), annual rival counts and a separate account of weekly synchronisation and price persistence. Used Tuesday prices for weekly patterns and station–fuel–years for the level models. Tested predictive contribution with spatial folds, common scoring keys and model-block Shapley values. |
| 21–26 November | Added a local OSRM travel-time extension (D-085/D-086), a compact distance-band display (D-087), then refreshed affected outputs after a documented source-price correction (D-088). Kept the pre-correction outputs as history. |
| 30 November–1 December | Integrated supervisor feedback and checked the final manuscript against the release. Rev4 checked fold integrity, the national price benchmark, existing cost estimates and covariance, annual rival membership, and table scope. The editorial revisions preserved the D088 results. |

The private archive contains the full version trail. Its `docs/DECISIONS.md` records author-approved choices. `docs/OPEN_QUESTIONS.md` records proposals and unresolved limitations. `docs/CROSS_CHAT_COORDINATION.md` records the division of work, inputs, output paths and checks. The research record is spread across those files and the dated releases. The original Git branch has only its baseline commit because later development lived in working files.

## What changed as evidence improved

The early emphasis was on identifying a useful competitive radius. The final work instead compares reported prices and held-out predictions across definitions and controls. Directional roads and travel-time assumptions change the neighbour set, but a distance threshold alone does not establish a relevant market. Sparser or uncertain entry evidence and the absence of station-level sales quantities limited demand and causal analysis. The thesis treats similarities in weekly changes as evidence of synchronisation and uses several comparisons to describe persistent price differences.
