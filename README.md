# NPT_CAX

A repository to compile, validate, and prepare Nez Perce Tribe (NPT) data for submission to the Coordinated Assessments Data Exchange (CAX).

## Repository structure

- `R/`: shared Access connection, NOSA Data Exchange Standard (DES) field specifications, and WaterBody lookups.
- `data/SRFS/`: current SnakeRiverFishStatus synthesis files for spring/summer Chinook Salmon and steelhead; historical inputs are retained in `archive/`.
- `data/lookups/`: persistent SRFS NOSA TimeSeriesID assignments.
- `data/cache/CAX/`: local snapshots of CAX records (ignored by Git; retain in backed-up storage).
- `data/access/`: existing NPT Access interface databases.
- `docs/`: DES documentation and templates.
- `output/SRFS_NOSA/`: dated SRFS NOSA submission records and supporting QC.
- `scripts/`: active preparation workflows; historical scripts are disabled and retained in `deprecated/`, and exploratory scripts are in `testing/`.

The March 2026 SRFS submission and its source synthesis files are retained as a historical baseline. The replacement SRFS workflow is under development and will prepare intended records, reconcile them against current CAX records, and verify completed submissions. Existing TimeSeriesIDs must not be reassigned without review.

The fall Chinook Salmon run-reconstruction inputs, preparation logic, and output locations retain their existing arrangement.

Do not commit credentials or transient Access lock files. Review Access database contents and submission archives for sensitive information before sharing them outside authorized storage. The historical workflows and current fall Chinook script contain operations that can replace an Access NOSA table; review before running any database-write code.
