# Running the ABS analysis

Open the RStudio project in a separate working folder. Use a fresh R session at the repository root. The scripts target modern R (4.1 or newer) and current packages. Dependencies are not version-pinned. Regeneration replaces files under figures/. Keep the downloaded ZIP as a reference.

## Existing local inputs

Copy the following two files from the original project, preserving paths. Neither is distributed in the repository.

- data/cleaned/abs_table_raw_reconstructed.rds
- data/database/wp_lookup_reconstructed.rds

Run in the R console. Installation is the only step here that may require network access.

```r
source("install_packages.R")
source("run.R")
run_abs("offline")
```

If you only have data/database/test_abs.rds, use run_abs("figures") to validate and redraw the existing results. With only the reconstructed raw table, run_abs("lookup") builds the missing lookup from Savant before analysis.

## Full rebuild from live sources

Use a fresh copy without existing data/. Live requests can take substantial time. Source data or response formats may change. The historical schedule window is fixed in stage 01.

```r
source("install_packages.R")
source("run.R")
run_abs("full")
```

| Stage | Work |
|---|---|
| 01 | Request MLB schedule and remove duplicate game IDs. |
| 02 | Cache scheduled game feeds, including games without challenges. Existing cache files are skipped. |
| 03 | Extract event and plate-appearance reviews. Initial movement-based labels serve only as an audit baseline. |
| 04 | Reconstruct pre-pitch states and compare with historical regression records. |
| 05 | Preview stage 06 with an empty or partial lookup. Fetch missing eligible state groups and check for conflicting probabilities. |
| 06 | Recompute run expectancy and AIS using the expanded lookup. |
| 07 | Validate keys, counts, score direction, eligible coverage, signed AIS and upheld calls. |
| 08 | Export 11 PNGs and three CSVs. |

A failed download can be retried by rerunning the full workflow. If stage 05 has saved a partial lookup, run_abs("lookup") resumes from it. Review warnings before continuing. Stage 04 stops on unresolved states or fixture differences. Historical ID changes are allowed when a known replacement ID matches. Inspect data/cleaned/ and the cached feed if other keys change. Never bypass a mismatch by assuming empty bases. On a new live extraction the number of contextual matches may differ from the original eight.

The reference run had 6,060 unique challenges, 3,225 reversals, 5,522 eligible AIS scores and a single negative score. Compare new results with the bundled tables, especially if source feeds have changed. Session details are recorded in data/validation/session.txt. The data directory is ignored by Git.
