# Results

`wos_library_232_ut_ids.csv` lists the Web of Science accession numbers (UT IDs) and publication years of the 232 articles in the library, written by `scripts/01_literature_search.R`. Anyone with WoS access can retrieve the same records from these IDs.

The other files are the values reported in the paper, saved from the run of `scripts/05_table_S2_climate.R` used for the manuscript (GBIF accessed November 2026). A rerun on a later date may differ slightly because GBIF records change.

| File | Contents |
|---|---|
| `neo_candidate_warming_growing_season.csv` | Growing-season warming (°C vs. 1970–2000) per species, four SSPs, 2041–2060 and 2081–2100 (Table S2) |
| `c2_climate_scores.csv` | SSP2-4.5 2041–2060 warming and climate vulnerability (C2) score |
| `neo_candidate_article_counts.csv` | Candidate-species matches in the domestication library |
| `gbif_record_summary.csv` | GBIF records and countries used for each native-range polygon |
