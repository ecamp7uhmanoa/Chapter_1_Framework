**A prioritization framework for identifying candidate species for neo-domestication**

This repository contains the R scripts and reproducible results for the analysis reported in Chapter 1. The framework synthesizes bibliometric evidence, climate vulnerability, and six scored criteria to rank 15 candidate species for new domestication investment.

---

## Repository structure

```
Chapter_1_Framework/
├── scripts/          # Numbered R scripts (run in order)
└── results/          # Shareable output values reported in the paper
```

---

## Scripts

Scripts are numbered and must be run in order; each script's output feeds the next.

| Script | Description |
|--------|-------------|
| `01_literature_search.R` | Builds the 232-article domestication library from a Web of Science export (filtering steps: deduplication → article types → biology WoS categories → 2000-onward) |
| `02_figure_S1.R` | **Figure S1** — Bibliometric overview: publications per year, top WoS categories, author keywords, and abstract word cloud |
| `03_selection_methods.R` | Codes each article by selection method (PRS, GS, MAS, CRISPR, mutagenesis) and crop category; assigns per-cycle cost ranges from Fumia et al. (2025) |
| `04_figure_2.R` | **Figure 2** — Cost of progress: per-cycle cost ranges by method and crop category, with article counts and method-coded articles per year |
| `05_table_S2_climate.R` | For 15 candidate species: builds native-range polygons from GBIF records, extracts CMIP6 growing-season warming across four SSPs and two time horizons, and assigns climate vulnerability (C2) scores |
| `06_figure_3.R` | **Figure 3** — Prioritization scores for 15 candidate species across six criteria (C1–C6; max score 18) |

> **Note:** `05_table_S2_climate.R` downloads ~2 GB of WorldClim and CMIP6 rasters on first run (45–60 min). Later runs reuse the cache. Start from a fresh R session. Because GBIF records change over time, a rerun on a later date may produce slightly different polygon boundaries and warming values; the values reported in the paper are archived in `results/`.

---

## Results

The `results/` folder holds the values as reported in the manuscript (GBIF accessed November 2026). These files are saved outputs of `05_table_S2_climate.R` and are provided so the figures and tables can be reproduced without re-downloading occurrence data.

| File | Contents |
|------|----------|
| `wos_library_232_ut_ids.csv` | Web of Science UT IDs and publication years for the 232-article library; anyone with WoS access can retrieve the full records from these IDs |
| `neo_candidate_warming_growing_season.csv` | Growing-season warming (°C vs. 1970–2000 baseline) per species, four SSPs, 2041–2060 and 2081–2100 (Table S2) |
| `c2_climate_scores.csv` | SSP2-4.5 2041–2060 warming and climate vulnerability (C2) score per species |
| `neo_candidate_article_counts.csv` | Candidate-species matches in the domestication library |
| `gbif_record_summary.csv` | GBIF record counts and countries used for each native-range polygon |

---

## Data availability

The raw Web of Science export (`data/raw/wos/`) is not redistributed because WoS licensing prohibits bulk sharing of full records. To reproduce `01_literature_search.R` from scratch, export the same search results from WoS and place the file at the path shown in that script's header. The UT IDs in `results/wos_library_232_ut_ids.csv` allow any WoS subscriber to retrieve the identical record set.

All other data inputs (WorldClim, CMIP6, GBIF) are downloaded programmatically by the scripts.

---

## Requirements

- R ≥ 4.2
- Key packages: `here`, `dplyr`, `tidyr`, `stringr`, `ggplot2`, `patchwork`, `readr`, `wordcloud`, `tm`, `geodata`, `rgbif`

Install all dependencies with:

```r
install.packages(c("here", "dplyr", "tidyr", "stringr", "ggplot2",
                   "patchwork", "readr", "wordcloud", "RColorBrewer",
                   "tm", "geodata", "rgbif", "scales"))
```

---

## Citation

If you use these scripts or results, please cite the associated manuscript (citation to be added upon publication).
