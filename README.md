# meowcast
# Meowcast — Flu Revision Nowcasting

R pipeline for **revision-aware nowcasting of influenza hospital admissions** using archived report snapshots and reporting-delay triangles. The workflow builds increment features (d0–dK), applies holdout logic for recent weeks, and prepares data for quantile nowcasting models (e.g., LightGBM / GBQR-style bagging).

---

## Structure

```
scripts/
  pre_processing.R   — archive ingestion + triangle construction
  helper.R           — interactive pickers + builder functions
  main_script.R      — run pipeline

data/                — local data (ignored)
results/             — outputs (ignored)
figures/             — plots
```

---

## Quick Start

```r
source("scripts/pre_processing.R")
source("scripts/helper.R")

out <- make_tri_incr_with_final(
  flu_data = flu_data,
  n_test_weeks = 5,
  K = 5,
  choose_interactively = TRUE
)

tri_incr_with_final <- out$tri_incr_with_final
```

You’ll be prompted to select:

* nowcast date
* evaluation date
* location (or ALL)

---

## Method Summary

* Pull archive snapshots
* Build revision triangle
* Convert cumulative reports → increments (d0–dK)
* Compute final counts = sum(d*)
* Mask last N weeks per location as test set

---

## Requirements

R packages: dplyr, tidyr, lubridate, ggplot2, readr, stringr, httr, jsonlite, purrr, lightgbm.

---

Author: Ehsan Suez
PhD Candidate, Institute of Bioinformatics, University of Georgia
