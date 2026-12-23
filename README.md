# PostVent data pipeline

Data files are local only (not tracked by git). After cloning, copy raw data into `redcap/data/` and `BAP/data/`.

## How to run

1. Open `redcap/prepare/pipeline_redcap.R` in RStudio and run it.
2. Open `BAP/prepare/pipeline_bap.R` in RStudio and run it.
3. Open `merge/pipeline_merge.R` in RStudio and run it.

Steps 1 and 2 can run in any order. Step 3 requires both to finish first.
