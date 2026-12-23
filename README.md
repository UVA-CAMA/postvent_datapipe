# PostVent data pipeline

Three steps, each run from its own folder. Data stay local in each `data/` folder.

## 1. REDCap

Working directory: `redcap/`

```r
source("prepare/pipeline_redcap.R")
```

Writes `redcap/data/data_final_redcap.parquet` and matching dictionary.

## 2. BAP

Working directory: `BAP/prepare/`

```r
source("pipeline_bap.R")
```

Writes `BAP/data/data_final_bap.parquet` and matching dictionary.

## 3. Merge

Run after steps 1 and 2. Working directory: `merge/`

```r
source("pipeline_merge.R")
```

Writes `merge/data/data_final.parquet` and matching dictionary.

Site ID mapping for the merge is in `redcap/redcap_piecewise_download_rename.txt`.
