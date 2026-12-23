# BAP (Step 2)

## Prerequisites

Install the latest version of TTT from GitHub: https://github.com/JiaxingQiu/TagsToTable/releases/tag/v1.2

## How to get BAP data

### Step 1 — Collect `.mat` files

Run `prepare/onefolder_resultmerged.R` to copy all `*_resultsmerged.mat` files into one folder.

### Step 2 — Run TTT to produce aggregated CSVs

Open TTT. On the **Set Up** tab, select BAP version and time type (CT), then point both `.mat files folder` and `.csv save folder` to the same location.

![TTT Setup](readme/2.1.png)

On the **1 Tag Result** tab, select an algorithm (e.g. Brady Detection <80 v4), choose **Daily aggregated table**, set duration min/max, and click **Start**.

![TTT 1 Tag Result](readme/2.2.png)

This produces one CSV per algorithm in the output folder, alongside the `.mat` files:

![TTT output](readme/2.2_result.png)

Output columns: `id | srcfile | time_key | available seconds | events count | event seconds | first start time | last stop time`

### Step 3 — Run the pipeline

Move all output CSVs under BAP/data/

Open `prepare/pipeline_bap.R` in RStudio and run it.

This produces `data/data_final_bap.parquet` and `data/dict_data_final_bap.parquet`.
