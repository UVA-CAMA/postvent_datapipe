# ---- prepare packages ----
library(dplyr)
library(arrow)
library(ggplot2)
library(ggpubr)
library(Hmisc)
library(rms)
library(ggalluvial)

# ---- set working directory ----
tryCatch(setwd(dirname(rstudioapi::getSourceEditorContext()$path)),
         error = function(e) message("Could not auto-detect script path. Set working directory to merge/ before running."))
dir.create("./data", showWarnings = FALSE)

# ---- source global functions ----
path <- "../redcap/prepare/functions"
sapply(list.files(path, full.names = TRUE, pattern = "\\.[rR]$"), source, .GlobalEnv)

# ---- prepare REDCap after running "pipeline_redcap.r"----
dict_redcap <- read_parquet("../redcap/data/dict_data_final_redcap.parquet")
df_merged_redcap <- read_parquet("../redcap/data/data_final_redcap.parquet")
df_merged_redcap <- assign.dict(df_merged_redcap, dict_redcap, overwrite = TRUE)

# print(sum(!is.na(df_merged_redcap$ts_utc)))  # ts_utc not used in PostVent (TTT CT mode)
stopifnot(all(get.dict(df_merged_redcap)$source_file != ""))

# ---- prepare BAP after running "pipeline_bap.r" ----
dict_bap <- read_parquet("../BAP/data/dict_data_final_bap.parquet")
df_merged_bap <- read_parquet("../BAP/data/data_final_bap.parquet")
dict_bap$source_file <- "bap"
# df_merged_bap <- df_merged_bap[, setdiff(colnames(df_merged_bap), "ts_utc")]  # ts_utc not used in PostVent
df_merged_bap <- assign.dict(df_merged_bap, dict_bap, overwrite = TRUE)

print(sum(!is.na(df_merged_bap$Desat_80_10_300_avail_dur_sec)))
stopifnot(all(get.dict(df_merged_bap)$source_file != ""))

# ---- remap BAP IDs to REDCap IDs ----
# Northwestern: BAP uses 4xxx, REDCap uses 2xxx
df_merged_bap$subjectnbr <- ifelse(
  startsWith(df_merged_bap$subjectnbr, "4"),
  sub("^4", "2", df_merged_bap$subjectnbr),
  df_merged_bap$subjectnbr
)
cat("BAP subjects after ID remap:", length(unique(df_merged_bap$subjectnbr)), "\n")
cat("Shared subjects:", length(intersect(unique(df_merged_redcap$subjectnbr), unique(df_merged_bap$subjectnbr))), "\n")

# ---- merge 2 sources ----
print(intersect(colnames(df_merged_redcap), colnames(df_merged_bap)))
stopifnot(setequal(intersect(colnames(df_merged_redcap), colnames(df_merged_bap)), c("subjectnbr", "ts")))

df_merged <- merge_with_dict(df_merged_redcap, df_merged_bap, all.x = TRUE)
dictionary <- get.dict(df_merged)
stopifnot(all(dictionary$source_file != ""))

write_parquet(dictionary, "./data/dict_data_final.parquet")
write_parquet(df_merged, "./data/data_final.parquet")
print(sum(!is.na(df_merged$Desat_80_10_300_avail_dur_sec)))

# ---- add derived vars ----
dictionary <- read_parquet("./data/dict_data_final.parquet")
df_merged <- read_parquet("./data/data_final.parquet")
df_merged <- assign.dict(df_merged, dictionary, overwrite = TRUE)
df_merged <- derive_vars(df_merged)
dictionary <- get.dict(df_merged)

write_parquet(dictionary[, setdiff(colnames(dictionary), "row.names")], "./data/dict_data_final.parquet")
write_parquet(df_merged, "./data/data_final.parquet")
print(sum(!is.na(df_merged$Desat_80_10_300_avail_dur_sec)))