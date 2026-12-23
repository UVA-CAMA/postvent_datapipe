rm(list = ls())

# ---- set working directory ----
tryCatch(setwd(dirname(dirname(rstudioapi::getSourceEditorContext()$path))),
         error = function(e) message("Could not auto-detect script path. Set working directory to redcap/ before running."))

# ---- prepare package ----
library(dplyr)
library(ggplot2)
library(ggpubr)
library(Hmisc)
library(rms)
library(ggalluvial)
library(arrow)

# ---- source global functions -----
path = "./prepare/functions"
flst = list.files(path)
sapply(c(paste(path,flst,sep="/")), source, .GlobalEnv)

# Uncomment blocks to run each chunk, if you don't want to rerun it, comment out the block after done. 


# ---- format dictionaries which is hand written at first ----
for (s in c("./data/dict_base.csv",
            "./data/dict_prnt.csv",
            "./data/dict_ques.csv",
            "./data/dict_dscg.csv",
            "./data/dict_outc.csv",
            "./data/dict_died.csv",
            "./data/dict_exit.csv",
            "./data/dict_brla.csv",
            "./data/dict_brea.csv")){
  df <- read.csv(s)
  #df$dict_unique <- TRUE
  colnames(df) <- c("varname", "label", "type", "unit", "unique_per_sbj")
  write.csv(df,s,row.names = FALSE)
}

for (s in c("./data/dict_meds.csv")){
  df <- read.csv(s)
  df$unique_per_sbj <- TRUE
  colnames(df) <- c("varname", "label", "type", "unit", "unique_per_sbj")
  write.csv(df,s,row.names = FALSE)
}

# ---- REDCAP  ----
# ignore intermediate errors, just check if you got resulting files
# 1. "data_final_redcap.csv" paired with "dict_data_final_redcap.csv"
# 2. "df_outc_drvd.csv"
# 3. "data_final_redcap_sbj.csv" paired with "dict_data_final_redcap_sbj.csv"

path = "./data"
df_keys <- prep_df("keys", data_folder_path=path)
df_resp <- prep_df("resp", decode_levels=TRUE, data_folder_path=path, drv_vars = TRUE)
stopifnot(all(intersect(colnames(df_resp), colnames(df_keys))%in%c("subjectnbr","ts")))
stopifnot(all(!get.dict(df_resp)[,'source_file']==""))
df_base <- prep_df("base", decode_levels=TRUE, data_folder_path=path, drv_vars = TRUE)
stopifnot(all(intersect(colnames(df_base), colnames(df_keys))%in%c("subjectnbr")))
stopifnot(all(!get.dict(df_base)[,'source_file']==""))
df_prnt <- prep_df("prnt", decode_levels=TRUE, data_folder_path=path, drv_vars = TRUE)
stopifnot(all(intersect(colnames(df_prnt), colnames(df_keys))%in%c("subjectnbr")))
stopifnot(all(!get.dict(df_prnt)[,'source_file']==""))
df_outc <- prep_df("outc", decode_levels=TRUE, data_folder_path=path, drv_vars = TRUE)
stopifnot(all(intersect(colnames(df_outc), colnames(df_keys))%in%c("subjectnbr")))
stopifnot(all(!get.dict(df_outc)[,'source_file']==""))
df_died <- prep_df("died", decode_levels=TRUE, data_folder_path=path, drv_vars = TRUE)
stopifnot(all(intersect(colnames(df_died), colnames(df_keys))%in%c("subjectnbr")))
stopifnot(all(!get.dict(df_died)[,'source_file']==""))
df_exit <- prep_df("exit", decode_levels=TRUE, data_folder_path=path, drv_vars = TRUE)
stopifnot(all(intersect(colnames(df_exit), colnames(df_keys))%in%c("subjectnbr")))
stopifnot(all(!get.dict(df_exit)[,'source_file']==""))
df_meds <- prep_df("meds_daily", data_folder_path=path, drv_vars = TRUE)
# write.csv(df_meds, "./data/df_meds_daily_org.csv", row.names = FALSE)
stopifnot(all(intersect(colnames(df_meds), colnames(df_keys))%in%c("subjectnbr", "ts")))
stopifnot(all(!get.dict(df_meds)[,'source_file']==""))
df_dscg <- prep_df("dscg", decode_levels=TRUE, data_folder_path=path, drv_vars = TRUE)
stopifnot(all(intersect(colnames(df_dscg), colnames(df_keys))%in%c("subjectnbr")))
stopifnot(all(!get.dict(df_dscg)[,'source_file']==""))
df_brea <- prep_df("brea", decode_levels=TRUE, data_folder_path=path, drv_vars = TRUE)
stopifnot(all(intersect(colnames(df_brea), colnames(df_keys))%in%c("subjectnbr")))
stopifnot(all(!get.dict(df_brea)[,'source_file']==""))
df_brla <- prep_df("brla", decode_levels=TRUE, data_folder_path=path, drv_vars = TRUE)
stopifnot(all(intersect(colnames(df_brla), colnames(df_keys))%in%c("subjectnbr")))
stopifnot(all(!get.dict(df_brla)[,'source_file']==""))
df_outc_drvd <- prep_df("outc_drvd", decode_levels=TRUE, data_folder_path=path, drv_vars = TRUE)
write.csv(df_outc_drvd, "./data/df_outc_drvd.csv", row.names = FALSE)
stopifnot(all(intersect(colnames(df_outc_drvd), colnames(df_keys))%in%c("subjectnbr")))
stopifnot(all(!get.dict(df_outc_drvd)[,'source_file']==""))
df_ques <- prep_df("ques", decode_levels=TRUE, data_folder_path=path, drv_vars = TRUE)
stopifnot(all(intersect(colnames(df_ques), colnames(df_keys))%in%c("subjectnbr")))
stopifnot(all(!get.dict(df_ques)[,'source_file']==""))

df_merged <- merge_with_dict(x=df_keys, y=df_resp, all.x=TRUE)
stopifnot(all(!get.dict(df_merged)[,'source_file']==""))
df_merged <- merge_with_dict(x=df_merged, y=df_meds, all.x=TRUE)
stopifnot(all(!get.dict(df_merged)[,'source_file']==""))
df_merged <- merge_with_dict(x=df_merged, y=df_base, all.x=TRUE)
stopifnot(all(!get.dict(df_merged)[,'source_file']==""))
df_merged <- merge_with_dict(x=df_merged, y=df_prnt, all.x=TRUE)
stopifnot(all(!get.dict(df_merged)[,'source_file']==""))
df_merged <- merge_with_dict(x=df_merged, y=df_outc, all.x=TRUE)
stopifnot(all(!get.dict(df_merged)[,'source_file']==""))
df_merged <- merge_with_dict(x=df_merged, y=df_died, all.x=TRUE)
stopifnot(all(!get.dict(df_merged)[,'source_file']==""))
df_merged <- merge_with_dict(x=df_merged, y=df_exit, all.x=TRUE)
stopifnot(all(!get.dict(df_merged)[,'source_file']==""))
df_merged <- merge_with_dict(x=df_merged, y=df_dscg, all.x=TRUE)
stopifnot(all(!get.dict(df_merged)[,'source_file']==""))
df_merged <- merge_with_dict(x=df_merged, y=df_brea, all.x=TRUE)
stopifnot(all(!get.dict(df_merged)[,'source_file']==""))
df_merged <- merge_with_dict(x=df_merged, y=df_brla, all.x=TRUE)
stopifnot(all(!get.dict(df_merged)[,'source_file']==""))
df_merged <- merge_with_dict(x=df_merged, y=df_outc_drvd, all.x=TRUE)
stopifnot(all(!get.dict(df_merged)[,'source_file']==""))
df_merged <- merge_with_dict(x=df_merged, y=df_ques, all.x=TRUE)
stopifnot(all(!get.dict(df_merged)[,'source_file']==""))
df_merged <- derive_vars(df_merged)
stopifnot(all(!get.dict(df_merged)[,'source_file']==""))

# 
# dictionary <- get.dict(df_merged)
# write.csv(dictionary,"./data/dict_data_final_redcap.csv",row.names=FALSE)
# write.csv(df_merged, "./data/data_final_redcap.csv", row.names=FALSE)
# dict_sbj <- dictionary[which(dictionary$unique_per_sbj=="TRUE"),]
# df_merged_sbj <- distinct(df_merged[,dict_sbj$varname] )
# write.csv(dict_sbj,"./data/dict_data_final_redcap_sbj.csv",row.names=FALSE)
# write.csv(df_merged_sbj, "./data/data_final_redcap_sbj.csv", row.names=FALSE)


dictionary <- get.dict(df_merged)
write_parquet(dictionary, "./data/dict_data_final_redcap.parquet")
write_parquet(df_merged, "./data/data_final_redcap.parquet")
dict_sbj <- dictionary[which(dictionary$unique_per_sbj == "TRUE"), ]
df_merged_sbj <- distinct(df_merged[, dict_sbj$varname])
write_parquet(dict_sbj, "./data/dict_data_final_redcap_sbj.parquet")
write_parquet(df_merged_sbj, "./data/data_final_redcap_sbj.parquet")