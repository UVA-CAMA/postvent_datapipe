rm(list = ls())

# ---- set working directory ----
tryCatch(setwd(dirname(rstudioapi::getSourceEditorContext()$path)),
         error = function(e) message("Could not auto-detect script path. Set working directory to BAP/prepare/ before running."))

library(dplyr)
library(arrow)

bap_csv_path = "../data" # bap csv data path
source("func_dictup.R")
df_merged <- NULL # initiate the final table

# 2nd big run csv list after TTT
bapcsvlist <- c("PeriodicBreathing_v3_agg_daily_CT_0_86400.csv",
                "Brady_80_v4_agg_daily_CT_5_86400.csv",
                "Desat_75_v4_agg_daily_CT_10_300.csv",
                "Desat_80_v4_agg_daily_CT_10_300.csv",
                "Desat_85_v4_agg_daily_CT_10_300.csv",
                "Desat_90_v4_agg_daily_CT_10_300.csv",
                "Desat_95_v4_agg_daily_CT_10_300.csv", # this is the example
                # "Desat_75_v4_agg_daily_CT_10_86400.csv",
                # "Desat_80_v4_agg_daily_CT_10_86400.csv",
                # "Desat_85_v4_agg_daily_CT_10_86400.csv",
                # "Desat_90_v4_agg_daily_CT_10_86400.csv",
                # "Desat_95_v4_agg_daily_CT_10_86400.csv",
                "Apnea_v3_agg_daily_CT_10_86400.csv",
                "Apnea_v3_agg_daily_CT_20_86400.csv",
                "ABD_v3_agg_daily_CT_0_86400.csv",
                "ABD_v3_agg_daily_CT_10_86400.csv",
                "Hyperoxemia_98_v1_agg_daily_CT_0_86400.csv",
                "Hyperoxemia_95_v1_agg_daily_CT_0_86400.csv"
)

for (csvname in bapcsvlist){
  try({
    # prepare event name string
    event_org <- strsplit(csvname,"_agg_daily_CT_")[[1]][1]
    event_name <- gsub("_v[0-9]","",event_org)
    dur_def <- gsub("86400","inf",gsub(".csv","",strsplit(csvname,"_agg_daily_CT_")[[1]][2]))
    event <- paste0(event_name,"_",dur_def)
    
    # prepare event label string
    event_label <- paste0(event_name, paste0(" [",gsub("_", "s, ",dur_def),"s]"))
    
    print(paste0("----------------- ", event, " ---------------------"))
    
    df_bap <- read.csv(paste0(bap_csv_path,"/",csvname), stringsAsFactors = FALSE)
    
    df_bap$subjectnbr <- as.character(df_bap$id)
    if(!is.null(df_bap$timekey)){
      df_bap$ts <- as.character(as.Date(as.character( df_bap$timekey ), format = "%d-%h-%Y"))
    }
    if(!is.null(df_bap$events_count)){
      df_bap[,paste0(event,"_event_count")] <- df_bap$events_count
      attr(df_bap[,paste0(event,"_event_count")], "varname") <- paste0(event,"_event_count")
      attr(df_bap[,paste0(event,"_event_count")], "label") <- paste0(event_label," count per day (raw)")
      attr(df_bap[,paste0(event,"_event_count")], "type") <- "num"
      attr(df_bap[,paste0(event,"_event_count")], "unit") <- ""
      attr(df_bap[,paste0(event,"_event_count")], "unique_per_sbj") <- FALSE
    }
    if(!is.null(df_bap$total_event_duration_s)){
      df_bap[,paste0(event,"_event_dur_sec")] <- df_bap$total_event_duration_s
      attr(df_bap[,paste0(event,"_event_dur_sec")], "varname") <- paste0(event,"_event_dur_sec")
      attr(df_bap[,paste0(event,"_event_dur_sec")], "label") <- paste0(event_label," duration(sec) per day (raw)")
      attr(df_bap[,paste0(event,"_event_dur_sec")], "type") <- "num"
      attr(df_bap[,paste0(event,"_event_dur_sec")], "unit") <- "second"
      attr(df_bap[,paste0(event,"_event_dur_sec")], "unique_per_sbj") <- FALSE

      df_bap[,paste0(event,"_event_dur_min")] <- df_bap$total_event_duration_s/60
      attr(df_bap[,paste0(event,"_event_dur_min")], "varname") <- paste0(event,"_event_dur_min")
      attr(df_bap[,paste0(event,"_event_dur_min")], "label") <- paste0(event_label," duration(min) per day (raw)")
      attr(df_bap[,paste0(event,"_event_dur_min")], "type") <- "num"
      attr(df_bap[,paste0(event,"_event_dur_min")], "unit") <- "minute"
      attr(df_bap[,paste0(event,"_event_dur_min")], "unique_per_sbj") <- FALSE

    }
    if(!is.null(df_bap$total_avail_duration_s)){
      df_bap[,paste0(event,"_avail_dur_sec")] <- df_bap$total_avail_duration_s
      attr(df_bap[,paste0(event,"_avail_dur_sec")], "varname") <- paste0(event,"_avail_dur_sec")
      attr(df_bap[,paste0(event,"_avail_dur_sec")], "label") <- paste0(event_label," signal available(sec) per day")
      attr(df_bap[,paste0(event,"_avail_dur_sec")], "type") <- "num"
      attr(df_bap[,paste0(event,"_avail_dur_sec")], "unit") <- "second"
      attr(df_bap[,paste0(event,"_avail_dur_sec")], "unique_per_sbj") <- FALSE
      
      
      df_bap[,paste0(event,"_dpd_min")] <- df_bap$total_event_duration_s/df_bap$total_avail_duration_s*24*60
      attr(df_bap[,paste0(event,"_dpd_min")], "varname") <- paste0(event,"_dpd_min")
      attr(df_bap[,paste0(event,"_dpd_min")], "label") <- paste0(event_label, " duration(min) per day (norm)")
      attr(df_bap[,paste0(event,"_dpd_min")], "type") <- "num"
      attr(df_bap[,paste0(event,"_dpd_min")], "unit") <- "minute"
      attr(df_bap[,paste0(event,"_dpd_min")], "unique_per_sbj") <- FALSE
      
      df_bap[,paste0(event,"_cpd")] <- (df_bap$events_count/df_bap$total_avail_duration_s)*24*60*60
      attr(df_bap[,paste0(event,"_cpd")], "varname") <- paste0(event,"_cpd")
      attr(df_bap[,paste0(event,"_cpd")], "label") <- paste0(event_label, " count per day (norm)")
      attr(df_bap[,paste0(event,"_cpd")], "type") <- "num"
      attr(df_bap[,paste0(event,"_cpd")], "unit") <- ""
      attr(df_bap[,paste0(event,"_cpd")], "unique_per_sbj") <- FALSE
      
      df_bap[,paste0(event,"_dpe")] <- df_bap$total_event_duration_s/df_bap$events_count
      df_bap[which(df_bap$events_count==0), paste0(event,"_dpe")] <- 0
      attr(df_bap[,paste0(event,"_dpe")], "varname") <- paste0(event,"_dpe")
      attr(df_bap[,paste0(event,"_dpe")], "label") <- paste0(event_label, " duration(sec) per event")
      attr(df_bap[,paste0(event,"_dpe")], "type") <- "num"
      attr(df_bap[,paste0(event,"_dpe")], "unit") <- "sec"
      attr(df_bap[,paste0(event,"_dpe")], "unique_per_sbj") <- FALSE
      
    }
    df_bap <- df_bap %>% select(contains(event),subjectnbr,ts) %>% as.data.frame()
    
    if(is.null(df_merged)) {
      df_merged <- df_bap
    }else{
      df_merged <- merge_with_dict(df_merged, df_bap, all.x = TRUE)
    }
    print(dim(df_merged))
    print(df_merged %>%
            select(all_of(intersect(colnames(df_merged),c(paste0(event,"_event_count"), paste0(event,"_avail_dur_sec") )) )) %>%
            summarise_all(list(count = ~sum(!is.na(.)))))
    
  },silent = T)
}

for (var in setdiff(colnames(df_merged),c("subjectnbr", "ts_utc", "ts")) ) {
  attr(df_merged[,var], "source_file") <- "bap"
}
df_merged <- df_merged[,setdiff(colnames(df_merged),"ts_utc")]%>% arrange(subjectnbr,ts)
dictionary <- get.dict(df_merged)
# write.csv(dictionary, paste0(bap_csv_path,"/dict_data_final_bap.csv"), row.names=FALSE)
# write.csv(df_merged, paste0(bap_csv_path,"/data_final_bap.csv"), row.names=FALSE)
write_parquet(dictionary, paste0(bap_csv_path, "/dict_data_final_bap.parquet"))
write_parquet(df_merged, paste0(bap_csv_path, "/data_final_bap.parquet"))


