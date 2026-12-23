# ---- prepare keys data frame (subjectnbr, ts, ts_utc) ----
prep_df_keys <- function(data_folder_path) {
  
  # ---- get starting date from baseline dataset ----
  df_base <- prep_df_redcap("base", data_folder_path=data_folder_path)[,c('subjectnbr','baby_dob','baby_time','redcap_data_access_group','ga_days')]
  
  # ---- get exiting date from exit dataset ----
  df_exit <- prep_df_redcap("exit", data_folder_path=data_folder_path)
  
  # ---- generate keys dataframe ----
  df <- data.frame()
  for (id in unique(df_base$subjectnbr)){
    start <- df_base$baby_dob[df_base$subjectnbr==id]
    exit <- if (id %in% df_exit$subjectnbr) df_exit$exit_date[df_exit$subjectnbr==id] else NA
    ga_days <- df_base$ga_days[df_base$subjectnbr==id]
   
    if(!is.na(start)){
      # if exit_date is missing (data still being collected), cap at today
      if (is.na(exit)) exit <- Sys.Date()
      
      # exit40w <- as.Date(start) + 40*7 - as.numeric(ga_days)# find the last date of 40 weeks pma 
      df_id <- c()
      df_id$subjectnbr <- id
      df_id$ts <- as.Date(seq(from=start, to=exit, by="days"))#to=min(exit,exit40w), by="days"))
      df_id <- as.data.frame(df_id)
      df <- bind_rows(df, df_id)
    }
  } 
  
  df <- merge(df, df_base, by = "subjectnbr", all.x = TRUE)
  df <- derive_vars(df)
  df <- df[,intersect(colnames(df), c("subjectnbr", "ts", "ts_utc"))]
  
  attr(df$subjectnbr, "varname")<-"subjectnbr"
  attr(df$subjectnbr, "label")<-"PostVent study ID"
  attr(df$subjectnbr, "type")<-"key"
  attr(df$subjectnbr, "unit")<-""
  attr(df$subjectnbr, "unique_per_sbj")<-TRUE
  
  attr(df$ts, "varname")<-"ts"
  attr(df$ts, "label")<-"Calender date since birth (local)"
  attr(df$ts, "type")<-"key"
  attr(df$ts, "unit")<-""
  attr(df$ts, "unique_per_sbj")<-FALSE
  attr(df$ts, "source_file") <- "drvd"
  
  return(df)
}

