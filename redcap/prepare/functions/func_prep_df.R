# ---- prepare raw dataframe ----
prep_df <- function(df_name, decode_levels=FALSE, data_folder_path="./data", drv_vars=TRUE){
  
  # --- initiate dataframe object to return ---
  df <- c()
  
  # ---- redcap  ----
  if (df_name %in% c("keys") ){
    df <- prep_df_keys(data_folder_path)
  }
  if (df_name %in% c("base", "prnt", "meds", 
                     "brea", "brla", "resp", "exit", 
                     "dscg", "died", "outc", "ques")){
    df <- prep_df_redcap(df_name, decode_levels, data_folder_path, drv_vars=drv_vars)
  }
  
  if (df_name=="meds_daily"){
    df <- prep_df_meds_daily(data_folder_path)
  }
  if (df_name=="outc_drvd"){
    df <- prep_df_outc_drvd(decode_levels,data_folder_path=data_folder_path)
  }
  
  
  # fix variable attrs
  for (var in colnames(df)){
    attr(df[,var], "varname") <- var
    if(is.null(attr(df[,var], "source_file")) ) attr(df[,var], "source_file") <- df_name
    attr(df[,var], "source_file") <- ifelse(attr(df[,var], "source_file")=="drvd", "drvd", df_name)
    if (endsWith(var, "_factor") & gsub("_factor", "", var)%in%colnames(df)) {
      # fill label
      attr(df[,var], "label") <- paste0(as.character( attr( df[,gsub("_factor", "", var)], "label")), " (EN)" )
      # sync all attrs left
      for (attrname in setdiff(names(attributes(df[,gsub("_factor", "", var)])), c("levels","class","varname", "label", "unit")) ){
        attr(df[,var],attrname) <- as.character(attr( df[,gsub("_factor", "", var)], attrname))
      }
    }
  }
  
  # --- return dataframe object ---- 
  return(df)
}
