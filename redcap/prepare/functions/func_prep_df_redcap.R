
prep_df_redcap <- function(df_name="base", decode_levels=FALSE, data_folder_path="./data", drv_vars=TRUE){

  # --- initiate dataframe object to return ---
  df <- c()

  if (df_name %in% c("base", "prnt", "meds", "brea", "brla", "resp", "exit", "dscg", "outc", "died", "ques")){
    # load original data and dictionary
    df_org <- read.csv(paste0(data_folder_path,'/',df_name,'.csv'), stringsAsFactors = FALSE)
    dict <- read.csv(paste0(data_folder_path,'/dict_',df_name,'.csv'), stringsAsFactors = FALSE)
    
    # group column names by type
    key_col <- as.character(dict$varname[dict$type=='key'])
    fct_col <- as.character(dict$varname[dict$type=='fct'])
    num_col <- as.character(dict$varname[dict$type=='num']) # note: not-number values will be coerced to NA
    tim_col <- as.character(dict$varname[dict$type=='tim'])
    dat_col <- as.character(dict$varname[dict$type=='dat'])
    
    # subset
    df <- df_org[,c(key_col,fct_col,num_col,tim_col,dat_col)]
    
    # fix missing value
    df[df==""] <- NA # data cannot have ""
    dict[is.na(dict)] <- "" # dict cannot have NA
    
    # fix variable type
    df[key_col] <- lapply(df[key_col], as.character) # key
    df[fct_col] <- lapply(df[fct_col], as.character) # factor
    df[fct_col] <- lapply(df[fct_col], as.factor)
    df[num_col] <- lapply(df[num_col], as.numeric) # numeric 
    df[dat_col] <- lapply(df[dat_col], as.character) # date
    df[dat_col] <- lapply(df[dat_col], as.Date)
    
    # fix levels for factor vars if possible
    df <- fix_vars(df)
    
    # decode levels in factor vars if possible
    if (decode_levels){
      df <- decode_levels(df)
    }
    
    # add dictionary info if possible
    df <- assign.dict(df, dict)
    
  }
  
  # ---- prepare new variables if possible ----
  if (drv_vars){
    df_final <- derive_vars(df, decode_levels)
  }else{
    df_final <- df
  }
  
  
  # --- return dataframe object ---- 
  return(df_final)
  
}

