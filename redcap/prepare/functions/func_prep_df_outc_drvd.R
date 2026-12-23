prep_df_outc_drvd <- function(decode_levels=FALSE, data_folder_path="./data"){
  
  df_base <- prep_df_redcap("base", data_folder_path=data_folder_path)[,c('subjectnbr','baby_dob','ga_days')]
  df_exit <- prep_df_redcap("exit", data_folder_path=data_folder_path)
  df_dscg <- prep_df_redcap("dscg", data_folder_path=data_folder_path)
  df_resp <- prep_df_redcap("resp", data_folder_path=data_folder_path)[,c('subjectnbr', 'dtresp','suppox_ynunk', 'suppox_nosupp')]
  #df_meds_daily_org <- prep_df_meds_daily(data_folder_path=data_folder_path)#4/21
  #write.csv(df_meds_daily_org,"./data/df_meds_daily_org.csv",row.names = FALSE)
  df_meds_daily_org <- read.csv("./data/df_meds_daily_org.csv",stringsAsFactors = FALSE)
  df_meds_daily <- df_meds_daily_org[,c('subjectnbr','ts', paste0("medlist___",c(1:15),"___doses_tag"))]
  colnames(df_meds_daily) <- c('subjectnbr','ts', paste0("medlist___",c(1:15)))
  df_base  <- subset_df(df_base, "40w")

  
  # initiate dataframe to save results
  df <- data.frame(subjectnbr=intersect(df_base$subjectnbr, df_exit$subjectnbr))
  # default primary outcome column
  df$primary_outcome <- NA 
  df$died_b40___tag <- 0 # died before 40w 
  
  df$meds_b40___tag <- 0 # discharge before 40w but on meds
  df$supp_b40___tag <- 0 # discharge before 40w but on resp support
  df$none_b40___tag <- 0 # discharge before 40w and no death, no meds, no supp
  
  df$meds_a40___tag <- 0 # discharge after 40w and on meds on W40D1
  df$supp_a40___tag <- 0 # discharge after 40w and on resp support on W40D1
  df$none_a40___tag <- 0 # discharge after 40w and no death, no meds, no supp
  
  error_message <- c()
  
  for (id in intersect(df_base$subjectnbr, df_exit$subjectnbr)){
   
    tryCatch({
      # subset dataframes for this subject
      df_base_id <- df_base[df_base$subjectnbr==id,]
      df_exit_id <- df_exit[df_exit$subjectnbr==id,]
      df_dscg_id <- df_dscg[df_dscg$subjectnbr==id,]
      df_resp_id <- df_resp[df_resp$subjectnbr==id,]
      df_meds_daily_id <- df_meds_daily[df_meds_daily$subjectnbr==id,]
      
      start_date <- df_base_id$baby_dob
      exit_date <- df_exit_id$exit_date
      ga_days <- df_base_id$ga_days
      
      if(!is.na(start_date) & !is.na(exit_date)){
       
        # find the last date of 40 weeks pma 
        pma_40w_date <- NA
        pma_40w_date <- as.Date(start_date) + 40*7 - as.numeric(ga_days)
        
        # clean indicator
        resp_supp <- NA
        resp_meds <- NA
        
        # Is exit_date prior to date baby turned 40 weeks PMA: yes or no
        if (exit_date < pma_40w_date) {
          
          # is died
          if (df_exit_id$exit_reason %in% c(4)){ #! NA == 4 -> NA
            df$primary_outcome[which(df$subjectnbr==id)] <- 2
            df$died_b40___tag[which(df$subjectnbr==id)] <- 1
          }
          
          if (df_exit_id$exit_reason %in% c(1,2,3)){
            
            if ( df_dscg_id$techexit___1==1 | df_dscg_id$techexit___2==1 | df_dscg_id$techexit___7==1 | df_dscg_id$techexit___8==1 | df_dscg_id$techexit___10==1 | df_dscg_id$techexit___9==1 ){ # | df_dscg_id$techexit___9==1 "other, specify = not resp tech "
              resp_supp <- FALSE
            }
            if ( df_dscg_id$techexit___3==1 | df_dscg_id$techexit___4==1 | df_dscg_id$techexit___5==1 | df_dscg_id$techexit___6==1){
              resp_supp <- TRUE
            }
            if( df_dscg_id$medexit___6==1 | df_dscg_id$medexit___7==1 | df_dscg_id$medexit___8==1 | df_dscg_id$medexit___10==1 | df_dscg_id$medexit___12==1 | df_dscg_id$medexit___11==1 ){ # | df_dscg_id$medexit___11==1 "other, specify = not resp meds"
              resp_meds <- FALSE
            }
            if( df_dscg_id$medexit___1==1 | df_dscg_id$medexit___2==1 | df_dscg_id$medexit___3==1 | df_dscg_id$medexit___4==1 | df_dscg_id$medexit___5==1 | df_dscg_id$medexit___9==1 ){
              resp_meds <- TRUE
            }
            if (is.na(resp_meds)) {
              print(paste0("unknown meds (discharge before 40w): ",id))
              error_message <- c(error_message, paste0("unknown meds (discharge before 40w): ",id))
            }
            if (is.na(resp_supp)) {
              print(paste0("unknown supp (discharge before 40w): ",id))
              error_message <- c(error_message, paste0("unknown supp (discharge before 40w): ",id))
            }
            if (resp_supp | resp_meds){
              df$primary_outcome[which(df$subjectnbr==id)] <- 2
            }
            if (!resp_supp & !resp_meds){
              df$primary_outcome[which(df$subjectnbr==id)] <- 1
            }
            
            if(resp_supp) df$supp_b40___tag[which(df$subjectnbr==id)] <-1
            if(resp_meds) df$meds_b40___tag[which(df$subjectnbr==id)] <-1
            if(!resp_supp & !resp_meds) df$none_b40___tag[which(df$subjectnbr==id)] <-1

          }
          
        } else {
          
          
          # get 40w pma date resp and meds record
          df_resp_id_pma_40w <- df_resp_id[df_resp_id$dtresp==pma_40w_date,]
          df_meds_id_pma_40w <- df_meds_daily_id[df_meds_daily_id$ts==pma_40w_date,]
          
          # Check suppox_ynunkand suppox_nosupp on date baby turned 40 weeks PMA
          suppox_ynunk_pma_40w <- NA
          suppox_nosupp_pma_40w <- NA
          suppox_ynunk_pma_40w <- df_resp_id_pma_40w$suppox_ynunk
          suppox_nosupp_pma_40w <- df_resp_id_pma_40w$suppox_nosupp
          
          if (suppox_ynunk_pma_40w%in%c(2) & suppox_nosupp_pma_40w%in%c(2)){
            resp_supp <- FALSE
          }
          if (suppox_ynunk_pma_40w%in%c(1) | suppox_nosupp_pma_40w%in%c(1)){
            resp_supp <- TRUE
          }
          # Check medlist on date baby turned 40 weeks PMA
          if ( rowSums(df_meds_id_pma_40w %>% select(starts_with("medlist___")))==0){
            resp_meds <- FALSE
          }
          if( df_meds_id_pma_40w$medlist___7>0 | df_meds_id_pma_40w$medlist___8>0 | df_meds_id_pma_40w$medlist___9>0 | df_meds_id_pma_40w$medlist___10>0 | df_meds_id_pma_40w$medlist___13>0 | df_meds_id_pma_40w$medlist___15>0 ){
            resp_meds <- FALSE
          }
          if( df_meds_id_pma_40w$medlist___1>0 | df_meds_id_pma_40w$medlist___2>0 | df_meds_id_pma_40w$medlist___3>0 | df_meds_id_pma_40w$medlist___5>0 | df_meds_id_pma_40w$medlist___6>0 | df_meds_id_pma_40w$medlist___11>0 | df_meds_id_pma_40w$medlist___12>0 | df_meds_id_pma_40w$medlist___14>0 ){
            resp_meds <- TRUE
          }
          if (is.na(resp_meds)) {
            print(paste0("unknown meds (discharge after 40w): ",id))
            error_message <- c(error_message, paste0("unknown meds (discharge after 40w): ",id))
          }
          if (is.na(resp_supp)) {
            print(paste0("unknown supp (discharge after 40w): ",id))
            error_message <- c(error_message, paste0("unknown supp (discharge after 40w): ",id))
          }
          if (resp_supp | resp_meds){
            df$primary_outcome[which(df$subjectnbr==id)] <- 2
          }
          if (!resp_supp & !resp_meds){
            df$primary_outcome[which(df$subjectnbr==id)] <- 1
          }
          
          if(resp_supp) df$supp_a40___tag[which(df$subjectnbr==id)] <-1
          if(resp_meds) df$meds_a40___tag[which(df$subjectnbr==id)] <-1
          if(!resp_supp & !resp_meds) df$none_a40___tag[which(df$subjectnbr==id)] <-1
          
        }
      }
    }, error = function(e){ 
      print(id)
      print(paste0("discharge before 40w ",exit_date < pma_40w_date ))
      print(df_exit_id$exit_reason)
      
      print(e) 
      } )
  }
  
  #write.csv(df, "outcome_breakdown.csv", row.names = FALSE)
  error_df <- data.frame(error_message=error_message)
  #write.csv(error_df,"error_message.csv", row.names = FALSE)
  
  
  df$outcome_supp_tag <- df$supp_b40___tag + df$supp_a40___tag
  attr(df$outcome_supp_tag,"varname")  <- "outcome_supp_tag"
  attr(df$outcome_supp_tag,"label")  <- "Unfavorable (resp support) "
  attr(df$outcome_supp_tag,"type")  <- "fct"
  attr(df$outcome_supp_tag,"unit")  <- "tag01"
  attr(df$outcome_supp_tag,"unique_per_sbj")  <- TRUE
  attr(df$outcome_supp_tag,"source_file") <- "drvd"
  
  
  df$outcome_meds_tag <- df$meds_b40___tag + df$meds_a40___tag
  attr(df$outcome_meds_tag,"varname")  <- "outcome_meds_tag"
  attr(df$outcome_meds_tag,"label")  <- "Unfavorable (medication)"
  attr(df$outcome_meds_tag,"type")  <- "fct"
  attr(df$outcome_meds_tag,"unit")  <- "tag01"
  attr(df$outcome_meds_tag,"unique_per_sbj")  <- TRUE
  attr(df$outcome_meds_tag,"source_file") <- "drvd"
  
  
  
  # fix levels for factor vars if possible
  df <- fix_vars(df)
  
  # decode levels in factor vars if possible
  if (decode_levels){
    df <- decode_levels(df)
    label(df$primary_outcome_factor) <- "Primary Outcome (Calculated)"
  }
  
  # rename derived outcome to distinguish from redcap downloaded one
  df$primary_outcome_drvd <- df$primary_outcome
  attr(df$primary_outcome_drvd, "label") <- "Primary Outcome (Calculated)"
  attr(df$primary_outcome_drvd,"type")  <- "fct"
  attr(df$primary_outcome_drvd,"unit")  <- ""
  attr(df$primary_outcome_drvd,"varname")  <- "primary_outcome_drvd"
  attr(df$primary_outcome_drvd,"unique_per_sbj")  <- TRUE
  attr(df$primary_outcome_drvd,"source_file") <- "drvd"
  
  df$primary_outcome_drvd_factor <- df$primary_outcome_factor
  #df <- df[,c('subjectnbr', 'primary_outcome_drvd','outcome_meds_tag','outcome_supp_tag')]
  
  # add detailed outcome category
  attr(df$supp_b40___tag, "label") <- "Supp at discharge(<40w)"
  attr(df$supp_b40___tag,"type")  <- "fct"
  attr(df$supp_b40___tag,"unit")  <- "tag01"
  attr(df$supp_b40___tag,"varname")  <- "supp_b40___tag"
  attr(df$supp_b40___tag,"unique_per_sbj")  <- TRUE
  attr(df$supp_b40___tag,"source_file") <- "drvd"
  
  # rename derived outcome to distinguish from redcap downloaded one
  attr(df$meds_b40___tag, "label") <- "Meds at discharge(<40w)"
  attr(df$meds_b40___tag,"type")  <- "fct"
  attr(df$meds_b40___tag,"unit")  <- "tag01"
  attr(df$meds_b40___tag,"varname")  <- "meds_b40___tag"
  attr(df$meds_b40___tag,"unique_per_sbj")  <- TRUE
  attr(df$meds_b40___tag,"source_file") <- "drvd"
 
   # add detailed outcome category
  attr(df$supp_a40___tag, "label") <- "Supp on w40d1 and discharge after"
  attr(df$supp_a40___tag,"type")  <- "fct"
  attr(df$supp_a40___tag,"unit")  <- "tag01"
  attr(df$supp_a40___tag,"varname")  <- "supp_a40___tag"
  attr(df$supp_a40___tag,"unique_per_sbj")  <- TRUE
  attr(df$supp_a40___tag,"source_file") <- "drvd"
  
  # rename derived outcome to distinguish from redcap downloaded one
  attr(df$meds_a40___tag, "label") <- "Meds on w40d1 and discharge after"
  attr(df$meds_a40___tag,"type")  <- "fct"
  attr(df$meds_a40___tag,"unit")  <- "tag01"
  attr(df$meds_a40___tag,"varname")  <- "meds_a40___tag"
  attr(df$meds_a40___tag,"unique_per_sbj")  <- TRUE
  attr(df$meds_a40___tag,"source_file") <- "drvd"
  
  attr(df$died_b40___tag, "label") <- "Death before or at 40 weeks PMA"
  attr(df$died_b40___tag,"type")  <- "fct"
  attr(df$died_b40___tag,"unit")  <- "tag01"
  attr(df$died_b40___tag,"varname")  <- "died_b40___tag"
  attr(df$died_b40___tag,"unique_per_sbj")  <- TRUE
  attr(df$died_b40___tag,"source_file") <- "drvd"

  
  # ----- print ----
  df$supponly_b40 <- ifelse(df$supp_b40___tag==1&df$meds_b40___tag==0, 1, 0) # supp only < 40
  df$medsonly_b40 <- ifelse(df$supp_b40___tag==0&df$meds_b40___tag==1, 1, 0) # meds only < 40
  df$suppmedsboth_b40 <- ifelse(df$supp_b40___tag==1&df$meds_b40___tag==1, 1, 0) # supp+meds < 40
  df$supponly_a40 <- ifelse(df$supp_a40___tag==1&df$meds_a40___tag==0, 1, 0) # supp only >= 40
  df$medsonly_a40 <- ifelse(df$supp_a40___tag==0&df$meds_a40___tag==1, 1, 0) # meds only >= 40
  df$suppmedsboth_a40 <- ifelse(df$supp_a40___tag==1&df$meds_a40___tag==1, 1, 0) # supp+meds >= 40
  df$none_b40___tag # none < 40
  df$none_a40___tag # none >= 40
  
  attr(df$supponly_b40, "label") <- "Supp only at discharge(<40w)"
  attr(df$supponly_b40,"type")  <- "fct"
  attr(df$supponly_b40,"unit")  <- "tag01"
  attr(df$supponly_b40,"varname")  <- "supponly_b40"
  attr(df$supponly_b40,"unique_per_sbj")  <- TRUE
  attr(df$supponly_b40,"source_file") <- "drvd"
  
  attr(df$medsonly_b40, "label") <- "Meds only at discharge(<40w)"
  attr(df$medsonly_b40,"type")  <- "fct"
  attr(df$medsonly_b40,"unit")  <- "tag01"
  attr(df$medsonly_b40,"varname")  <- "medsonly_b40"
  attr(df$medsonly_b40,"unique_per_sbj")  <- TRUE
  attr(df$medsonly_b40,"source_file") <- "drvd"
  
  attr(df$suppmedsboth_b40, "label") <- "Both Meds and Supp at discharge(<40w)"
  attr(df$suppmedsboth_b40,"type")  <- "fct"
  attr(df$suppmedsboth_b40,"unit")  <- "tag01"
  attr(df$suppmedsboth_b40,"varname")  <- "suppmedsboth_b40"
  attr(df$suppmedsboth_b40,"unique_per_sbj")  <- TRUE
  attr(df$suppmedsboth_b40,"source_file") <- "drvd"
  
  attr(df$supponly_a40, "label") <- "Supp only on w40d1 and discharge after"
  attr(df$supponly_a40,"type")  <- "fct"
  attr(df$supponly_a40,"unit")  <- "tag01"
  attr(df$supponly_a40,"varname")  <- "supponly_a40"
  attr(df$supponly_a40,"unique_per_sbj")  <- TRUE
  attr(df$supponly_a40,"source_file") <- "drvd"
  
  attr(df$medsonly_a40, "label") <- "Meds only on w40d1 and discharge after"
  attr(df$medsonly_a40,"type")  <- "fct"
  attr(df$medsonly_a40,"unit")  <- "tag01"
  attr(df$medsonly_a40,"varname")  <- "medsonly_a40"
  attr(df$medsonly_a40,"unique_per_sbj")  <- TRUE
  attr(df$medsonly_a40,"source_file") <- "drvd"
  
  attr(df$suppmedsboth_a40, "label") <- "Both Meds and Supp on w40d1 and discharge after"
  attr(df$suppmedsboth_a40,"type")  <- "fct"
  attr(df$suppmedsboth_a40,"unit")  <- "tag01"
  attr(df$suppmedsboth_a40,"varname")  <- "suppmedsboth_a40"
  attr(df$suppmedsboth_a40,"unique_per_sbj")  <- TRUE
  attr(df$suppmedsboth_a40,"source_file") <- "drvd"
  
  attr(df$none_b40___tag, "label") <- "Favorable and discharge before 40w"
  attr(df$none_b40___tag,"type")  <- "fct"
  attr(df$none_b40___tag,"unit")  <- "tag01"
  attr(df$none_b40___tag,"varname")  <- "none_b40___tag"
  attr(df$none_b40___tag,"unique_per_sbj")  <- TRUE
  attr(df$none_b40___tag,"source_file") <- "drvd"
  
  attr(df$none_a40___tag, "label") <- "Favorable and discharge after 40w"
  attr(df$none_a40___tag,"type")  <- "fct"
  attr(df$none_a40___tag,"unit")  <- "tag01"
  attr(df$none_a40___tag,"varname")  <- "none_a40___tag"
  attr(df$none_a40___tag,"unique_per_sbj")  <- TRUE
  attr(df$none_a40___tag,"source_file") <- "drvd"
  
  
  return(df)
}



# 2123 – Antimicrobials– NON-respiratory
# 3073 - propranolol– NON-respiratory
# 3236 - Ultimate Flora– NON-respiratory
# 4001 - ursodiol– NON-respiratory
# 4065- propranolol– NON-respiratory
# 4087 – Amlodipine- NON-respiratory
# 4157 - propranolol– NON-respiratory
