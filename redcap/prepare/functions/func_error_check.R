# ---- Description ----
# check dataframe quality, catch potential errors without stop running
# applicable on any dataframe object (raw, intermediate, merged...)

error_check <- function(data){
  
  # ---- keys ----
  # check 'ts' is continuous with 1 day step for each subject
  tryCatch(
    {
      var_lst <- c("ts")
      stopifnot(all(var_lst %in% colnames(data)))
      
      res_df <- data %>% 
        group_by(subjectnbr) %>% 
        arrange(ts) %>%
        mutate(ts_diff = c(1,diff(as.numeric(ts))), na.rm = TRUE) %>%
        filter(ts_diff!=1) %>%
        select(subjectnbr, ts) %>%
        distinct() %>%
        as.data.frame()
      
      if(nrow(res_df)!=0){
        cat("Error reason : baby date sequence is not continuous with 1 day step \n")
        cat("Error source :", var_lst, "\n")
        cat("Error location : \n")
        print(res_df)
        cat("\n")
      }
    },
    error = function(e) cat("Skip error check :", var_lst, "\n")
  )
  
  # ---- base ----
  # check unique baby per row if ts not in column 
  tryCatch(
    {
      var_lst = c('subjectnbr')
      stopifnot(is.null(data$ts))
      stopifnot(!is.null(data$subjectnbr))
      res_df <- data %>% group_by(subjectnbr) %>% filter(n() > 1) %>% select(subjectnbr)
      
      if(nrow(res_df)!=0){
        cat("Error reason : dataframe is not subject per row \n")
        cat("Error source :", var_lst, "\n")
        cat("Error location : \n")
        print(res_df)
        cat("\n")
      }
      
    },
    error = function(e) cat("Skip error check :", var_lst, "\n")
  )
  
  # check baby_dob not empty
  tryCatch(
    {
      var_lst <- c("baby_dob")
      stopifnot(all(var_lst %in% colnames(data)))
      
      res_df <- data %>% 
        filter(is.na(baby_dob)) %>%
        select(subjectnbr) %>%
        distinct() %>%
        as.data.frame()
      
      if(nrow(res_df)!=0){
        cat("Error reason : Baby date of birth missing \n")
        cat("Error source :", var_lst, "\n")
        cat("Error location : \n")
        print(res_df)
        cat("\n")
      }
      
    },
    error = function(e) cat("Skip error check :", var_lst, "\n")
  )
  # check baby_time not empty
  tryCatch(
    {
      var_lst <- c("baby_time")
      stopifnot(all(var_lst %in% colnames(data)))
      
      res_df <- data %>% 
        filter(is.na(baby_time)) %>%
        select(subjectnbr) %>%
        distinct() %>%
        as.data.frame()
      
      if(nrow(res_df)!=0){
        cat("Error reason : Baby time of birth missing \n")
        cat("Error source :", var_lst, "\n")
        cat("Error location : \n")
        print(res_df)
        cat("\n")
      }
      
    },
    error = function(e) cat("Skip error check :", var_lst, "\n")
  )
  
  # ---- prnt ----
  # check antenatal_comp only contains valid numeric values if not empty
  tryCatch(
    {
      var_lst <- c("antenatal_comp")
      stopifnot(all(var_lst %in% colnames(data)))
      res_df <- data %>%
        filter(!is.na(antenatal_comp)&!antenatal_comp%in%seq(0,10)) %>% 
        select(subjectnbr,antenatal_comp) %>%
        distinct() %>%
        as.data.frame()
      
      if(nrow(res_df)!=0){
        cat("Error reason : Invalid antenatal_comp(num) values if not empty \n")
        cat("Error source :", var_lst, "\n")
        cat("Error location : \n")
        print(res_df)
        cat("\n")
      }
    },error = function(e) cat("Skip error check :", var_lst, "\n")
  )
  
  # check antenatal_incomp only contains valid numeric values if not empty
  tryCatch(
    {
      var_lst <- c("antenatal_incomp")
      stopifnot(all(var_lst %in% colnames(data)))
      res_df <- data %>%
        filter(!is.na(antenatal_incomp)&!antenatal_incomp%in%seq(0,10)) %>% 
        select(subjectnbr,antenatal_incomp) %>%
        distinct() %>%
        as.data.frame()
      
      if(nrow(res_df)!=0){
        cat("Error reason : Invalid antenatal_incomp(num) values if not empty \n")
        cat("Error source :", var_lst, "\n")
        cat("Error location : \n")
        print(res_df)
        cat("\n")
      }
    },error = function(e) cat("Skip error check :", var_lst, "\n")
  )
  
  # check m_smokeppd should only contain valid numeric values by step of 0.05 if not empty
  tryCatch(
    {
      var_lst <- c("m_smokeppd")
      stopifnot(all(var_lst %in% colnames(data)))
      res_df <- data %>%
        filter(!is.na(m_smokeppd)&! round(m_smokeppd,2) %in% round(seq(0,10,by=0.05),2) ) %>% 
        select(subjectnbr,m_smokeppd) %>%
        distinct() %>%
        as.data.frame()
      
      if(nrow(res_df)!=0){
        cat("Error reason : Invalid m_smokeppd(num) values if not empty \n")
        cat("Error source :", var_lst, "\n")
        cat("Error location : \n")
        print(res_df)
        cat("\n")
      }
    },error = function(e) cat("Skip error check :", var_lst, "\n")
  )
  
  # ---- resp ----
  # check no gap in dtresp in valid baby key dates
  tryCatch(
    {
      var_lst <- c("dtresp","ts")
      stopifnot(all(var_lst %in% colnames(data)))
      res_df <- data %>% 
        filter(is.na(dtresp) & !is.na(ts)) %>% 
        select(subjectnbr, ts) %>%
        as.data.frame()
      
      if(nrow(res_df)!=0){
        cat("Error reason: Missing resp daily form \n")
        cat("Error source :", var_lst, "\n")
        cat("Error location : \n")
        print(res_df)
        cat("\n")
      }
    },
    error = function(e) cat("Skip error check :", var_lst, "\n")
  )
  
  # check IMV is unique on one day
  tryCatch(
    {
      var_lst <- c("cmv_map", "highfreq_map", "highfreqjet_map", "nava_map")
      stopifnot(all(var_lst %in% colnames(data)))
      
      res_df <- data %>% 
        select(subjectnbr, ts, all_of(var_lst)) %>%
        arrange(ts) %>%
        mutate_at(all_of(var_lst), list(avail = ~(ifelse(!is.na(.),1,0)))) %>%
        mutate(imv_map_avail = rowSums(across(ends_with("_avail")))) %>%
        select(subjectnbr, ts, imv_map_avail) %>%
        filter(imv_map_avail > 1) %>%
        select(subjectnbr, ts) %>%
        as.data.frame()
        
      
      
      if(nrow(res_df)!=0){
        cat("Error reason: daily IMV mode is not unique \n")
        cat("Error source :", var_lst, "\n")
        cat("Error location : \n")
        print(res_df)
        cat("\n")
      }
      
    },
    error = function(e) cat("Skip error check :", var_lst, "\n")
  )
  
  # check 2 methods to get daily on-off-resp status are consistent 
  tryCatch(
    {
      var_lst <- c("suppox_ynunk", "suppox_nosupp", "resp_today", "posair_ynunk")
      stopifnot(all(var_lst %in% colnames(data)))
      
      var_lst_ox <- c("suppox_ynunk", "suppox_nosupp")
      for (var in var_lst_ox){
        data[,paste0(var,"_on")] <- ifelse((data[,var]==1)&(!is.na(data[,var])),1,0)
      }
      df <- data %>% select(paste0(var_lst_ox,"_on")) %>% as.data.frame()
      idx_ox <- df[,1]|df[,2] # on resp rows based on oxygen
      
      var_lst_et <- c("resp_today", "posair_ynunk")
      for (var in var_lst_et){
        data[,paste0(var,"_on")] <- ifelse((data[,var]==1)&(!is.na(data[,var])),1,0)
      }
      df <- data %>% select(paste0(var_lst_et,"_on")) %>% as.data.frame()
      idx_et <- df[,1]|df[,2] # on resp rows based on oxygen
      
      res_df <- data[which(idx_et!=idx_ox), c('subjectnbr', 'ts')]
      
      if(nrow(res_df)!=0){
        cat("Error reason: 2 methods of labeling On-resp status are inconsistent \n")
        cat("Error source :", var_lst, "\n")
        cat("Error location : \n")
        print(res_df)
        cat("\n")
      }
    },
    error = function(e) cat("Skip error check :", var_lst, "\n")
  )
  
  
  # check extub_timestamp and intub_timestamp come in pairs
  tryCatch(
    {
      var_lst <- c("extub_timestamp", "intub_timestamp", "posair_ynunk_drvd___tag")
      stopifnot(all(var_lst %in% colnames(data)))
      
      res_df0 <- data %>% 
        filter(posair_ynunk_drvd___tag==0) %>% 
        filter(!is.na(intub_timestamp) | !is.na(extub_timestamp) ) %>%
        select(intub_timestamp, extub_timestamp,subjectnbr, ts,posair_ynunk_drvd___tag,  posair_ynunk_drvd___tag, resuscit_options___4, posair_ynunk) %>%
        as.data.frame()
      res_df1 <- res_df0 %>% filter(resuscit_options___4==1) %>% as.data.frame()
      #write.csv(res_df1, "./tmp_files/error_intub_extub_time_not_in_pairs_resuscit4.csv")
      res_df2 <- res_df0 %>% filter(resuscit_options___4==0) %>% as.data.frame()
      #write.csv(res_df2, "./tmp_files/error_intub_extub_time_not_in_pairs_others.csv")
      

      if(nrow(res_df0)!=0){
        cat("Error reason: missing one of pair-wise intub_time and extub_time \n")
        cat("Error source :", var_lst, "\n")
        cat("Error location : \n")
        print(res_df0)
        cat("\n")
      }
    },
    error = function(e) cat("Skip error check :", var_lst, "\n")
  )
  
  # check derived posair_ynunk_drvd___tag is identical to posair_ynunk

  tryCatch(
    {
      var_lst <- c("extub_timestamp", "intub_timestamp", "posair_ynunk_drvd___tag", "posair_ynunk")
      stopifnot(all(var_lst %in% colnames(data)))
      
      res_df <- data %>% 
        filter( (posair_ynunk_drvd___tag==0 & (posair_ynunk==1) ) | (posair_ynunk_drvd___tag==1 & (posair_ynunk!=1|is.na(posair_ynunk)) ) ) %>% 
        select(subjectnbr, ts, posair_ynunk_factor, posair_ynunk_drvd___tag_factor, intub_timestamp, extub_timestamp) %>%
        as.data.frame()
      #write.csv(res_df, "D:/PreVent/reports/error_derived_posair_vs_original_posair.csv")
      unique(res_df$subjectnbr)
      unique(res_df0$subjectnbr)
      
      if(nrow(res_df)!=0){
        cat("Error reason: missing one of pair-wise intub_time and extub_time \n")
        cat("Error source :", var_lst, "\n")
        cat("Error location : \n")
        print(res_df)
        cat("\n")
      }
    },
    error = function(e) cat("Skip error check :", var_lst, "\n")
  )
    
  
  # ---- meds ----
  # medication data should not pass 40 week pma
  tryCatch(
    {
      var_lst <- c("extub_timestamp", "intub_timestamp", "posair_ynunk_drvd___tag", "posair_ynunk")
      stopifnot(all(var_lst %in% colnames(data)))
      
      res_df <- data %>% 
        filter( (posair_ynunk_drvd___tag==0 & (posair_ynunk==1) ) | (posair_ynunk_drvd___tag==1 & (posair_ynunk!=1|is.na(posair_ynunk)) ) ) %>% 
        select(subjectnbr, ts, posair_ynunk_factor, posair_ynunk_drvd___tag_factor, intub_timestamp, extub_timestamp) %>%
        as.data.frame()
      #write.csv(res_df, "D:/PreVent/reports/error_derived_posair_vs_original_posair.csv")
      unique(res_df$subjectnbr)
      unique(res_df0$subjectnbr)
      
      if(nrow(res_df)!=0){
        cat("Error reason: missing one of pair-wise intub_time and extub_time \n")
        cat("Error source :", var_lst, "\n")
        cat("Error location : \n")
        print(res_df)
        cat("\n")
      }
    },
    error = function(e) cat("Skip error check :", var_lst, "\n")
  )
  
  
  # ---- outc ----
  # check available (not-empty) derived 40w outcome and downloaded 40w outcome are the same
  tryCatch(
    {
      var_lst <- c("primary_outcome", "primary_outcome_drvd")
      stopifnot(all(var_lst %in% colnames(data)))
      
      res_df <- data %>% 
        filter( !is.na(primary_outcome_drvd) & !is.na(primary_outcome) & primary_outcome != primary_outcome_drvd) %>%
        select(subjectnbr, primary_outcome, primary_outcome_drvd) %>%
        distinct() %>%
        as.data.frame()
      
      if(nrow(res_df)!=0){
        cat("Error reason: Available derived 40w primary outcome is inconsistant with redcap downloaded \n")
        cat("Error source :", var_lst, "\n")
        cat("Error location : \n")
        print(res_df)
        cat("\n")
      }
        
    },error = function(e) cat("Skip error check :", var_lst, "\n")
  )
  
  
 
  
  # ---- merged ----
  
  
  # all dates should between DOB and exit_date
  
  tryCatch({
    dict_df <- get.dict(data)
    dat_var_lst <- dict_df$varname[which(dict_df$type=="dat")]
    for (var in dat_var_lst){
      tryCatch(
        {
          var_lst <- c(var, "subjectnbr", "baby_dob", "exit_date")
          stopifnot(all(var_lst %in% colnames(data)))
          data$dat_var <- data[,var]
          res_df <- data %>%
            group_by(subjectnbr) %>%
            filter(as.Date(as.character(dat_var))<as.Date(as.character(baby_dob)) | as.Date(as.character(dat_var))>as.Date(as.character(exit_date)) ) %>%
            select(all_of(var_lst))%>%
            distinct()
          
          if(nrow(res_df)!=0){
            cat("Error reason: invalid date of",var," \n")
            cat("Error source :", var_lst, "\n")
            cat("Error location : \n")
            print(res_df)
            cat("\n")
          }
          
        },
        error = function(e) cat("Skip error check :", var_lst, "\n")
      )
    }
  },error = function(e) cat("Skip error check date type fields, because ",e," \n"))
  
  
  
  # echo_date>=34w PMA
  tryCatch(
    {
      var_lst <- c("echo_date", "baby_dob", "ga_days")
      stopifnot(all(var_lst %in% colnames(data)))
      
      res_df <- data %>%
        group_by(subjectnbr) %>%
        filter(as.Date(as.character(echo_date))-as.Date(as.character(baby_dob))+ga_days<34*7 ) %>%
        select(subjectnbr,all_of(var_lst)) %>%
        mutate(echo_pma_days = as.Date(as.character(echo_date))-as.Date(as.character(baby_dob))+ga_days) %>%
        distinct()
      #write.csv(res_df,"./echo_date_error.csv")
      if(nrow(res_df)!=0){
        cat("Error reason: invalid date of echocardiogram \n")
        cat("Error source :", var_lst, "\n")
        cat("Error location : \n")
        print(res_df)
        cat("\n")
      }
    },
    error = function(e) cat("Skip error check :", var_lst, "\n")
  )
  
  # pulmhtn_cathdt>=34w PMA
  tryCatch(
    {
      var_lst <- c("pulmhtn_cathdt", "baby_dob", "ga_days")
      stopifnot(all(var_lst %in% colnames(data)))
      
      res_df <- data %>%
        group_by(subjectnbr) %>%
        filter(as.Date(as.character(pulmhtn_cathdt))-as.Date(as.character(baby_dob))+ga_days<34*7 ) %>%
        select(subjectnbr,all_of(var_lst)) %>%
        mutate(echo_pma_days = as.Date(as.character(pulmhtn_cathdt))-as.Date(as.character(baby_dob))+ga_days) %>%
        distinct()
      
      if(nrow(res_df)!=0){
        cat("Error reason: invalid date of cardiac catheterization \n")
        cat("Error source :", var_lst, "\n")
        cat("Error location : \n")
        print(res_df)
        cat("\n")
      }
    },
    error = function(e) cat("Skip error check :", var_lst, "\n")
  )
  
  # dc_apneadate<=14days before exit_date
  tryCatch(
    {
      var_lst <- c("dc_apneadate", "exit_date")
      stopifnot(all(var_lst %in% colnames(data)))
      
      res_df <- data %>%
        group_by(subjectnbr) %>%
        mutate(last_apnea_prior_exit = as.numeric( as.Date(as.character(exit_date)) - max(as.Date(as.character(dc_apneadate)),rm.na=TRUE) )) %>%
        filter(last_apnea_prior_exit>14) %>%
        select(subjectnbr, last_apnea_prior_exit, all_of(var_lst)) %>%
        distinct()
      #write.csv(res_df,"./dc_apneadate_error.csv")
      if(nrow(res_df)!=0){
        cat("Error reason: dc_apneadate > 14days before exit_date \n")
        cat("Error source :", var_lst, "\n")
        cat("Error location : \n")
        print(res_df)
        cat("\n")
      }
    },
    error = function(e) cat("Skip error check :", var_lst, "\n")
  )
   
  # check ca_days valid
  tryCatch(
    {
      var_lst <- c("ca_days")
      stopifnot(all(var_lst %in% colnames(data)))
      
      res_df <- data %>% 
        filter(is.na(ca_days) | ca_days<0 | ca_days>as.numeric(as.Date("2021-05-15")-min(data$ts)) ) %>%
        select(subjectnbr, ts)
              
      if(nrow(res_df)!=0){
        cat("Error reason: Chronological age missing or invalid \n")
        cat("Error source :", var_lst, "\n")
        cat("Error location : \n")
        print(res_df)
        cat("\n")
      }
    },
    error = function(e) cat("Skip error check :", var_lst, "\n")
  )
  
  # check ga_days valid
  tryCatch(
    {
      var_lst <- c("ga_days")
      stopifnot(all(var_lst %in% colnames(data)))
      
      res_df <- data %>% 
        filter(is.na(ga_days)) %>%
        select(subjectnbr, ts)
      
      if(nrow(res_df)!=0){
        cat("Error reason: Gestational age (days) invalid \n")
        cat("Error source :", var_lst, "\n")
        cat("Error location : \n")
        print(res_df)
        cat("\n")
      }
    },
    error = function(e) cat("Skip error check :", var_lst, "\n")
  )
  
}



