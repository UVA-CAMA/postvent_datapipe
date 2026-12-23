prep_df_outc <- function(decode_levels=FALSE){

  df_base <- prep_df_redcap("base")[,c('subjectnbr','baby_dob','ga_days')]
  df_exit <- prep_df_redcap("exit")
  df_dscg <- prep_df_redcap("dscg")
  df_resp <- prep_df_redcap("resp")[,c('subjectnbr', 'dtresp','suppox_ynunk', 'suppox_nosupp')]
  df_meds_daily <- prep_df_meds_daily()[,c('subjectnbr','ts', paste0("medlist___",c(1:15)))]

  # ---- initiate outcome dataframe object ----
  df <- data.frame()
  for (id in intersect(df_base$subjectnbr, df_exit$subjectnbr)){
    # initiate df for this subject
    df_id <- c()
    df_id$subjectnbr <- id
    df_id$primary_outcome <- NA
    df_id$resp_supp <- NA
    df_id$resp_meds <- NA


    try({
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
          if (df_exit_id$exit_reason %in% c(1,2,3)){

            if ( df_dscg_id$techexit___1==1 | df_dscg_id$techexit___2==1 | df_dscg_id$techexit___7==1 | df_dscg_id$techexit___8==1 | df_dscg_id$techexit___10==1){ # | df_dscg_id$techexit___9==1
              resp_supp <- FALSE
            }
            if ( df_dscg_id$techexit___3==1 | df_dscg_id$techexit___4==1 | df_dscg_id$techexit___5==1 | df_dscg_id$techexit___6==1){
              resp_supp <- TRUE
            }
            if( df_dscg_id$medexit___6==1 | df_dscg_id$medexit___7==1 | df_dscg_id$medexit___8==1 | df_dscg_id$medexit___10==1 | df_dscg_id$medexit___12==1 ){ # | df_dscg_id$medexit___11==1
              resp_meds <- FALSE
            }
            if( df_dscg_id$medexit___1==1 | df_dscg_id$medexit___2==1 | df_dscg_id$medexit___3==1 | df_dscg_id$medexit___4==1 | df_dscg_id$medexit___5==1 | df_dscg_id$medexit___9==1 ){
              resp_meds <- TRUE
            }

            if (resp_supp | resp_meds){
              df_id$primary_outcome <- 2
            }
            if (!resp_supp & !resp_meds){
              df_id$primary_outcome <- 1
            }

          }
          if (df_exit_id$exit_reason %in% c(4)){ #! NA == 4 -> NA
            df_id$primary_outcome <- 2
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

          if (resp_supp | resp_meds){
            df_id$primary_outcome <- 2
          }
          if (!resp_supp & !resp_meds){
            df_id$primary_outcome <- 1
          }
        }
        df_id$resp_supp <- resp_supp
        df_id$resp_meds <- resp_meds
      }
    },TRUE)

    # add to cohort
    df <- bind_rows(df, as.data.frame(df_id))

  }


  # fix levels for factor vars if possible
  df <- fix_levels(df)

  # decode levels in factor vars if possible
  if (decode_levels){
    df <- decode_levels(df)
    label(df$primary_outcome.factor) <- "Primary Outcome (Calculated)"
  }

  # add label if possible
  label(df$primary_outcome) <- "Primary Outcome (Calculated)"
  label(df$subjectnbr) <- "Baby ID"


  return(df)
}
