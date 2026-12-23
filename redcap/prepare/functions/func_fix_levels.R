fix_levels <- function(data){
  # ---- base ----
  try(
    {
      data$redcap_data_access_group = factor(data$redcap_data_access_group,levels=c("alabama","casewestern","miami","northwestern","washu"))
      data$baby_timeunk = factor(data$baby_timeunk,levels=c("1","0"))
      data$method_ga = factor(data$method_ga,levels=c("1","2","3"))
      data$baby_gender = factor(data$baby_gender,levels=c("1","2","3"))
      data$baby_lengthunk = factor(data$baby_lengthunk,levels=c("1","0"))
      data$baby_headunk = factor(data$baby_headunk,levels=c("1","0"))
      data$baby_birthloc = factor(data$baby_birthloc,levels=c("1","2"))
      data$baby_insurance = factor(data$baby_insurance,levels=c("1","2","3","4"))
      data$baby_multiple = factor(data$baby_multiple,levels=c("1","0"))
      data$apgar1min_unk = factor(data$apgar1min_unk,levels=c("1","0"))
      data$apgar5min_unk = factor(data$apgar5min_unk,levels=c("1","0"))
      data$resuscit_proc = factor(data$resuscit_proc,levels=c("1","2","3"))
      data$resuscit_options___1 = factor(data$resuscit_options___1,levels=c("0","1"))
      data$resuscit_options___2 = factor(data$resuscit_options___2,levels=c("0","1"))
      data$resuscit_options___3 = factor(data$resuscit_options___3,levels=c("0","1"))
      data$resuscit_options___4 = factor(data$resuscit_options___4,levels=c("0","1"))
      data$resuscit_options___5 = factor(data$resuscit_options___5,levels=c("0","1"))
      data$resuscit_options___6 = factor(data$resuscit_options___6,levels=c("0","1"))
      data$resuscit_options___7 = factor(data$resuscit_options___7,levels=c("0","1"))
      data$temp_method = factor(data$temp_method,levels=c("1","2","3","4"))
      data$indomethacin_admin = factor(data$indomethacin_admin,levels=c("1","2","3"))
      data$eteralfeeds_unk = factor(data$eteralfeeds_unk,levels=c("1","2","3"))
      data$fullpo_unk = factor(data$fullpo_unk,levels=c("1","2","3"))
      data$baby_ethnicity = factor(data$baby_ethnicity,levels=c("1","2","3"))
      data$baby_race = factor(data$baby_race,levels=c("1","2","3","4","5","6","7"))
      },TRUE
  )
  
  # ---- prnt ----
  try(
    {
      data$demog_methnicity = factor(data$demog_methnicity,levels=c("1","2","3"))
      data$demog_mrace = factor(data$demog_mrace,levels=c("1","2","3","4","5","6","7"))
      data$demog_fethnicity = factor(data$demog_fethnicity,levels=c("1","2","3"))
      data$demog_frace = factor(data$demog_frace,levels=c("1","2","3","4","5","6","7"))
      data$pgmxhx = factor(data$pgmxhx,levels=c("1","2","3"))
      data$diabetes_type = factor(data$diabetes_type,levels=c("1","2","3"))
      data$diabetes_tx = factor(data$diabetes_tx,levels=c("1","2","3","4","5"))
      data$diabetes_gest = factor(data$diabetes_gest,levels=c("1","2","3"))
      data$diabetes_gesttx = factor(data$diabetes_gesttx,levels=c("1","2","3","4","5"))
      data$htn_hx = factor(data$htn_hx,levels=c("1","2","3"))
      data$htn_priorpg = factor(data$htn_priorpg,levels=c("1","2","3"))
      data$ant_hx = factor(data$ant_hx,levels=c("1","2","3"))
      data$chorio_hx = factor(data$chorio_hx,levels=c("1","2","3"))
      data$placentapath = factor(data$placentapath,levels=c("1","2","3"))
      data$histochorio_doc = factor(data$histochorio_doc,levels=c("1","2","3"))
      data$afunisitisdoc = factor(data$afunisitisdoc,levels=c("1","2","3"))
      data$asthmahx = factor(data$asthmahx,levels=c("1","2","3"))
      data$asthma_tx = factor(data$asthma_tx,levels=c("1","2","3"))
      data$asthmapgprolong = factor(data$asthmapgprolong,levels=c("1","2","3"))
      data$medstakenpgpreg___1 = factor(data$medstakenpgpreg___1,levels=c("0","1"))
      data$medstakenpgpreg___2 = factor(data$medstakenpgpreg___2,levels=c("0","1"))
      data$medstakenpgpreg___3 = factor(data$medstakenpgpreg___3,levels=c("0","1"))
      data$medstakenpgpreg___4 = factor(data$medstakenpgpreg___4,levels=c("0","1"))
      data$medstakenpgpreg___5 = factor(data$medstakenpgpreg___5,levels=c("0","1"))
      data$medstakenpgpreg___6 = factor(data$medstakenpgpreg___6,levels=c("0","1"))
      data$medstakenpgpreg___7 = factor(data$medstakenpgpreg___7,levels=c("0","1"))
      data$m_smokehx = factor(data$m_smokehx,levels=c("1","2","3"))
      data$m_smokeppdunk = factor(data$m_smokeppdunk,levels=c("1","0"))
      data$m_smokevapehx = factor(data$m_smokevapehx,levels=c("1","2","3"))
      data$m_oralop = factor(data$m_oralop,levels=c("1","2","3"))
      data$m_injectables = factor(data$m_injectables,levels=c("1","2","3"))
      data$m_sedatives = factor(data$m_sedatives,levels=c("1","2","3"))
      data$illicitdrugynunk = factor(data$illicitdrugynunk,levels=c("1","2","3"))
      data$ld_membranes = factor(data$ld_membranes,levels=c("1","2","3"))
      data$membrane18hr = factor(data$membrane18hr,levels=c("1","2","3"))
      data$membrane7d = factor(data$membrane7d,levels=c("1","2","3"))
      data$steroids_admin = factor(data$steroids_admin,levels=c("1","2","3"))
      data$steroids_type = factor(data$steroids_type,levels=c("1","2","3","4"))
      data$antibio_admin = factor(data$antibio_admin,levels=c("1","2","3"))
      data$antibio_reason___1 = factor(data$antibio_reason___1,levels=c("0","1"))
      data$antibio_reason___2 = factor(data$antibio_reason___2,levels=c("0","1"))
      data$antibio_reason___3 = factor(data$antibio_reason___3,levels=c("0","1"))
      data$antibio_reason___4 = factor(data$antibio_reason___4,levels=c("0","1"))
      data$antibio_reason___5 = factor(data$antibio_reason___5,levels=c("0","1"))
      data$indic_delivery = factor(data$indic_delivery,levels=c("1","2","3","4"))
      data$delivery_mode = factor(data$delivery_mode,levels=c("1","2","3"))
      data$delivery_pres = factor(data$delivery_pres,levels=c("1","2","3","4"))
      
    },TRUE
  )

  # ---- brea ----
  try(
    {
      data$hus_ynu = factor(data$hus_ynu,levels=c("1","2","3"))
      data$hus_results___1 = factor(data$hus_results___1,levels=c("0","1"))
      data$hus_results___2 = factor(data$hus_results___2,levels=c("0","1"))
      data$hus_results___3 = factor(data$hus_results___3,levels=c("0","1"))
      data$hus_results___4 = factor(data$hus_results___4,levels=c("0","1"))
      data$hus_results___5 = factor(data$hus_results___5,levels=c("0","1"))
      data$hus_results___6 = factor(data$hus_results___6,levels=c("0","1"))
      data$hus_results___7 = factor(data$hus_results___7,levels=c("0","1"))
      data$hus_results___8 = factor(data$hus_results___8,levels=c("0","1"))
      data$hus_results___9 = factor(data$hus_results___9,levels=c("0","1"))
      data$hus_results___10 = factor(data$hus_results___10,levels=c("0","1"))
      data$hus_results___11 = factor(data$hus_results___11,levels=c("0","1"))
      data$hus_results___12 = factor(data$hus_results___12,levels=c("0","1"))
      
      
    },TRUE
  )
  
  # ---- brla ----
  try(
    {
      data$addlhus_timing1 = factor(data$addlhus_timing1,levels=c("1","2","3"))
      data$addlhus_results1___1 = factor(data$addlhus_results1___1,levels=c("0","1"))
      data$addlhus_results1___2 = factor(data$addlhus_results1___2,levels=c("0","1"))
      data$addlhus_results1___3 = factor(data$addlhus_results1___3,levels=c("0","1"))
      data$addlhus_results1___4 = factor(data$addlhus_results1___4,levels=c("0","1"))
      data$addlhus_results1___5 = factor(data$addlhus_results1___5,levels=c("0","1"))
      data$addlhus_results1___6 = factor(data$addlhus_results1___6,levels=c("0","1"))
      data$addlhus_results1___7 = factor(data$addlhus_results1___7,levels=c("0","1"))
      data$addlhus_results1___8 = factor(data$addlhus_results1___8,levels=c("0","1"))
      data$addlhus_results1___9 = factor(data$addlhus_results1___9,levels=c("0","1"))
      data$addlhus_results1___10 = factor(data$addlhus_results1___10,levels=c("0","1"))
      data$addlhus_results1___11 = factor(data$addlhus_results1___11,levels=c("0","1"))
      data$addlhus_results1___12 = factor(data$addlhus_results1___12,levels=c("0","1"))
      
      data$mri_ynu1 = factor(data$mri_ynu1,levels=c("1","2","3"))
      data$mri_results1___1 = factor(data$mri_results1___1,levels=c("0","1"))
      data$mri_results1___2 = factor(data$mri_results1___2,levels=c("0","1"))
      data$mri_results1___3 = factor(data$mri_results1___3,levels=c("0","1"))
      data$mri_results1___4 = factor(data$mri_results1___4,levels=c("0","1"))
      data$mri_results1___5 = factor(data$mri_results1___5,levels=c("0","1"))
      data$mri_results1___6 = factor(data$mri_results1___6,levels=c("0","1"))
      data$mri_results1___7 = factor(data$mri_results1___7,levels=c("0","1"))
      data$mri_results1___8 = factor(data$mri_results1___8,levels=c("0","1"))
      data$mri_results1___9 = factor(data$mri_results1___9,levels=c("0","1"))
      data$mri_results1___10 = factor(data$mri_results1___10,levels=c("0","1"))
      data$mri_results1___11 = factor(data$mri_results1___11,levels=c("0","1"))
      data$mri_results1___12 = factor(data$mri_results1___12,levels=c("0","1"))
      
    }, TRUE
  )
  
  # ---- meds ----
  try(
    {
      data$meds_yn = factor(data$meds_yn,levels=c("1","0"))
      data$medlist = factor(data$medlist,levels=c("1","2","3","4","5","6","7","8","9","10","11","12","13","14","15"))
      data$systemic_type = factor(data$systemic_type,levels=c("1","2","3","4","5"))
      data$systemic_ind = factor(data$systemic_ind,levels=c("1","2","3","4"))
      data$methdox_type = factor(data$methdox_type,levels=c("1","2","3","4","5"))
      data$caffunits = factor(data$caffunits,levels=c("1","2"))
      data$diuretic_type = factor(data$diuretic_type,levels=c("1","2"))
      data$bronch_type = factor(data$bronch_type,levels=c("1","2","3"))
      data$antimicro_type = factor(data$antimicro_type,levels=c("1","2","3"))
      data$sed_type = factor(data$sed_type,levels=c("1","2","3"))
      
    },TRUE
  )
  
  # ---- resp ----
  try(
    {
      data$suppox_ynunk = factor(data$suppox_ynunk,levels=c("1","2","3"))
      data$suppox_long = factor(data$suppox_long,levels=c("1","2","3"))
      #data$suppox_concyn = factor(data$suppox_concyn,levels=c("1","0"))
      data$suppox_nosupp = factor(data$suppox_nosupp,levels=c("1","2","3"))
      data$posair_ynunk = factor(data$posair_ynunk,levels=c("1","2","3"))
      data$vent_mod = factor(data$vent_mod,levels=c("1","2","3","4"))
      #data$norate = factor(data$norate,levels=c("1","0"))
      #data$rateunk = factor(data$rateunk,levels=c("1","0"))
      data$resp_today = factor(data$resp_today,levels=c("1","2","3"))
      data$endotube_mode = factor(data$endotube_mode,levels=c("1","2","3","4","5","6"))
      #data$endotube_norate = factor(data$endotube_norate,levels=c("1","0"))
      #data$emdptibe_unk = factor(data$emdptibe_unk,levels=c("1","0"))
      data$extub_ynunk = factor(data$extub_ynunk,levels=c("1","2","3"))
      data$extub_plan = factor(data$extub_plan,levels=c("1","2","3"))
      data$intub_ynunk = factor(data$intub_ynunk,levels=c("1","2","3"))
      data$intub_reason___1 = factor(data$intub_reason___1,levels=c("0","1"))
      data$intub_reason___2 = factor(data$intub_reason___2,levels=c("0","1"))
      data$intub_reason___3 = factor(data$intub_reason___3,levels=c("0","1"))
      data$intub_reason___4 = factor(data$intub_reason___4,levels=c("0","1"))
      data$intub_reason___5 = factor(data$intub_reason___5,levels=c("0","1"))
      data$bloodgasynunk = factor(data$bloodgasynunk,levels=c("1","2","3"))
      data$gasobtained = factor(data$gasobtained,levels=c("1","2","3"))
      #data$bedmove_today = factor(data$bedmove_today,levels=c("1","0"))
      #data$monitoroption = factor(data$monitoroption,levels=c("1","2","3","4","5","6","7","8","9","10","11"))
      #data$pulseoxbrand = factor(data$pulseoxbrand,levels=c("1","2","4","5","6","7"))
      
    },TRUE
  )
  
  # ---- exit ----
  try(
    {
      data$exit_reason = factor(data$exit_reason,levels=c("1","2","3","4","5"))
      
    },TRUE
  )
  
  # ---- dscg ----
  try(
    {
      data$techexit___1 = factor(data$techexit___1,levels=c("0","1"))
      data$techexit___2 = factor(data$techexit___2,levels=c("0","1"))
      data$techexit___3 = factor(data$techexit___3,levels=c("0","1"))
      data$techexit___4 = factor(data$techexit___4,levels=c("0","1"))
      data$techexit___5 = factor(data$techexit___5,levels=c("0","1"))
      data$techexit___6 = factor(data$techexit___6,levels=c("0","1"))
      data$techexit___7 = factor(data$techexit___7,levels=c("0","1"))
      data$techexit___8 = factor(data$techexit___8,levels=c("0","1"))
      data$techexit___9 = factor(data$techexit___9,levels=c("0","1"))
      data$techexit___10 = factor(data$techexit___10,levels=c("0","1"))
      
      data$medexit___1 = factor(data$medexit___1,levels=c("0","1"))
      data$medexit___2 = factor(data$medexit___2,levels=c("0","1"))
      data$medexit___3 = factor(data$medexit___3,levels=c("0","1"))
      data$medexit___4 = factor(data$medexit___4,levels=c("0","1"))
      data$medexit___5 = factor(data$medexit___5,levels=c("0","1"))
      data$medexit___6 = factor(data$medexit___6,levels=c("0","1"))
      data$medexit___7 = factor(data$medexit___7,levels=c("0","1"))
      data$medexit___8 = factor(data$medexit___8,levels=c("0","1"))
      data$medexit___9 = factor(data$medexit___9,levels=c("0","1"))
      data$medexit___10 = factor(data$medexit___10,levels=c("0","1"))
      data$medexit___11 = factor(data$medexit___11,levels=c("0","1"))
      data$medexit___12 = factor(data$medexit___12,levels=c("0","1"))
    },TRUE
  )
  
  
  # ---- outc ----
  try(
    {
      data$primary_outcome = factor(data$primary_outcome,levels=c("1","2"))
      
    },TRUE
  )
  
  # ---- return factor-level-fixed dataframe ----
  return(data)
}

