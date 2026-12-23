library(dplyr)
############### README #################
# type options -- num / fct / fct+tag01 / tim / key
# no NA in tag01 allowed
# if NA is a valid level use fct with 1,2,3 levels

derive_vars <- function(data, decode_levels=TRUE){
  
  # protect dict df
  data_org <- data
  dict_org <- get.dict(data_org)
  
  # if duplicate columns caused by merge exist, keep .x drop .y
  var_name_lst = colnames(data %>% select(ends_with('.x')))
  for(var_name in var_name_lst){
    var = substr(var_name,1,nchar(var_name)-2)
    if(paste0(var,'.y')%in%colnames(data)){
      data[,var] <- data[,var_name]
      drop <- c(paste0(var,'.x'),paste0(var,'.y'))
      data <- data[,!(names(data) %in% drop)]
    }
  }
  
  # ---- base ----
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$baby_birth_timestamp_local)) # baby_birth_timestamp_local 
    from_cols <- c("pma_days","baby_time")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$baby_birth_timestamp_local <- NA
    data$baby_birth_timestamp_local[!is.na(data$baby_time)] <- paste0(data$baby_dob[!is.na(data$baby_time)], " ", data$baby_time[!is.na(data$baby_time)])#"%Y-%m-%d %H:%M"
    
    # derive denominator
    
    # assign attributes
    attr(data$baby_birth_timestamp_local, "label") <- "local date time of birth"
    attr(data$baby_birth_timestamp_local, "type") <- "tim"
    attr(data$baby_birth_timestamp_local, "unit") <- "minute"
    attr(data$baby_birth_timestamp_local, "unique_per_sbj") <- TRUE
    attr(data$baby_birth_timestamp_local, "from_cols") <- paste0(from_cols, collapse = ";")
    
  }, error = function(e){ print(e) })
  
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$baby_birth_timestamp_utc)) # baby_birth_timestamp_utc 
    from_cols <- c("baby_birth_timestamp_local","subjectnbr","baby_dob","baby_time","redcap_data_access_group")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$baby_birth_timestamp_utc <- NA
    
    data$baby_birth_timestamp_utc[which(as.character(data$redcap_data_access_group)%in%c("alabama","northwestern", "washu"))] <- as.character( 
      format(
        as.POSIXct(
          data$baby_birth_timestamp_local[as.character(data$redcap_data_access_group)%in%c("alabama","northwestern", "washu")], 
          format="%Y-%m-%d %H:%M",
          tz="America/Chicago"), 
        tz="UTC",
        usetz=TRUE) 
    )
    data$baby_birth_timestamp_utc[which(as.character(data$redcap_data_access_group)%in%c("casewestern","miami"))] <- as.character( 
      format(as.POSIXct(
        data$baby_birth_timestamp_local[as.character(data$redcap_data_access_group)%in%c("casewestern","miami")], 
        format="%Y-%m-%d %H:%M", 
        tz='America/New_York'), 
        tz="UTC", usetz=TRUE) 
    )
    
    # derive denominator
    
    # assign attributes
    attr(data$baby_birth_timestamp_utc, "label") <- "UTC date time of birth"
    attr(data$baby_birth_timestamp_utc, "type") <- "tim"
    attr(data$baby_birth_timestamp_utc, "unit") <- "minute"
    attr(data$baby_birth_timestamp_utc, "unique_per_sbj") <- TRUE
    attr(data$baby_birth_timestamp_utc, "from_cols") <- paste0(from_cols, collapse = ";")
    
  }, error = function(e){ print(e) })
  
  
  tryCatch({
    # specify var to derive and dependent vars
    stopifnot(is.null(data$ca_fullpo))# ca_fullpo (Chronological age (d) on first day of full po feeds) 
    from_cols <- c("fullpo","baby_dob")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$ca_fullpo <- as.numeric(as.Date(data$fullpo) - as.Date(data$baby_dob))
    
    # derive denominator
    data$ca_fullpo[which((data$ca_fullpo + data$ga_days)%/%7>40)] <- NA
    
    # assign dictionary
    attr(data$ca_fullpo, "label") = "Chronological age on first day of full po feeds(<=40w)"
    attr(data$ca_fullpo,"type") <- "num"
    attr(data$ca_fullpo,"unit") <- "days"
    attr(data$ca_fullpo,"unique_per_sbj") <- TRUE
    attr(data$ca_fullpo, "from_cols") <- paste0(from_cols, collapse = ";")
  },  error = function(e){ print(e) } ) 
  
  
  tryCatch({
    # specify var to derive and dependent vars
    stopifnot(is.null(data$ca_enteralfeeds_date))# ca_enteralfeeds_date (Chronological age (d) on first full day of enteral feeds (120 cc/kg/day))
    from_cols <- c("enteralfeeds_date","baby_dob")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$ca_enteralfeeds_date <- as.numeric(data$enteralfeeds_date - data$baby_dob)
    
    # derive denominator
    data$ca_enteralfeeds_date[which((data$ca_enteralfeeds_date + data$ga_days)%/%7>40)] <- NA
    
    # assign dictionary
    attr(data$ca_enteralfeeds_date, "label") = "Chronological age on first full day of enteral feeds (<=40w)"
    attr(data$ca_enteralfeeds_date, "type") <- "num"
    attr(data$ca_enteralfeeds_date, "unit") <- "days"
    attr(data$ca_enteralfeeds_date, "unique_per_sbj") <- TRUE
    attr(data$ca_enteralfeeds_date, "from_cols") <- paste0(from_cols, collapse = ";")
  }, error = function(e){ print(e) } ) 
  
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$ga_days))# ga_days (gestational age in days) numeric
    from_cols <- c("baby_gaweeks", "baby_gadays")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$ga_days <- data$baby_gaweeks*7 + data$baby_gadays
    
    # derive denominator
    
    # assign dictionary
    attr(data$ga_days, "label") <- "Gestational Age"
    attr(data$ga_days,"type") <- "num"
    attr(data$ga_days,"unit") <- "day"
    attr(data$ga_days,"unique_per_sbj") <- TRUE
    attr(data$ga_days, "from_cols") <- paste0(from_cols, collapse = ";")
    
  }, error = function(e){ print(e) } )
  
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$fenton_pct_weight)) # fenton_pct_weight (compatible 10th Fenton percentile weight based on gaweeks and gender) numeric
    from_cols <- c("baby_gaweeks","baby_gender")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    fenton <- read.csv("./data/fenton10pct.csv") # read fenton table csv
    data$fenton_pct_weight <- NA
    for (id in c(data$subjectnbr)){
      gender <- unique( as.numeric( as.character( data$baby_gender[data$subjectnbr==id] )))
      gaweeks <- unique( as.numeric( as.character( data$baby_gaweeks[data$subjectnbr==id] )))
      if (!is.na(gender) & !is.na(gaweeks)){
        if (gender == 1){ # 1-male
          data$fenton_pct_weight[data$subjectnbr==id]<- fenton$boy_10th[fenton$ga_weeks==gaweeks]
        }
        if (gender == 2){ # 2-female
          data$fenton_pct_weight[data$subjectnbr==id]<- fenton$girl_10th[fenton$ga_weeks==gaweeks]
        }
      }
    }
    
    # derive denominator
    
    # assign attributes
    attr(data$fenton_pct_weight, "label") <- "10th Fenton weight given gaweeks and gender"
    attr(data$fenton_pct_weight, "type") <- "num"
    attr(data$fenton_pct_weight, "unit") <- ""
    attr(data$fenton_pct_weight, "unique_per_sbj") <- TRUE
    attr(data$fenton_pct_weight, "from_cols") <- paste0(from_cols, collapse = ";")
  },  error = function(e){ print(e) } )
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$baby_weight_under_fenton_10pct))# < 10% percentile weight (Fenton) 01 logic
    from_cols <- c("fenton_pct_weight")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$baby_weight_under_fenton_10pct <- ifelse(data$baby_weight < data$fenton_pct_weight, 1, 2)
    data$baby_weight_under_fenton_10pct <- factor(data$baby_weight_under_fenton_10pct, levels=c(2, 1))
    # derive denominator
    data$baby_weight_under_fenton_10pct[which(is.na(data$fenton_pct_weight) )]  <- NA
    
    # assign attributes
    attr(data$baby_weight_under_fenton_10pct, "label") <- "< 10% percentile weight (Fenton) tag"
    attr(data$baby_weight_under_fenton_10pct, "type") <- "fct"
    attr(data$baby_weight_under_fenton_10pct,"unique_per_sbj") <- TRUE
    attr(data$baby_weight_under_fenton_10pct, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$baby_weight_under_fenton_10pct_factor <- factor(data$baby_weight_under_fenton_10pct, levels=c(2, 1))
      levels(data$baby_weight_under_fenton_10pct_factor) <- c("No", "Yes")
    }
  },  error = function(e){ print(e) } )
  
  tryCatch({
    # specify var to derive and dependent vars
    stopifnot(is.null(data$any_antenatal_comp))# Antenatal steroids: complete courses only
    from_cols <- c("antenatal_comp", "steroids_admin")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$any_antenatal_comp <- ifelse( (data$antenatal_comp>0) & !is.na(data$antenatal_comp), 1, 2) # NA is kept in ifelse function
    data$any_antenatal_comp <- factor(data$any_antenatal_comp, levels=c(2, 1))
    
    # derive denominator
    data$any_antenatal_comp[which(!data$steroids_admin%in%c(1, 2))] <- NA
    
    # assign attributes
    attr(data$any_antenatal_comp, "label") <- "Antenatal steroids: complete courses only"
    attr(data$any_antenatal_comp, "type") <- "fct"
    attr(data$any_antenatal_comp, "unique_per_sbj") <- TRUE
    attr(data$any_antenatal_comp, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$any_antenatal_comp_factor <- factor(data$any_antenatal_comp, levels=c(2, 1))
      levels(data$any_antenatal_comp_factor) <- c("No", "Yes")
    }
    
  }, error = function(e){  print(e) } )
  
  tryCatch({
    # specify var to derive and dependent vars
    stopifnot(is.null(data$chorio_clnc)) # Clinical chorioamnionitis
    from_cols <- c("chorio_hx", "histochorio_doc")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$chorio_clnc <- 2
    data$chorio_clnc[which(as.numeric(as.character(data$chorio_hx))==1)] <- 1
    data$chorio_clnc[which(as.numeric(as.character(data$histochorio_doc))==1)] <- 2
    data$chorio_clnc <- factor(data$chorio_clnc, levels=c(2,1))
    
    # derive denominator
    data$chorio_clnc[which(!data$chorio_hx%in%c(1,2))] <- NA
    
    # assign attributes
    attr(data$chorio_clnc, "label") <- "Clinical chorioamnionitis"
    attr(data$chorio_clnc, "type") <- "fct" 
    attr(data$chorio_clnc, "unique_per_sbj") <- TRUE
    attr(data$chorio_clnc, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$chorio_clnc_factor <- data$chorio_clnc
      levels(data$chorio_clnc_factor) <- c("No", "Yes")
    }
    
  }, error = function(e){  print(e) } )
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$chorio_hist)) # Clinical chorioamnionitis
    from_cols <- c("chorio_hx", "histochorio_doc")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$chorio_hist <- ifelse(data$chorio_hx%in%c(1) & (data$histochorio_doc%in%c(1)), 1, 2)
    data$chorio_hist <- factor(data$chorio_hist, levels=c(2, 1))
    
    # derive denominator
    data$chorio_hist[which(!as.character(data$chorio_hx)%in%c(1,2)|!as.character(data$histochorio_doc)%in%c(1,2))] <- NA
    
    # assign attributes
    attr(data$chorio_hist, "label") <- "Histological chorioamnionitis"
    attr(data$chorio_hist, "type") <- "fct"
    attr(data$chorio_hist, "unique_per_sbj") <- TRUE
    attr(data$chorio_hist, "from_cols") <- paste0(from_cols, collapse = ";")
    
    
    if (decode_levels){
      data$chorio_hist_factor <- data$chorio_hist
      levels(data$chorio_hist_factor) <- c("No", "Yes")
    }
  }, error = function(e){  print(e) } )
  
  for (n in c(1,2,3,4,5,6,7)){
    tryCatch({
      # specify var to derive and dependent vars
      stopifnot(!paste0("resuscit_options___",n,"___drvd") %in% colnames(data)) # whether or not an infant has a resuscit operation with correct denominator
      from_cols <- c(paste0("resuscit_options___",n), "resuscit_proc")
      stopifnot(all(from_cols %in% colnames(data)))
      
      # derive numerator
      data[,paste0("resuscit_options___",n,"___drvd")] <- ifelse(
        as.numeric(as.character( data[,paste0("resuscit_options___",n)])) %in%c(1) & as.numeric(as.character( data$resuscit_proc))%in%c(1), 1, 2)
      data[,paste0("resuscit_options___",n,"___drvd")] <- factor(data[,paste0("resuscit_options___",n,"___drvd")], levels=c(2,1))
      
      # derive denominator
      data[which(is.na(data$resuscit_proc)|data$resuscit_proc%in%c(3)),paste0("resuscit_options___",n,"___drvd")] <- NA
      
      # assign attributes
      attr(data[,paste0("resuscit_options___",n,"___drvd")], "label") <- paste0(dict_org$label[which(dict_org$varname==paste0("resuscit_options___",n))], " (correct denominator)")
      attr(data[,paste0("resuscit_options___",n,"___drvd")], "type") <- "fct"
      attr(data[,paste0("resuscit_options___",n,"___drvd")], "unique_per_sbj") <- TRUE
      attr(data[,paste0("resuscit_options___",n,"___drvd")], "from_cols") <- paste0(from_cols, collapse = ";")
      
      if (decode_levels){
        data[, paste0("resuscit_options___",n,"___drvd_factor")] <- data[,paste0("resuscit_options___",n,"___drvd")]
        levels(data[,paste0("resuscit_options___",n,"___drvd_factor")]) <- c("No", "Yes")
      }
    }, error = function(e){  print(e) } )
  }
 
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$insurance_type)) # insurance category only include private or public
    from_cols <- c("baby_insurance")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$insurance_type <- 3
    data$insurance_type[which(data$baby_insurance==2)] <- 1
    data$insurance_type[which(data$baby_insurance==3)] <- 2
    data$insurance_type <- factor(data$insurance_type, levels=c(1,2,3))
    # derive denominator
    
    # assign attributes
    attr(data$insurance_type, "label") <- "Insurance private or public"
    attr(data$insurance_type, "type") <- "fct"
    attr(data$insurance_type, "unique_per_sbj") <- TRUE
    attr(data$insurance_type, "from_cols") <- paste0(from_cols, collapse = ";")
    
    
    if (decode_levels){
      data$insurance_type_factor <- data$insurance_type
      levels(data$insurance_type_factor) <- c("Private", "Public", "Others/Unknown")
    }
  }, error = function(e){  print(e) } )
  
  
  # ---- prnt ----
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$m_id)) # baby_birth_timestamp_local 
    from_cols <- c("studyid1","studyid2", "stiduid3")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$m_id <- NA
    for (baby_id in as.character(unique(data$subjectnbr))){
      if(any(is.na(data$m_id[which(data$subjectnbr==baby_id)]))){
        # find all sibling id for this baby
        sibling_lst <- c(
          baby_id,
          unique(as.character(data$studyid1[which(data$subjectnbr==baby_id)])),
          unique(as.character(data$studyid2[which(data$subjectnbr==baby_id)])),
          unique(as.character(data$stiduid3[which(data$subjectnbr==baby_id)]))
        )
        # create unique mother id for all siblings
        data$m_id[which(data$subjectnbr %in% sibling_lst)] <- baby_id
      }
    }
    
    # derive denominator
    
    # assign attributes
    attr(data$m_id, "label") <- "Mother ID"
    attr(data$m_id, "type") <- "key"
    attr(data$m_id, "unit") <- ""
    attr(data$m_id, "unique_per_sbj") <- FALSE
    attr(data$m_id, "from_cols") <- paste0(from_cols, collapse = ";")
    
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$m_primary_outcome)) # baby_birth_timestamp_local 
    from_cols <- c("m_id", "primary_outcome")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    res_df <- data %>% group_by(m_id) %>% summarise(n = n_distinct(primary_outcome)) %>% filter(n>1) %>% select(m_id) %>% as.data.frame()
    data$m_primary_outcome <- as.character(data$primary_outcome)
    data$m_primary_outcome[data$m_id %in% res_df$m_id] <- "3"
    data$m_primary_outcome <- factor(data$m_primary_outcome, levels=c("1","2","3"))
    # derive denominator
    
    # assign attributes
    attr(data$m_primary_outcome, "label") <- "Mother-wise Primary Outcome"
    attr(data$m_primary_outcome, "type") <- "fct"
    attr(data$m_primary_outcome, "unique_per_sbj") <- FALSE
    attr(data$m_primary_outcome, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$m_primary_outcome_factor <- factor(data$m_primary_outcome,levels=c("1","2","3"))
      levels(data$m_primary_outcome_factor) <- c("Favorable", "Unfavorable", "Multiple pregnancy: Discordant outcome")
    }
    
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$n_gestation)) # number of siblings for an infant
    from_cols <- c("m_id","baby_multiple","baby_ordermax")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    # res_df <- data %>% group_by(m_id) %>% summarise(n_gestation = n_distinct(subjectnbr)) %>% as.data.frame()
    # data <- merge_with_dict(data, res_df)
    # data[which(data$baby_multiple%in%c(1) & data$n_gestation<2),"n_gestation"] <- NA
    data$n_gestation <- as.numeric(as.character(data$baby_ordermax))
    data$n_gestation[which(!data$baby_multiple%in%c(1))] <- NA
    data$n_gestation[which(data$baby_multiple%in%c(0))] <- 1
    data$n_gestation <- factor(data$n_gestation,levels=c(1,2,3,4))
    # derive denominator
    
    # assign attributes
    attr(data$n_gestation, "label") <- "Number of gestation"
    attr(data$n_gestation, "type") <- "fct"
    attr(data$n_gestation, "unique_per_sbj") <- FALSE
    attr(data$n_gestation, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$n_gestation_factor <- factor(as.character(data$n_gestation),levels=c("1","2","3","4"))
      levels(data$n_gestation_factor) <- c("1","2","3","4")
    }
    
  }, error = function(e){ print(e) })
  
  
  
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$demog_mrace_baby_check)) # baby_birth_timestamp_local 
    from_cols <- c("demog_mrace", "baby_race")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$demog_mrace_baby_check <- as.numeric(as.character(data$demog_mrace))
    row_idx <- as.numeric(as.character(data$baby_race))%in%c(1:6)&!as.numeric(as.character(data$demog_mrace))%in%c(1:6)
    data$demog_mrace_baby_check[row_idx] <- as.numeric(as.character(data$baby_race[row_idx]))#*10 # create new levels
    data$demog_mrace_baby_check <- factor(data$demog_mrace_baby_check, levels=c(1:7) )#, seq(10,70,10)
    
    # derive denominator
    
    # assign attributes
    attr(data$demog_mrace_baby_check, "label") <- "Maternal race (If mother's race is unknown, baby's race is used.)"
    attr(data$demog_mrace_baby_check, "type") <- "fct"
    attr(data$demog_mrace_baby_check, "unique_per_sbj") <- TRUE
    attr(data$demog_mrace_baby_check, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$demog_mrace_baby_check_factor <- data$demog_mrace_baby_check
      levels(data$demog_mrace_baby_check_factor) <- c("North American Indian/Native Alaskan",
                                                      "Asian",
                                                      "Black/African American",
                                                      "Native Hawaiian/Other Pacific Islander",
                                                      "White/Caucasian",
                                                      "Other",
                                                      "Unknown or declined to self-identify"
                                                      # ,
                                                      # "North American Indian/Native Alaskan (baby)",
                                                      # "Asian (baby)",
                                                      # "Black/African American (baby)",
                                                      # "Native Hawaiian/Other Pacific Islander (baby)",
                                                      # "White/Caucasian (baby)",
                                                      # "Other (baby)",
                                                      # "Unknown or declined to self-identify (baby)"
                                                      )
    }
  }, error = function(e){ print(e) })
  
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$demog_methnicity_baby_check)) # baby_birth_timestamp_local 
    from_cols <- c("demog_methnicity", "baby_ethnicity")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$demog_methnicity_baby_check <- as.numeric(as.character(data$demog_methnicity))
    row_idx <- as.numeric(as.character(data$baby_ethnicity))%in%c(1:2) & !as.numeric(as.character(data$demog_methnicity))%in%c(1:2)
    data$demog_methnicity_baby_check[row_idx] <- as.numeric(as.character(data$baby_ethnicity[row_idx]))#*10 # create new levels
    data$demog_methnicity_baby_check <- factor(data$demog_methnicity_baby_check, levels=c(1:3) )#, seq(10,30,10)
    
   
    # derive denominator
    
    # assign attributes
    attr(data$demog_methnicity_baby_check, "label") <- "Maternal ethnicity (If mother's ethnicity is unknown, baby's ethnicity is used.)"
    attr(data$demog_methnicity_baby_check, "type") <- "fct"
    attr(data$demog_methnicity_baby_check, "unique_per_sbj") <- TRUE
    attr(data$demog_methnicity_baby_check, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$demog_methnicity_baby_check_factor <-  data$demog_methnicity_baby_check
      levels(data$demog_methnicity_baby_check_factor) <- c("Hispanic or Latino",
                                                           "Not Hispanic or Latino",
                                                           "Unknown or declined to self-identify"
                                                           # ,
                                                           # "Hispanic or Latino (baby)",
                                                           # "Not Hispanic or Latino (baby)",
                                                           # "Unknown or declined to self-identify (baby)"
                                                           )
    }
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$m_smoke_or_vape)) # baby_birth_timestamp_local 
    from_cols <- c("m_smokehx", "m_smokevapehx")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$m_smoke_or_vape = ifelse(data$m_smokehx==1|data$m_smokevapehx==1, 1, 2)
    data$m_smoke_or_vape = factor(data$m_smoke_or_vape,levels=c(2,1))
    
    # derive denominator
    data$m_smoke_or_vape[which( (!data$m_smokehx%in%c(1,2))&(!data$m_smokevapehx%in%c(1,2)) )] <- NA
    
    # assign attributes
    attr(data$m_smoke_or_vape, "label") <- "Maternal tobacco smoking/e-cigarettes"
    attr(data$m_smoke_or_vape, "type") <- "fct"
    attr(data$m_smoke_or_vape, "unique_per_sbj") <- TRUE
    attr(data$m_smoke_or_vape, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$m_smoke_or_vape_factor <- data$m_smoke_or_vape
      levels(data$m_smoke_or_vape_factor) <- c("No", "Yes")
    }
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$m_drugs)) # baby_birth_timestamp_local 
    from_cols <- c("m_oralop", "m_injectables", "m_sedatives", "illicitdrugynunk")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$m_drugs = ifelse(data$m_oralop==1|data$m_injectables==1|data$m_sedatives==1|data$illicitdrugynunk==1, 1, 2)
    data$m_drugs = factor(data$m_drugs,levels=c(2,1))
   
    # derive denominator
    data$m_drugs[which((!data$m_oralop%in%c(1,2))&(!data$m_injectables%in%c(1,2))&(!data$m_sedatives%in%c(1,2))&(!data$illicitdrugynunk%in%c(1,2)) )] <- NA
    
    # assign attributes
    attr(data$m_drugs, "label") <- "Maternal opiates (oral/iv) or sedatives or other illicit drugs"
    attr(data$m_drugs, "type") <- "fct"
    attr(data$m_drugs, "unique_per_sbj") <- TRUE
    attr(data$m_drugs, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$m_drugs_factor <- factor(data$m_drugs,levels=c(2,1))
      levels(data$m_drugs_factor) <- c("No", "Yes")
    }
  }, error = function(e){ print(e) })
  
  
  
  # ---- meds ----
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$med_duration)) 
    from_cols <- c("med_start", "med_stop")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$med_duration <- as.numeric(data$med_stop - data$med_start) + 1
    # derive denominator
    
    # assign attributes
    attr(data$med_duration, "label") <- "Medication duration"
    attr(data$med_duration, "type") <- "num"
    attr(data$med_duration, "unit") <- "days"
    attr(data$med_duration, "unique_per_sbj") <- FALSE
    attr(data$med_duration, "from_cols") <- paste0(from_cols, collapse = ";")
    
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$ts)) 
    from_cols <- c("med_start")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$ts <- data$med_start
    
    # derive denominator
    
    # assign attributes
    attr(data$ts, "label") <- "Calender date since birth (local)"
    attr(data$ts, "type") <- "key"
    attr(data$ts, "unit") <- ""
    attr(data$ts, "unique_per_sbj") <- FALSE
    attr(data$ts, "from_cols") <- paste0(from_cols, collapse = ";")
    
  }, error = function(e){ print(e) })
  
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$ts)) 
    from_cols <- c("dtresp")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$ts <- data$dtresp
    
    # derive denominator
    
    # assign attributes
    attr(data$ts, "label") <- "Calender date since birth (local)"
    attr(data$ts, "type") <- "key"
    attr(data$ts, "unit") <- ""
    attr(data$ts, "unique_per_sbj") <- FALSE
    attr(data$ts, "from_cols") <- paste0(from_cols, collapse = ";")
    
  }, error = function(e){ print(e) })
  

  # ---- resp ----
 
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$respsupp_ynunk))
    from_cols <- c("suppox_ynunk", "suppox_nosupp", "posair_ynunk", "resp_today")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$respsupp_ynunk <- 3 # unknown
    data$respsupp_ynunk[which(data$suppox_ynunk==1|data$suppox_nosupp==1|data$posair_ynunk==1|data$resp_today==1) ] <- 1 # yes
    data$respsupp_ynunk[which(is.na(data$suppox_ynunk==2&data$suppox_nosupp==2&data$posair_ynunk==2&data$resp_today==2))] <- 2 # no
    data$respsupp_ynunk <- factor(data$respsupp_ynunk, levels=c(1,2,3))
    
    
    # derive denominator
    
    # assign attributes
    attr(data$respsupp_ynunk, "label") <- "On Any Respiratory Support"
    attr(data$respsupp_ynunk, "type") <- "fct"
    attr(data$respsupp_ynunk, "unique_per_sbj") <- FALSE
    attr(data$respsupp_ynunk, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$respsupp_ynunk_factor <- data$respsupp_ynunk
      levels(data$respsupp_ynunk_factor) <- c("Yes","No","Unknown")
    }
    
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$respsupp_ettstatus))
    from_cols <- c("respsupp_ynunk", "posair_ynunk", "resp_today")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$respsupp_ettstatus <- 4 # Unknown
    data$respsupp_ettstatus[which(data$respsupp_ynunk==1&data$posair_ynunk==1) ] <- 1 # Intubated
    data$respsupp_ettstatus[which(data$respsupp_ynunk==1&data$posair_ynunk==2) ] <- 2 # On non-invasive respiratory support
    data$respsupp_ettstatus[which(data$respsupp_ynunk==2)] <- 3 # Off respiratory support
    data$respsupp_ettstatus <- factor(data$respsupp_ettstatus, levels=c(1,2,3,4))
    
    # derive denominator
    
    # assign attributes
    attr(data$respsupp_ettstatus, "label") <- "ETT Status"
    attr(data$respsupp_ettstatus, "type") <- "fct"
    attr(data$respsupp_ettstatus, "unique_per_sbj") <- FALSE
    attr(data$respsupp_ettstatus, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$respsupp_ettstatus_factor <- data$respsupp_ettstatus
      levels(data$respsupp_ettstatus_factor) <- c("Invasive Respiratory Support", "Non-invasive Respiratory Support", "No Respiratory Support", "Unknown")
      
    }
  }, error = function(e){ print(e) })
 
  tryCatch({
    
    # specify var to derive and dependent vars
    #stopifnot(is.null(data$respsupp_ettever))
    from_cols <- c("respsupp_ettstatus", "subjectnbr")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$respsupp_ettever <- 2
    id_list <- unique(data$subjectnbr[which(data$respsupp_ettstatus==1)])
    data$respsupp_ettever[which(data$subjectnbr%in%id_list)] <- 1
    data$respsupp_ettever <- factor(data$respsupp_ettever,levels=c(2,1))
    # derive denominator
    
    # assign attributes
    attr(data$respsupp_ettever, "label") <- "Intubated at least once"
    attr(data$respsupp_ettever, "type") <- "fct"
    attr(data$respsupp_ettever, "unique_per_sbj") <- TRUE
    attr(data$respsupp_ettever, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$respsupp_ettever_factor <- factor(data$respsupp_ettever,levels=c(2,1))
      levels(data$respsupp_ettever_factor) <- c("No", "Yes")
    }
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$imv_map)) 
    from_cols <- c("cmv_map", "highfreq_map", "highfreqjet_map", "nava_map")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$imv_map <- NA
    data$imv_map[which(!is.na(data$cmv_map))] <- data$cmv_map[which(!is.na(data$cmv_map))]
    data$imv_map[which(!is.na(data$highfreq_map))] <- data$highfreq_map[which(!is.na(data$highfreq_map))]
    data$imv_map[which(!is.na(data$highfreqjet_map))] <- data$highfreqjet_map[which(!is.na(data$highfreqjet_map))]
    data$imv_map[which(!is.na(data$nava_map))] <- data$nava_map[which(!is.na(data$nava_map))]
    
    # derive denominator
    
    # assign attributes
    attr(data$imv_map, "label") <- "IMV - Mean Airway Pressure (MAP)"
    attr(data$imv_map, "type") <- "num"
    attr(data$imv_map, "unit") <- ""
    attr(data$imv_map, "unique_per_sbj") <- FALSE
    attr(data$imv_map, "from_cols") <- paste0(from_cols, collapse = ";")
    
  }, error = function(e){ print(e) })
  
 
  # ---- exit ----

  var_lst <- c('exit_date')
  for(var in var_lst){
    tryCatch({
      
      # specify var to derive and dependent vars
      stopifnot(is.null(data[[paste0(var,"___tag")]])) 
      from_cols <- c("ts", "subjectnbr", var)
      stopifnot(all(from_cols %in% colnames(data)))
      
      # derive numerator
      data[,paste0(var,"___tag")] <- 0
      #data[which(data$ts==data[,var]),paste0(var,'___tag')] <- 1
      for(sbj in unique(data$subjectnbr)){
        tryCatch({
          ts_lst=c()
          ts_lst=unique(na.omit(data[which(data$subjectnbr==sbj),var]))
          data[which(data$subjectnbr==sbj&data$ts%in%ts_lst),paste0(var,'___tag')] <- 1
        },error=function(e){log(paste0('error deriving ',var,'___tag for ',sbj,' because ',e))})
      }
      # derive denominator
      
      # assign attributes
      attr(data[,paste0(var,'___tag')], "label") <- paste0(attr(data[,var], "label")," tag")
      attr(data[,paste0(var,'___tag')], "type") <- "fct"
      attr(data[,paste0(var,'___tag')], "unique_per_sbj") <- FALSE
      attr(data[,paste0(var,'___tag')], "from_cols") <- paste0(from_cols, collapse = ";")
      
    }, error = function(e){ print(e) })
  }
  
  # ---- dscg ----
  var_lst <- c('sep_dta','sep_dtb','sep_dtc','sep_dtd','sep_dte',
               'left_cryosxdt','right_cryosxdt',
               'left_bevtxdt','right_bevtxdt',
               'left_vitredt', 'right_vitredt',
               'date_pdaconfirm','cath_date',
               'meng_datea', 'meng_dateb', 'megn_datec',
               'otherdta')
  for(var in var_lst){
    tryCatch({
      
      # specify var to derive and dependent vars
      stopifnot(is.null(data[[paste0(var,"___tag")]])) 
      from_cols <- c("ts", "subjectnbr", var)
      stopifnot(all(from_cols %in% colnames(data)))
      
      # derive numerator
      data[,paste0(var,"___tag")] <- 0
      for(sbj in unique(data$subjectnbr)){
        tryCatch({
          ts_lst=c()
          ts_lst=unique(na.omit(data[which(data$subjectnbr==sbj),var]))
          data[which(data$subjectnbr==sbj&data$ts%in%ts_lst),paste0(var,'___tag')] <- 1
        },error=function(e){log(paste0('error deriving ',var,'___tag for ',sbj,' because ',e))})
      }
      # derive denominator
      
      # assign attributes
      attr(data[,paste0(var,'___tag')], "label") <- paste0(attr(data[,var], "label")," tag")
      attr(data[,paste0(var,'___tag')], "type") <- "fct"
      attr(data[,paste0(var,'___tag')], "unique_per_sbj") <- FALSE
      attr(data[,paste0(var,'___tag')], "from_cols") <- paste0(from_cols, collapse = ";")
      
    }, error = function(e){ print(e) })
  }

  var_lst <- c('dod')
  for(var in var_lst){
    tryCatch({
      
      # specify var to derive and dependent vars
      stopifnot(is.null(data[[paste0(var,"___tag")]])) 
      from_cols <- c("ts", "subjectnbr", var)
      stopifnot(all(from_cols %in% colnames(data)))
      
      # derive numerator
      data[,paste0(var,"___tag")] <- 0
      for(sbj in unique(data$subjectnbr)){
        tryCatch({
          ts_lst=c()
          ts_lst=unique(na.omit(data[which(data$subjectnbr==sbj),var]))
          data[which(data$subjectnbr==sbj&data$ts%in%ts_lst),paste0(var,'___tag')] <- 1
        },error=function(e){log(paste0('error deriving ',var,'___tag for ',sbj,' because ',e))})
      }
      # derive denominator
      
      # assign attributes
      attr(data[,paste0(var,'___tag')], "label") <- paste0(attr(data[,var], "label")," tag")
      attr(data[,paste0(var,'___tag')], "type") <- "fct"
      attr(data[,paste0(var,'___tag')], "unique_per_sbj") <- FALSE
      attr(data[,paste0(var,'___tag')], "from_cols") <- paste0(from_cols, collapse = ";")
      
    }, error = function(e){ print(e) })
  }

  # ---- merged ----
  var_lst <- c('baby_dob')
  for(var in var_lst){
    tryCatch({
      # specify var to derive and dependent vars
      stopifnot(is.null(data[[paste0(var,"___tag")]]))
      from_cols <- c("ts",var,"subjectnbr")
      stopifnot(all(from_cols %in% colnames(data)))
      
      # derive numerator
      data[,paste0(var,"___tag")] <- 0
      for(sbj in unique(data$subjectnbr)){
        tryCatch({
          ts_lst=c()
          ts_lst=unique(na.omit(data[which(data$subjectnbr==sbj),var]))
          data[which(data$subjectnbr==sbj&data$ts%in%ts_lst),paste0(var,'___tag')] <- 1
          stopifnot(sum(is.na(data[,paste0(var,"___tag")]))==0)
        },error=function(e){log(paste0('error deriving ',var,'___tag for ',sbj,' because ',e))})
      }
      
      # derive denominator
      
      # assign attributes
      attr(data[,paste0(var,'___tag')], "label") <- paste0(attr(data[,var], "label")," tag")
      attr(data[,paste0(var,'___tag')], "type") <- "fct"
      attr(data[,paste0(var,'___tag')], "unique_per_sbj") <- FALSE
      attr(data[,paste0(var,'___tag')], "from_cols") <- paste0(from_cols, collapse = ";")
    }, error = function(e){ print(e) })
  }
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$ca_days)) 
    from_cols <- c("ts", "baby_dob")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$ca_days <- as.numeric(as.Date(data$ts) - as.Date(data$baby_dob))
    
    # derive denominator
    
    # assign attributes
    attr(data$ca_days, "label") <- "Chronological Age"
    attr(data$ca_days, "type") <- "num"
    attr(data$ca_days, "unit") <- "day"
    attr(data$ca_days, "unique_per_sbj") <- FALSE
    attr(data$ca_days, "from_cols") <- paste0(from_cols, collapse = ";")
    
  }, error = function(e){ print(e) })
  
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$pma_days)) 
    from_cols <- c("baby_gaweeks", "baby_gadays", "ca_days")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$pma_days <- data$baby_gaweeks*7 + data$baby_gadays + data$ca_days
    
    # derive denominator
    
    # assign attributes
    attr(data$pma_days, "label") <- "Post-menstrual Age"
    attr(data$pma_days, "type") <- "num"
    attr(data$pma_days, "unit") <- "day"
    attr(data$pma_days, "unique_per_sbj") <- FALSE
    attr(data$pma_days, "from_cols") <- paste0(from_cols, collapse = ";")
    
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$death_ca_days)) 
    from_cols <- c("dod", "baby_dob")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$death_ca_days <- as.numeric(as.Date(data$dod)-as.Date(data$baby_dob))
    
    # derive denominator
    
    # assign attributes
    attr(data$death_ca_days, "label") <- "Chronological age at death if died"
    attr(data$death_ca_days, "type") <- "num"
    attr(data$death_ca_days, "unit") <- "day"
    attr(data$death_ca_days, "unique_per_sbj") <- TRUE
    attr(data$death_ca_days, "from_cols") <- paste0(from_cols, collapse = ";")
    
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$intub_timestamp)) 
    from_cols <- c("intub_time", "subjectnbr", "resuscit_options___4", "baby_dob", "baby_time")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    # default intub time to birth time if resuscit == 4
    data_old <- data
    data <- data %>%
      mutate(intub_time = ifelse(resuscit_options___4==1 & is.na(intub_time) & ts==baby_dob, baby_time, intub_time)) %>%
      as.data.frame()
    
    data$intub_timestamp <- NA
    data$intub_timestamp[!is.na(data$intub_time)] <- paste0(data$ts[!is.na(data$intub_time)], " ", data$intub_time[!is.na(data$intub_time)])#"%Y-%m-%d %H:%M"
    
    # derive denominator
    
    # assign attributes
    attr(data$intub_timestamp, "label") <- "Local date time of intubing/re-intubing operation"
    attr(data$intub_timestamp, "type") <- "num"
    attr(data$intub_timestamp, "unit") <- ""
    attr(data$intub_timestamp, "unique_per_sbj") <- FALSE
    attr(data$intub_timestamp, "from_cols") <- paste0(from_cols, collapse = ";")
    
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$extub_timestamp)) 
    from_cols <- c("extub_time","ts","intub_timestamp")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    # derive extub_timestamp from extub_time record
    data$extub_timestamp <- NA
    data$extub_timestamp[!is.na(data$extub_time)] <- paste0(data$ts[!is.na(data$extub_time)], " ", data$extub_time[!is.na(data$extub_time)])#"%Y-%m-%d %H:%M"
    
    # initiate derived intub tag
    data$posair_ynunk_drvd___tag <- 0
    
    unpair_times_df_all <- c()
    # derive extub_timestamp 40w pma and dod to be extub_time if there is an unpaired intub_time.
    # loop through all subjects
    for(id in unique(data$subjectnbr)){
      intub_times <- c()
      extub_times <- c()
      # keep intub extub dates in lists
      intub_times <- as.POSIXct(unique(data$intub_timestamp[which(data$subjectnbr==id)]))
      extub_times <- as.POSIXct(unique(data$extub_timestamp[which(data$subjectnbr==id)]))
      intub_times <- intub_times[!is.na(intub_times)]
      extub_times <- extub_times[!is.na(extub_times)]
      
      
      max_in_time <- ifelse(length(intub_times)>0, as.POSIXct(max(intub_times)), NA)
      max_ex_time <- ifelse(length(extub_times)>0, as.POSIXct(max(extub_times)), NA)
      max_time <- as.POSIXct(paste0(max(data$ts[which(data$subjectnbr==id)])," 23:59"))
      
      reset_max_ex <- FALSE
      reset_max_ex <- (!is.na(max_in_time)&is.na(max_ex_time)) | (!is.na(max_in_time)&!is.na(max_ex_time)&max_ex_time<=max_in_time)
      
      if (reset_max_ex) {
        # append max_time to the list of max_extub_time
        extub_times <- c(extub_times, max_time)
        data$extub_timestamp[which(data$subjectnbr==id & data$ts==max(data$ts[which(data$subjectnbr==id)]))] <- as.character(max_time)
        print(paste0("--- defaulting subject ",id," max extub_timestamp due to unpaired max intub_time ---"))
        print(paste0("max intub_timestamp ", max_in_time ))
        print(paste0("max extub_timestamp ", max_ex_time ))
        print(paste0("max study_timestamp ", max_time ))
        if(!is.null(data$pma_days)) print(paste0("max pma_days ", max(data$pma_days[which(data$subjectnbr==id)])))
        if(!is.null(data$dod)) print(paste0("dod if any ", unique(data$dod[which(data$subjectnbr==id)])))
      }
      
      
      # make intub extub time stamp in a sorted dataframe
      # ts is intub or extub timestamp
      # tube is indicator of intub or extub, 2 is intub, 1 is extub (2>1)
      in_times_df <- c()
      if (length(intub_times)>0) {
        in_times_df <- data.frame(ts=intub_times, tube_id=2, stringsAsFactors = FALSE)
      }
      ex_times_df <- c()
      if (length(extub_times)>0) {
        ex_times_df <- data.frame(ts=extub_times, tube_id=1, stringsAsFactors = FALSE)
      }
      times_df <- bind_rows( in_times_df, ex_times_df)
      
      
      # if times_df is not empty
      if(nrow(times_df)>0){
        times_df$id <- id
        times_df$tube <- ifelse(times_df$tube_id==2, "in", "ex")
        # sort by ts
        times_df <- times_df %>% arrange(ts, tube_id) %>% as.data.frame()
        
        tube_seq <- times_df$tube_id
        in_idx <- FALSE
        ex_idx <- FALSE
        if(length(tube_seq)>=2){
          in_idx <- tube_seq - c(tube_seq[2:length(tube_seq)], NA) == 1
          ex_idx <- tube_seq - c(NA, tube_seq[1:length(tube_seq)-1]) == -1
        }
        in_idx[which(is.na(in_idx))] <- FALSE
        ex_idx[which(is.na(ex_idx))] <- FALSE
        pair_times_df <- times_df[which(in_idx | ex_idx),]
        unpair_times_df <- times_df[which( (!in_idx) & (!ex_idx) ),]
        
        
        if (nrow(unpair_times_df)>0){
          print("--- find unpaired intub extub ---")
          print(unpair_times_df)
          unpair_times_df_all <- rbind(unpair_times_df_all, unpair_times_df)
          rownames(unpair_times_df_all) <- 1:nrow(unpair_times_df_all)
        }
        if (nrow(pair_times_df)>0){
          for(pair_idx in 1:sum(in_idx)){
            data$posair_ynunk_drvd___tag[which(data$subjectnbr==id &
                                                 as.Date(data$ts) >= as.Date(strsplit(
                                                   as.character(pair_times_df$ts[which(pair_times_df$tube=="in")][pair_idx])
                                                   , " ")[[1]][1]  ) &
                                                 as.Date(data$ts) <= as.Date(strsplit(
                                                   as.character(pair_times_df$ts[which(pair_times_df$tube=="ex")][pair_idx])
                                                   , " ")[[1]][1]  )
            )] <- 1
          }
        }
      }
    }
    
    # derive denominator
    
    # assign attributes
    attr(data$extub_timestamp, "label") <- "Local date time of extubing/re-extubing operation"
    attr(data$extub_timestamp, "type") <- "tim"
    attr(data$extub_timestamp, "unit") <- "minute"
    attr(data$extub_timestamp, "unique_per_sbj") <- FALSE
    attr(data$extub_timestamp, "from_cols") <- paste0(from_cols, collapse = ";")
    
    attr(data$posair_ynunk_drvd___tag, "label") <- "On respiratory support with endotracheal tube (derived from intub/extub time)"
    attr(data$posair_ynunk_drvd___tag, "type") <- "fct"
    attr(data$posair_ynunk_drvd___tag, "unique_per_sbj") <- FALSE
    attr(data$posair_ynunk_drvd___tag, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$posair_ynunk_drvd___tag_factor <- factor(data$posair_ynunk_drvd___tag, levels=c(0,1))
      levels(data$posair_ynunk_drvd___tag_factor) <- c("No", "Yes")
    }
   
  }, error = function(e){ print(e) })
  
  
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$ts_utc)) # baby_birth_timestamp_utc 
    from_cols <- c("baby_birth_timestamp_local","baby_birth_timestamp_utc", "ts")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$ts_utc <- as.character( as.Date(data$ts) + as.numeric(as.Date(data$baby_birth_timestamp_utc) - as.Date(data$baby_birth_timestamp_local)) )
    stopifnot( sum(as.Date(data$ts_utc) - as.Date(data$ts)>0)>0)
    print(paste0(sum(as.Date(data$ts_utc) - as.Date(data$ts)>0), " infant days have ts_utc different than ts"))
    # derive denominator
    
    # assign attributes
    attr(data$ts_utc, "label") <- "Calender date since birth (UTC)"
    attr(data$ts_utc, "type") <- "key"
    attr(data$ts_utc, "unit") <- ""
    attr(data$ts_utc, "unique_per_sbj") <- FALSE
    attr(data$ts_utc, "from_cols") <- paste0(from_cols, collapse = ";")
    
  }, error = function(e){ print(e) })
  
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$respsupp_ettever_afterdof1))
    from_cols <- c("respsupp_ettstatus", "subjectnbr", "ca_days")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data <- data %>% 
      group_by(subjectnbr) %>% 
      mutate(respsupp_ettever_afterdof1 = ifelse(any(respsupp_ettstatus[ca_days>1]==1),1,2) ) %>%
      as.data.frame()
    data$respsupp_ettever_afterdof1 <- factor(data$respsupp_ettever_afterdof1,levels=c(2,1))
    # derive denominator
    
    # assign attributes
    attr(data$respsupp_ettever_afterdof1, "label") <- "Intubated Ever after DOL 1 by available daily record"
    attr(data$respsupp_ettever_afterdof1, "type") <- "fct"
    attr(data$respsupp_ettever_afterdof1, "unique_per_sbj") <- TRUE
    attr(data$respsupp_ettever_afterdof1, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$respsupp_ettever_afterdof1_factor <- factor(data$respsupp_ettever_afterdof1,levels=c(2,1))
      levels(data$respsupp_ettever_afterdof1_factor) <- c("No", "Yes")
    }
  }, error = function(e){ print(e) })
  
  # ---- outc ----
  # 40w survivor indicator
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$survivor_40w)) 
    from_cols <- c("pma_days","dod___tag")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$survivor_40w <- 1 # default 1 is yes 
    # id list of death prior to 40w
    id_list <- unique(data$subjectnbr[which(data$pma_days<=39*7&data$dod___tag==1)])
    data$survivor_40w[which(data$subjectnbr%in%id_list)] <- 0
    
    # derive denominator
    
    
    # assign attributes
    attr(data$survivor_40w, "label") <- "40w PMA survivor indicator"
    attr(data$survivor_40w, "type") <- "fct"
    attr(data$survivor_40w, "unit") <- "tag01"
    attr(data$survivor_40w, "unique_per_sbj") <- TRUE
    attr(data$survivor_40w, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$survivor_40w_factor <- factor(data$survivor_40w, levels=c(0, 1))
      levels(data$survivor_40w_factor) <- c("No", "Yes")
    }
  }, error = function(e){ print(e) })
  
  
  # secondary outcomes
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$moderate_bpd)) 
    from_cols <- c("pma_days","suppox_ynunk","dod___tag","exit_date___tag")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive denomenator
    data$moderate_bpd <- NA 
    # id list of patient to include / available (denominator)
    id_list_ex <- unique(data$subjectnbr[which(data$pma_days<=36*7 & data$dod___tag==1)]) # 61 death before 36w0d which means 36 complete weeks plus 0 days
    id_list_in <- setdiff(unique(data$subjectnbr), id_list_ex) # 656 36w survivors
    data$moderate_bpd[which(data$subjectnbr%in%id_list_in)] <- 2 # default 2 = na
    
    # derive numerator
    # id list of "in" patients who need any oxygen at <=36w discharge
    id_list2 <- unique(data$subjectnbr[which(data$pma_days<=36*7 & data$exit_date___tag==1)])
    id_list2 <- intersect(id_list2, id_list_in)
    print(length(id_list2))
    id_list2 <- unique(data$subjectnbr[which(data$pma_days<=36*7 & data$exit_date___tag==1 & data$suppox_ynunk==1)])
    id_list2 <- intersect(id_list2, id_list_in)
    print(length(id_list2))
    # id list of "in" patients who need for any oxygen at 36w pma
    id_list1_in <- unique(data$subjectnbr[which(data$pma_days==36*7)])
    id_list1_ex <- unique(data$subjectnbr[which(data$pma_days<=36*7 & data$exit_date___tag==1)])
    id_list1_in <- intersect(setdiff(id_list1_in,id_list1_ex), id_list_in)
    print(length(id_list1_in))
    id_list1 <- unique(data$subjectnbr[which(data$pma_days==36*7 & data$suppox_ynunk==1)])
    id_list1 <- intersect(id_list1, id_list1_in)
    print(length(id_list1))
    data$moderate_bpd[which(data$subjectnbr%in% unique(c(id_list1, id_list2)))] <- 1 # 1 = yes
    # convert to factor
    data$moderate_bpd <- factor(data$moderate_bpd, levels=c(2, 1))
    # derive denominator
    
    
    # assign attributes
    attr(data$moderate_bpd, "label") <- "Moderate or Severe BPD (NICHD Definition) Need for any oxygen at 36 wk or discharge, whichever comes first. Survivors only."
    attr(data$moderate_bpd, "type") <- "fct"
    attr(data$moderate_bpd, "unique_per_sbj") <- TRUE
    attr(data$moderate_bpd, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$moderate_bpd_factor <- factor(data$moderate_bpd, levels=c(2, 1))
      levels(data$moderate_bpd_factor) <- c("No", "Yes")
    }
  }, error = function(e){ print(e) })
  
  tryCatch({

    # specify var to derive and dependent vars
    stopifnot(is.null(data$severe_bpd_nichd))
    from_cols <- c("pma_days","dod___tag", "exit_date___tag", "suppox_conc","posair_ynunk", "endotube_mode" )
    stopifnot(all(from_cols %in% colnames(data)))

    # derive denomenator
    data$severe_bpd_nichd <- NA 
    # id list of patient to include / available (denominator)
    id_list_ex <- unique(data$subjectnbr[which(data$pma_days<=36*7 & data$dod___tag==1)]) # 63 death before 36w0d which means 36 complete weeks plus 0 days
    id_list_in <- setdiff(unique(data$subjectnbr), id_list_ex) # 654 36w survivors
    print(paste0(length(id_list_in)," 36w survivors"))
    data$severe_bpd_nichd[which(data$subjectnbr%in%id_list_in)] <- 2 # default 2 = na
    
    # derive numerator
    # id list of patients who need for >=30% oxygen at discharge prior to 36w
    id_list11 <- unique(data$subjectnbr[which(data$pma_days<=36*7 & data$exit_date___tag==1 & data$suppox_conc>=30)])
    id_list11 <- intersect(id_list11, id_list_in) # 0
    # id list of patients who need invasive support at discharge prior to 36w
    id_list22 <- unique(data$subjectnbr[which(data$pma_days<=36*7 & data$exit_date___tag==1 & data$posair_ynunk==1)])
    id_list22 <- intersect(id_list22, id_list_in) # 0
    # id list of patients who need NIMV or Nasal CPAP(Both CPAP and BiCPAP) at discharge prior to 36w
    id_list33 <- unique(data$subjectnbr[which(data$pma_days<=36*7 & data$exit_date___tag==1 & data$endotube_mode%in%c(1,2,3) )])
    id_list33 <- intersect(id_list33, id_list_in) # 0
    
    # id list of "in" patients who need for >=30% oxygen at 36w day 0
    print(paste0(n_distinct(data$subjectnbr[which(data$pma_days==36*7)])," in hospital on 36w 0d"))
    id_list1 <- unique(data$subjectnbr[which(data$pma_days==36*7 & data$suppox_ynunk==1 & data$suppox_conc>=30)])
    id_list1 <- intersect(id_list1, id_list_in)
    # id list of "in" patients who need invasive support at 36w
    id_list2 <- unique(data$subjectnbr[which(data$pma_days==36*7 & data$posair_ynunk==1)])
    id_list2 <- intersect(id_list2, id_list_in)
    
    # id list of "in" patients who need NIMV or Nasal CPAP(Both CPAP and BiCPAP) at 36w
    id_list3 <- unique(data$subjectnbr[which(data$pma_days==36*7 & data$endotube_mode%in%c(1,2,3) )])
    id_list3 <- intersect(id_list3, id_list_in)
    
    # final id list
    id_list_yes <- unique(c(id_list1,id_list2,id_list3,id_list11,id_list22,id_list33))
    data$severe_bpd_nichd[which(data$subjectnbr%in%id_list_yes)] <- 1
    
    # convert to factor
    data$severe_bpd_nichd <- factor(data$severe_bpd_nichd, levels=c(2, 1))
    
    # assign attributes
    attr(data$severe_bpd_nichd, "label") <- "Severe BPD (NICHD definition) Need for >=30% oxygen and/or positive pressure (PPV or NCPAP) at 36 wk or discharge, whichever comes first. 36w survivors only."
    attr(data$severe_bpd_nichd, "type") <- "fct"
    attr(data$severe_bpd_nichd, "unique_per_sbj") <- TRUE
    attr(data$severe_bpd_nichd, "from_cols") <- paste0(from_cols, collapse = ";")

    if (decode_levels){
      data$severe_bpd_nichd_factor <- factor(data$severe_bpd_nichd, levels=c(2, 1))
      levels(data$severe_bpd_nichd_factor) <- c("No", "Yes")
    }
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$severe_bpd_jensen)) 
    from_cols <- c("pma_days","posair_ynunk","dod___tag", "exit_date___tag")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive denominator
    data$severe_bpd_jensen <- NA 
    # id list of patient to include / available (denominator)
    id_list_ex <- unique(data$subjectnbr[which(data$pma_days<=36*7 & data$dod___tag==1)])
    id_list_in <- setdiff(unique(data$subjectnbr), id_list_ex)
    data$severe_bpd_jensen[which(data$subjectnbr%in%id_list_in)] <- 2 # default 2 = na
    
    # derive numerator
    # id list of "in" patients who need invasive mechanical ventilation
    id_list1 <- unique(data$subjectnbr[which(data$pma_days==36*7 & data$posair_ynunk==1)])
    id_list1 <- intersect(id_list1, id_list_in)
    data$severe_bpd_jensen[which(data$subjectnbr%in%id_list1)] <- 1 # 1 = yes
    # convert to factor
    data$severe_bpd_jensen <- factor(data$severe_bpd_jensen, levels=c(2, 1))
    # derive denominator
    
    
    # assign attributes
    attr(data$severe_bpd_jensen, "label") <- "Severe BPD (Jensen definition) Invasive mechanical ventilation at 36 weeks’ postmenstrual age. Survivors only."
    attr(data$severe_bpd_jensen, "type") <- "fct"
    attr(data$severe_bpd_jensen, "unique_per_sbj") <- TRUE
    attr(data$severe_bpd_jensen, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$severe_bpd_jensen_factor <- factor(data$severe_bpd_jensen, levels=c(2, 1))
      levels(data$severe_bpd_jensen_factor) <- c("No", "Yes")
    }
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$high_unfavor)) 
    from_cols <- c("pma_days","dod___tag", "posair_ynunk")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$high_unfavor <- NA 
    # id list of patient to include / available (denominator)
    id_list_ex <- c()
    id_list_in <- setdiff(unique(data$subjectnbr), id_list_ex)
    data$high_unfavor[which(data$subjectnbr%in%id_list_in)] <- 2 # default 2 = na
    # id list of death <= 40W PMA
    id_list1 <- unique(data$subjectnbr[which(data$dod___tag==1 & data$pma_days<=40*7)])
    id_list1 <- intersect(id_list1, id_list_in)
    # id list of IMV at 40W PMA
    #id_list2 <- unique(data$subjectnbr[which(!is.na(data$imv_map) & data$pma_days==40*7 )])
    id_list2 <- unique(data$subjectnbr[which(data$posair_ynunk==1 & data$pma_days==40*7 )])
    data$high_unfavor[which(data$subjectnbr%in% unique(c(id_list1, id_list2)))] <- 1 
    # convert to factor
    data$high_unfavor <- factor(data$high_unfavor, levels=c(2, 1))
    # derive denominator
    
    
    # assign attributes
    attr(data$high_unfavor, "label") <- "Highly unfavorable outcome – death or IMV at 40w PMA"
    attr(data$high_unfavor, "type") <- "fct"
    attr(data$high_unfavor, "unique_per_sbj") <- TRUE
    attr(data$high_unfavor, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$high_unfavor_factor <- factor(data$high_unfavor, levels=c(2, 1))
      levels(data$high_unfavor_factor) <- c("No", "Yes")
    }
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$moderate_unfavor)) 
    from_cols <- c("pma_days","dod___tag", "high_unfavor","endotube_mode") # BiPAP(endotube_mode=3), CPAP(endotube_mode=2), NIMV(endotube_mode=1)
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$moderate_unfavor <- NA 
    # id list of patient to include / available (denominator)
    id_list_denom_ex <- c()
    id_list_denom_in <- setdiff(unique(data$subjectnbr), id_list_denom_ex)
    data$moderate_unfavor[which(data$subjectnbr%in%id_list_denom_in)] <- 2 # default 2 = na
    # id list of nimv on day of 280
    id_list_numer_in1 <- unique(data$subjectnbr[which((data$endotube_mode==1) & data$pma_days==40*7 )])
    id_list_numer_in1 <- intersect(id_list_numer_in1, id_list_denom_in)
    # id list of bipap on day of 280
    id_list_numer_in2 <- unique(data$subjectnbr[which((data$endotube_mode==3) & data$pma_days==40*7 )])
    id_list_numer_in2 <- intersect(id_list_numer_in2, id_list_denom_in)
    # id list of cpap on day of 280
    id_list_numer_in3 <- unique(data$subjectnbr[which((data$endotube_mode==2) & data$pma_days==40*7 )])
    id_list_numer_in3 <- intersect(id_list_numer_in3, id_list_denom_in)
    
    # id list of who is already highly unfavorable
    id_list_numer_ex <- unique(data$subjectnbr[which(data$high_unfavor==1)])
    # final numerator to include
    id_list_numer_in <- setdiff( unique(c(id_list_numer_in1, id_list_numer_in2, id_list_numer_in3 )), id_list_numer_ex)
    data$moderate_unfavor[which(data$subjectnbr%in% id_list_numer_in)] <- 1 
    # convert to factor
    data$moderate_unfavor <- factor(data$moderate_unfavor, levels=c(2, 1))
    # derive denominator
    
    
    # assign attributes
    attr(data$moderate_unfavor, "label") <- "Moderately unfavorable outcome – non-invasive positive pressure at 40w PMA – includes CPAP, non-invasive ventilation"
    attr(data$moderate_unfavor, "type") <- "fct"
    attr(data$moderate_unfavor, "unique_per_sbj") <- TRUE
    attr(data$moderate_unfavor, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$moderate_unfavor_factor <- factor(data$moderate_unfavor, levels=c(2, 1))
      levels(data$moderate_unfavor_factor) <- c("No", "Yes")
    }
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$mild_unfavor)) 
    from_cols <- c("pma_days", "endotube_mode", "medsonly_a40", "high_unfavor", "moderate_unfavor", "exit_date___tag", "exit_reason", "any_med___doses_tag", "suppox_ynunk")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$mild_unfavor <- NA 
    # id list of patient to include / available (denominator)
    id_list_denom_ex <- c()
    id_list_denom_in <- setdiff(unique(data$subjectnbr), id_list_denom_ex)
    data$mild_unfavor[which(data$subjectnbr%in%id_list_denom_in)] <- 2 # default 2 = na
    # id list of nasal cannula (endotube_mode==4) or Hood/OE (endotube_mode==6) 
    id_list_numer_in1 <- unique(data$subjectnbr[which(data$endotube_mode%in%c(4,6) & data$pma_days==40*7 )])
    id_list_numer_in1 <- intersect(id_list_numer_in1, id_list_denom_in)
    # id list of only medications at 40w PMA (medsonly_a40==1)
    id_list_numer_in2 <- unique(data$subjectnbr[which(data$medsonly_a40==1 )])
    id_list_numer_in2 <- intersect(id_list_numer_in2, id_list_denom_in) # check
    # id list of discharged home on meds prior to 40w 
    id_list_numer_in3 <- unique(data$subjectnbr[which(data$pma_days<=40*7 & data$exit_date___tag==1 & data$exit_reason==2 & data$meds_b40___tag==1)])
    id_list_numer_in3 <- intersect(id_list_numer_in3, id_list_denom_in)
    # id list of discharged home on oxygen prior to 40w 
    id_list_numer_in4 <- unique(data$subjectnbr[which(data$pma_days<=40*7 & data$exit_date___tag==1 & data$exit_reason==2 & data$techexit___3==1)])
    id_list_numer_in4 <- intersect(id_list_numer_in4, id_list_denom_in)
    # id list of who is already highly / moderately unfavorable
    id_list_numer_ex <- unique(data$subjectnbr[which(data$high_unfavor==1 | data$moderate_unfavor==1 )])
    # final numerator to include
    id_list_numer_in <- setdiff(unique(c(id_list_numer_in1,
                                         id_list_numer_in2,
                                         id_list_numer_in3,
                                         id_list_numer_in4)), 
                                id_list_numer_ex)
    data$mild_unfavor[which(data$subjectnbr%in% id_list_numer_in)] <- 1 
    # convert to factor
    data$mild_unfavor <- factor(data$mild_unfavor, levels=c(2, 1))
    # derive denominator
    
    
    # assign attributes
    attr(data$mild_unfavor, "label") <- "Mildly unfavorable outcome – nasal cannula or only medications at 40w PMA"#, or discharged home on meds or oxygen prior to 40w"
    attr(data$mild_unfavor, "type") <- "fct"
    attr(data$mild_unfavor, "unique_per_sbj") <- TRUE
    attr(data$mild_unfavor, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$mild_unfavor_factor <- factor(data$mild_unfavor, levels=c(2, 1))
      levels(data$mild_unfavor_factor) <- c("No", "Yes")
    }
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$days_respsupp))
    from_cols <- c("imv_map", "endotube_mode", "suppox_ynunk", "pma_days")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive denominator
    # id list of patient to include / available (denominator)
    data$days_respsupp <- NA
    id_list_ex <- unique(data$subjectnbr[which(data$pma_days<=40*7 & data$dod___tag==1)]) # 61 death before 36w0d which means 36 complete weeks plus 0 days
    id_list_in <- setdiff(unique(data$subjectnbr), id_list_ex) # 656 36w survivors
    print(paste0(length(id_list_in)," 40w survivors"))
    
    # derive numerator
    # indicate infant days on IMV
    idx1 <- !is.na(data$imv_map)
    # indicate infant days on oxygen
    idx2 <- data$suppox_ynunk%in%c(1)
    # indicate infant days on CPAP
    idx3 <- data$endotube_mode %in% c(2,3)
    df_daily <- data.frame(subjectnbr = data$subjectnbr, pma_days=data$pma_days, idx = (idx1|idx2)|idx3 )
    df_sbj <- df_daily %>% filter(pma_days<=40*7, subjectnbr%in%id_list_in) %>% group_by(subjectnbr) %>%
      summarise(days_respsupp = sum(idx)) %>%as.data.frame()
    
    data <- merge_with_dict(data, df_sbj, all.x = TRUE)
    
    # double check denominator
    # 40w survivor only
    stopifnot(sum(!is.na(data$days_respsupp[which(data$subjectnbr%in%id_list_ex)]))==0)
    
    # assign attributes
    attr(data$days_respsupp, "label") <- "Days on respiratory support (IMV or CPAP or O2) through discharge or 40w. 40w survivors only"
    attr(data$days_respsupp,"type") <- "num"
    attr(data$days_respsupp,"unit") <- "day"
    attr(data$days_respsupp,"unique_per_sbj") <- TRUE
    attr(data$days_respsupp, "from_cols") <- paste0(from_cols, collapse = ";")
    
    
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$days_mechvent))
    from_cols <- c("posair_ynunk", "pma_days")
    stopifnot(all(from_cols %in% colnames(data)))
    
    data$days_mechvent <- NA
    id_list_ex <- unique(data$subjectnbr[which(data$pma_days<=40*7 & data$dod___tag==1)]) # 61 death before 36w0d which means 36 complete weeks plus 0 days
    id_list_in <- setdiff(unique(data$subjectnbr), id_list_ex) # 656 36w survivors
    print(paste0(length(id_list_in)," 40w survivors"))
    
    # derive numerator
    # indicate infant days on mechanical ventilation (positive airway pressure with ett)
    idx <- data$posair_ynunk%in%c(1)
    df_daily <- data.frame(subjectnbr = data$subjectnbr, pma_days=data$pma_days, idx = idx)
    df_sbj <- df_daily %>% filter(pma_days<=40*7, subjectnbr%in%id_list_in) %>% group_by(subjectnbr) %>%
      summarise(days_mechvent = sum(idx)) %>% as.data.frame()
    data <- merge_with_dict(data, df_sbj, all.x = TRUE)
    
    # double check denominator
    # 40w survivor only
    stopifnot(sum(!is.na(data$days_mechvent[which(data$subjectnbr%in%id_list_ex)]))==0)
    
    # assign attributes
    attr(data$days_mechvent, "label") <- "Days on mechanical ventilation through discharge or 40w. 40w survivors only"
    attr(data$days_mechvent,"type") <- "num"
    attr(data$days_mechvent,"unit") <- "day"
    attr(data$days_mechvent,"unique_per_sbj") <- TRUE
    attr(data$days_mechvent, "from_cols") <- paste0(from_cols, collapse = ";")
    
    
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$pulmdx_any)) 
    from_cols <- c("pma_days","dod___tag", "pulmdx_ynunk")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$pulmdx_any <- 2 
    # convert to factor
    id_list <- unique(data$subjectnbr[which(data$pulmdx_ynunk%in%c(1))])
    data$pulmdx_any[which(data$subjectnbr%in%id_list)] <- 1
    # derive denominator
    id_list_ex <- unique(data$subjectnbr[which(data$pma_days<=40*7 & data$dod___tag==1)])
    data$pulmdx_any[which(data$subjectnbr%in%id_list_ex)]<- NA
    data$pulmdx_any <- factor(data$pulmdx_any, levels=c(2, 1))
    
    # assign attributes
    attr(data$pulmdx_any, "label") <- "Pulmonary hypertension dx>34w (echocardiography proven) through discharge up to 40w. 40w survivors only."
    attr(data$pulmdx_any, "type") <- "fct"
    attr(data$pulmdx_any, "unique_per_sbj") <- TRUE
    attr(data$pulmdx_any, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$pulmdx_any_factor <- factor(data$pulmdx_any, levels=c(2, 1))
      levels(data$pulmdx_any_factor) <- c("No", "Yes")
    }
  }, error = function(e){ print(e) })
  
  # other morbidity on 40w survivor
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot( ((is.null(data$any_ivh)|is.null(data$severe_ivh)) |is.null(data$any_pvl))|is.null(data$any_phh)  )
    from_cols <- c("subjectnbr","dod___tag","pma_days",
                   "addlhus_results1___2","addlhus_results1___3", "addlhus_results1___4", "addlhus_results1___5","addlhus_results1___6", "addlhus_results1___8",
                   "hus_results___2","hus_results___3", "hus_results___4", "hus_results___5","hus_results___6","hus_results___8",
                   "mri_results1___2","mri_results1___3", "mri_results1___4", "mri_results1___5","mri_results1___6","mri_results1___8" )
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    df_tmp <- data %>% filter(pma_days<=36*7) %>% 
      group_by(subjectnbr) %>% 
      summarise(
        any_ivh = factor(ifelse(
          any(hus_results___2==1)|any(hus_results___3==1)|any(hus_results___4==1)|any(hus_results___5==1)|
            any(addlhus_results1___2==1)|any(addlhus_results1___3==1)|any(addlhus_results1___4==1)|any(addlhus_results1___5==1)|
            any(mri_results1___2==1)|any(mri_results1___3==1)|any(mri_results1___4==1)|any(mri_results1___5==1),
          1, 2), levels=c(2,1)),
        severe_ivh = factor(ifelse(any(hus_results___4==1)|any(hus_results___5==1)|
                                     any(addlhus_results1___4==1)|any(addlhus_results1___5==1)|
                                     any(mri_results1___4==1)|any(mri_results1___5==1), 
                                   1, 2), levels=c(2,1)),
        any_pvl = factor(ifelse(any(hus_results___6==1)|any(addlhus_results1___6==1)|any(mri_results1___6==1), 1, 2), levels=c(2,1)),
        any_phh = factor(ifelse(any(hus_results___4==1)|any(hus_results___8==1)|
                                  any(addlhus_results1___4==1)|any(addlhus_results1___8==1)|
                                  any(mri_results1___4==1)|any(mri_results1___8==1) , 
                                1, 2), levels=c(2,1))
      )
    # remove died
    id_list_ex <- unique(data$subjectnbr[which(data$pma_days<=39*7 & data$dod___tag==1)])
    df_tmp$any_ivh[which(df_tmp$subjectnbr %in% id_list_ex)] <- NA
    df_tmp$severe_ivh[which(df_tmp$subjectnbr %in% id_list_ex)] <- NA
    df_tmp$any_pvl[which(df_tmp$subjectnbr %in% id_list_ex)] <- NA
    df_tmp$any_phh[which(df_tmp$subjectnbr %in% id_list_ex)] <- NA
    
    data <- merge_with_dict(data[,setdiff(colnames(data),c("any_ivh","severe_ivh","any_pvl","any_phh"))], df_tmp, all.x=TRUE )
    
    # convert to factor
    data$any_ivh <- factor(data$any_ivh, levels=c(2, 1))
    data$severe_ivh <- factor(data$severe_ivh, levels=c(2, 1))
    data$any_pvl <- factor(data$any_pvl, levels=c(2, 1))
    data$any_phh <- factor(data$any_phh, levels=c(2, 1))
    
    # assign attributes
    attr(data$any_ivh, "label") <- "Any IVH (Grades 1-4) Y/N through exit or 36w PMA"
    attr(data$any_ivh, "type") <- "fct"
    attr(data$any_ivh, "unique_per_sbj") <- TRUE
    attr(data$any_ivh, "from_cols") <- paste0(from_cols, collapse = ";")
    
    attr(data$severe_ivh, "label") <- "Severe IVH (Grades 3 or 4) Y/N through exit or 36w PMA"
    attr(data$severe_ivh, "type") <- "fct"
    attr(data$severe_ivh, "unique_per_sbj") <- TRUE
    attr(data$severe_ivh, "from_cols") <- paste0(from_cols, collapse = ";")
    
    attr(data$any_pvl, "label") <- "Periventricular leukomalacia (PVL) Y/N through exit or 36w PMA"
    attr(data$any_pvl, "type") <- "fct"
    attr(data$any_pvl, "unique_per_sbj") <- TRUE
    attr(data$any_pvl, "from_cols") <- paste0(from_cols, collapse = ";")
    
    attr(data$any_phh, "label") <- "Post-hemorrhagic hydrocephalus Y/N through exit or 36w PMA"
    attr(data$any_phh, "type") <- "fct"
    attr(data$any_phh, "unique_per_sbj") <- TRUE
    attr(data$any_phh, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$any_ivh_factor <- factor(data$any_ivh, levels=c(2, 1))
      levels(data$any_ivh_factor) <- c("No", "Yes")
      data$severe_ivh_factor <- factor(data$severe_ivh, levels=c(2, 1))
      levels(data$severe_ivh_factor) <- c("No", "Yes")
      data$any_pvl_factor <- factor(data$any_pvl, levels=c(2, 1))
      levels(data$any_pvl_factor) <- c("No", "Yes")
      data$any_phh_factor <- factor(data$any_phh, levels=c(2, 1))
      levels(data$any_phh_factor) <- c("No", "Yes")
    }
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$any_rop)) 
    from_cols <- c("ropdx_exit","rop_exam", "pma_days","dod___tag")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive denominator
    # 40w survivors
    id_list_ex <- unique(data$subjectnbr[which(data$pma_days<=52*7 & data$dod___tag==1)]) # 67
    id_list_in <- setdiff(unique(data$subjectnbr), id_list_ex)
    print(paste0(length(id_list_in)," 52w survivors"))
    # received any ROP exam
    id_list_ex2 <- unique(data$subjectnbr[which(!data$rop_exam%in%c(1))])
    id_list_ex <- union(id_list_ex, id_list_ex2)
    
    # derive numerator
    data$any_rop <- 2
    id_list <- unique(data$subjectnbr[which(data$ropdx_exit%in%c(1))])
    data$any_rop[which(data$subjectnbr%in%id_list)] <- 1
    
    # derive denominator
    data$any_rop[which(data$subjectnbr%in%id_list_ex)]<- NA
    # convert to factor
    data$any_rop <- factor(data$any_rop, levels=c(2, 1))
    
    # assign attributes
    attr(data$any_rop, "label") <- "ROP: Any stage/zone Y/N through exit or 52w"
    attr(data$any_rop, "type") <- "fct"
    attr(data$any_rop, "unique_per_sbj") <- TRUE
    attr(data$any_rop, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$any_rop_factor <- factor(data$any_rop, levels=c(2, 1))
      levels(data$any_rop_factor) <- c("No", "Yes")
    }
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$severe_rop)) 
    from_cols <- c("right_cryosxdt___tag", "left_cryosxdt___tag", 
                   "right_bevtxdt___tag","left_bevtxdt___tag",
                   "right_vitredt___tag","left_vitredt___tag",
                   "rop_exam", "pma_days","dod___tag")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$severe_rop <- 2
    id_list <- unique(data$subjectnbr[which(data$pma_days<=40*7 & (
      data$right_cryosxdt___tag==1 | data$left_cryosxdt___tag==1 |
        data$right_bevtxdt___tag==1 | data$left_bevtxdt___tag==1 |
        data$right_vitredt___tag==1 | data$left_vitredt___tag==1)
    )])
    data$severe_rop[which(data$subjectnbr%in%id_list)] <- 1
    
    # derive denominator
    id_list_ex <- unique(data$subjectnbr[which(data$pma_days<=40*7 & data$dod___tag==1)])
    id_list_ex <- union(id_list_ex, unique(data$subjectnbr[which(!data$rop_exam%in%c(1))]))
    data$severe_rop[which(data$subjectnbr%in%id_list_ex)]<- NA
    # convert to factor
    data$severe_rop <- factor(data$severe_rop, levels=c(2, 1))
    
    # assign attributes
    attr(data$severe_rop, "label") <- "ROP: Severe (needing laser/Avastin/surgery) Y/N through exit or 40w"
    attr(data$severe_rop, "type") <- "fct"
    attr(data$severe_rop, "unique_per_sbj") <- TRUE
    attr(data$severe_rop, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$severe_rop_factor <- factor(data$severe_rop, levels=c(2, 1))
      levels(data$severe_rop_factor) <- c("No", "Yes")
    }
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$any_pda)) 
    from_cols <- c("date_pdaconfirm___tag","pda_dx", "pma_days","dod___tag")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$any_pda <- 2
    id_list <- unique(data$subjectnbr[which(data$date_pdaconfirm___tag==1)])
    data$any_pda[which(data$subjectnbr%in%id_list)] <- 1
    
    # derive denominator
    id_list_ex <- unique(data$subjectnbr[which(data$pma_days<=40*7 & data$dod___tag==1)])
    #id_list_ex <- union(id_list_ex, unique(data$subjectnbr[which(!data$pda_dx==1)]))
    data$any_pda[which(data$subjectnbr%in%id_list_ex)]<- NA
    # convert to factor
    data$any_pda <- factor(data$any_pda, levels=c(2, 1))
    
    # assign attributes
    attr(data$any_pda, "label") <- "PDA: Any (diagnosed on echocardiography) Y/N through exit up to 40w"
    attr(data$any_pda, "type") <- "fct"
    attr(data$any_pda, "unique_per_sbj") <- TRUE
    attr(data$any_pda, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$any_pda_factor <- factor(data$any_pda, levels=c(2, 1))
      levels(data$any_pda_factor) <- c("No", "Yes")
    }
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$pda_med)) 
    from_cols <- c("pda_pharmtx","pda_dx", "pma_days","dod___tag")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$pda_med <- 2
    id_list <- unique(data$subjectnbr[which( data$pda_pharmtx==1 )])
    data$pda_med[which(data$subjectnbr%in%id_list)] <- 1
    
    # derive denominator
    id_list_ex <- unique(data$subjectnbr[which(data$pma_days<=40*7 & data$dod___tag==1)])
    #id_list_ex <- union(id_list_ex, unique(data$subjectnbr[which(!data$pda_dx==1)]))
    data$pda_med[which(data$subjectnbr%in%id_list_ex)]<- NA
    # convert to factor
    data$pda_med <- factor(data$pda_med, levels=c(2, 1))
    
    # assign attributes
    attr(data$pda_med, "label") <- "PDA: diagnosed through exit up to 40w and medically treated with indomethacin/ibuprofen/acetaminophen Y/N (%; n/N) through exit up to 52w"
    attr(data$pda_med, "type") <- "fct"
    attr(data$pda_med, "unique_per_sbj") <- TRUE
    attr(data$pda_med, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$pda_med_factor <- factor(data$pda_med, levels=c(2, 1))
      levels(data$pda_med_factor) <- c("No", "Yes")
    }
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$pda_sur)) 
    from_cols <- c("cath_date___tag","pda_dx", "pma_days","dod___tag")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$pda_sur <- 2
    id_list <- unique(data$subjectnbr[which( data$cath_date___tag==1 )])
    data$pda_sur[which(data$subjectnbr%in%id_list)] <- 1
    
    # derive denominator
    id_list_ex <- unique(data$subjectnbr[which(data$pma_days<=40*7 & data$dod___tag==1)])
    #id_list_ex <- union(id_list_ex, unique(data$subjectnbr[which(!data$pda_dx==1)]))
    data$pda_sur[which(data$subjectnbr%in%id_list_ex)]<- NA
    # convert to factor
    data$pda_sur <- factor(data$pda_sur, levels=c(2, 1))
    
    # assign attributes
    attr(data$pda_sur, "label") <- "PDA: surgically ligated or cardiac cath closure Y/N through exit up to 40w"
    attr(data$pda_sur, "type") <- "fct"
    attr(data$pda_sur, "unique_per_sbj") <- TRUE
    attr(data$pda_sur, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$pda_sur_factor <- factor(data$pda_sur, levels=c(2, 1))
      levels(data$pda_sur_factor) <- c("No", "Yes")
    }
  }, error = function(e){ print(e) })
  
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$nec_sur)) 
    from_cols <- c("necsx","pma_days","dod___tag")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$nec_sur <- 2
    id_list <- unique(data$subjectnbr[which( data$necsx==1 )])
    data$nec_sur[which(data$subjectnbr%in%id_list)] <- 1
    
    # derive denominator
    id_list_ex <- unique(data$subjectnbr[which(data$pma_days<=40*7 & data$dod___tag==1)])
    data$nec_sur[which(data$subjectnbr%in%id_list_ex)]<- NA
    # convert to factor
    data$nec_sur <- factor(data$nec_sur, levels=c(2, 1))
    
    # assign attributes
    attr(data$nec_sur, "label") <- "NEC: Surgical (Stage II or III) Y/N (%; n/N) through exit or 40w"
    attr(data$nec_sur, "type") <- "fct"
    attr(data$nec_sur, "unique_per_sbj") <- TRUE
    attr(data$nec_sur, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$nec_sur_factor <- factor(data$nec_sur, levels=c(2, 1))
      levels(data$nec_sur_factor) <- c("No", "Yes")
    }
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$nec_med)) 
    from_cols <- c("necyn","pma_days","dod___tag","nec_sur")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$nec_med <- 2
    id_list <- unique(data$subjectnbr[which( data$necyn==1 )])
    id_list_numer_ex <- unique(data$subjectnbr[which( data$nec_sur==1 )])
    id_list <- setdiff(id_list, id_list_numer_ex)
    data$nec_med[which(data$subjectnbr%in%id_list)] <- 1
    
    # derive denominator
    id_list_ex <- unique(data$subjectnbr[which(data$pma_days<=40*7 & data$dod___tag==1)])
    data$nec_med[which(data$subjectnbr%in%id_list_ex)]<- NA
    # convert to factor
    data$nec_med <- factor(data$nec_med, levels=c(2, 1))
    
    # assign attributes
    attr(data$nec_med, "label") <- "NEC: Medical (Stage II or III) Y/N (%; n/N) through exit or 40w"
    attr(data$nec_med, "type") <- "fct"
    attr(data$nec_med, "unique_per_sbj") <- TRUE
    attr(data$nec_med, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$nec_med_factor <- factor(data$nec_med, levels=c(2, 1))
      levels(data$nec_med_factor) <- c("No", "Yes")
    }
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    stopifnot(is.null(data$any_perf)) 
    from_cols <- c("isbowelperfyn","pma_days","dod___tag")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    data$any_perf <- 2
    id_list <- unique(data$subjectnbr[which( data$isbowelperfyn==1 )])
    data$any_perf[which(data$subjectnbr%in%id_list)] <- 1
    
    # derive denominator
    id_list_ex <- unique(data$subjectnbr[which(data$pma_days<=40*7 & data$dod___tag==1)])
    data$any_perf[which(data$subjectnbr%in%id_list_ex)]<- NA
    # convert to factor
    data$any_perf <- factor(data$any_perf, levels=c(2, 1))
    
    # assign attributes
    attr(data$any_perf, "label") <- "Spontaneous intestinal perforation (%; n/N) through exit or 40w"
    attr(data$any_perf, "type") <- "fct"
    attr(data$any_perf, "unique_per_sbj") <- TRUE
    attr(data$any_perf, "from_cols") <- paste0(from_cols, collapse = ";")
    
    if (decode_levels){
      data$any_perf_factor <- factor(data$any_perf, levels=c(2, 1))
      levels(data$any_perf_factor) <- c("No", "Yes")
    }
  }, error = function(e){ print(e) })
  
  tryCatch({
    
    # specify var to derive and dependent vars
    from_cols <- c("dc_weight", "dc_length", "dc_circum", "pma_days", "dod___tag")
    stopifnot(all(from_cols %in% colnames(data)))
    
    # derive numerator
    id_list_ex <- unique(data$subjectnbr[which(data$pma_days<=40*7 & data$dod___tag==1)])
    df_tmp <- data %>% filter(!subjectnbr %in% id_list_ex)%>%
      group_by(subjectnbr) %>%
      summarise(dc_weight40 = mean(dc_weight,na.rm = TRUE),
                dc_length40 = mean(dc_length,na.rm = TRUE),
                dc_circum40 = mean(dc_circum,na.rm = TRUE)) 
    df_tmp$dc_weight40_pctl <- est_pctl(df_tmp$dc_weight40)
    df_tmp$dc_length40_pctl <- est_pctl(df_tmp$dc_length40)
    df_tmp$dc_circum40_pctl <- est_pctl(df_tmp$dc_circum40)
    
    # derive denominator
    data <- merge_with_dict(data[,setdiff(colnames(data),c("dc_weight40","dc_length40","dc_circum40","dc_weight40_pctl","dc_length40_pctl","dc_circum40_pctl" ))], df_tmp, all.x=TRUE)
    
    # assign attributes
    attr(data$dc_weight40, "label") <- "Discharge weight (g) as 40w survivor"
    attr(data$dc_weight40,"type") <- "num"
    attr(data$dc_weight40,"unit") <- "gram"
    attr(data$dc_weight40,"unique_per_sbj") <- TRUE
    attr(data$dc_weight40, "from_cols") <- paste0(from_cols, collapse = ";")
    
    attr(data$dc_length40, "label") <- "Discharge length (cm) as 40w survivor"
    attr(data$dc_length40,"type") <- "num"
    attr(data$dc_length40,"unit") <- "cm"
    attr(data$dc_length40,"unique_per_sbj") <- TRUE
    attr(data$dc_length40, "from_cols") <- paste0(from_cols, collapse = ";")
    
    attr(data$dc_circum40, "label") <- "Discharge head circumference (cm) as 40w survivor"
    attr(data$dc_circum40,"type") <- "num"
    attr(data$dc_circum40,"unit") <- "cm"
    attr(data$dc_circum40,"unique_per_sbj") <- TRUE
    attr(data$dc_circum40, "from_cols") <- paste0(from_cols, collapse = ";")
    
    attr(data$dc_weight40_pctl, "label") <- "Discharge weight (g) percentile at exit or 52w. 40w survivors only"
    attr(data$dc_weight40_pctl,"type") <- "num"
    attr(data$dc_weight40_pctl,"unit") <- "gram"
    attr(data$dc_weight40_pctl,"unique_per_sbj") <- TRUE
    attr(data$dc_weight40_pctl, "from_cols") <- paste0(from_cols, collapse = ";")
    
    attr(data$dc_length40_pctl, "label") <- "Discharge length (cm) percentile at exit or 52w. 40w survivors only"
    attr(data$dc_length40_pctl,"type") <- "num"
    attr(data$dc_length40_pctl,"unit") <- "cm"
    attr(data$dc_length40_pctl,"unique_per_sbj") <- TRUE
    attr(data$dc_length40_pctl, "from_cols") <- paste0(from_cols, collapse = ";")
    
    attr(data$dc_circum40_pctl, "label") <- "Discharge head circumference (cm) percentile at exit or 52w. 40w survivors only"
    attr(data$dc_circum40_pctl,"type") <- "num"
    attr(data$dc_circum40_pctl,"unit") <- "cm"
    attr(data$dc_circum40_pctl,"unique_per_sbj") <- TRUE
    attr(data$dc_circum40_pctl, "from_cols") <- paste0(from_cols, collapse = ";")
    
    
  }, error = function(e){ print(e) })
  
  

  # ---- finalize dictionary ----
  # all variables
  for (all_varname in colnames(data)){
    attr(data[,all_varname], "varname") <- all_varname
  }
  # new derived variables without _factor
  for (new_varname in setdiff(colnames(data),colnames(data_org)) ){
    # source_file
    attr(data[[new_varname]], "source_file") <- "drvd"
    if(is.null(attr(data[[new_varname]], "type")) & endsWith(new_varname, "_factor") ){
      attr(data[[new_varname]], "type") <- "fct"
    }
    # unit
    if(attr(data[[new_varname]], "type")=="fct"){
      # attribute -- unit 
      if(all(unique(as.character(data[[new_varname]]))%in%c("0","1"))){ # if all the values are either 0 or 1 with no missingness
        attr(data[[new_varname]], "unit") <- "tag01"
      } else{
        attr(data[[new_varname]], "unit") <- paste0(levels(data[[new_varname]]), collapse = ";")
      }
    }
  }
  # all variables ending with "_factor"
  for (new_varname in colnames(data)[which(endsWith(colnames(data), "_factor"))] ) {
    if (gsub("_factor","",new_varname)%in%colnames(data)) {
      # overwrite label
      attr(data[[new_varname]], "label") <- paste0(as.character( attr( data[,gsub("_factor", "", new_varname)], "label")), " (EN)" )
      # synchronize the rest attributes for pair variables (ending with "_factor")
      # overwrite rest attributes such as "from_cols"
      for (attrname in setdiff(names(attributes(data[,gsub("_factor", "", new_varname)])), c("levels","class","varname","label","unit")) ){
        attr(data[[new_varname]],attrname) <- as.character(attr(data[,gsub("_factor", "", new_varname)], attrname))
      }
    }
  }
  
  
  dict_new <- get.dict(data)
  
  data <- assign.dict(data, dict_org, overwrite = TRUE)
  data <- assign.dict(data, dict_new, overwrite = TRUE)
  
  # ---- return new vars derived dataframe ----
  return(data)
  
}



