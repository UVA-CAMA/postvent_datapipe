# ---- one-hot coding for daily medication records ----
prep_df_meds_daily <- function(data_folder_path="./data") {
  
  # prepare medication raw data
  df_meds <- prep_df_redcap("meds", data_folder_path=data_folder_path)
  
  # prepare key raw data for valid time sequence
  df_keys  <- prep_df_keys(data_folder_path=data_folder_path)
 
  # prepare base raw data 
  df_base <- prep_df_redcap("base", data_folder_path = data_folder_path)
  
  # generate dupilicating daily medication records
  data <- merge_with_dict(x=df_keys, y=df_meds, all.x =TRUE)
  
 
  
  # ----- one-hot medlist variables  -----
  med_group <- "medlist"
  dict <- as.data.frame(
    cbind(
      code = c("1","2","3","4","5","6","7","8","9","10","11","12","13","14","15"),
      name = c("Inhaled Steroid","Systemic Steroid","Methylxanthines or Doxapram","Caffeine levels (if obtained)","Diuretics (administered regularly for more than one consecutive week)","Bronchodilators","Antimicrobials","Sedatives/Analgesics","Phenobarbital","Synthroid","Surfactant","Sildenafil","Vitamin A","Nitric Oxide","Vaccines")
    )
  )
  for (i in 1:nrow(dict)){
    # set medication code
    med.code <- dict$code[i]
    med.name <- dict$name[i]
    # set new numeric variable (one-hot) name
    var <- paste0(med_group, "___", med.code,"___doses")
    # create new column with default numeric 0
    data[,var] <- 0
    # for each patient, one-hot label on-med dates 
    for (id in unique(data$subjectnbr)){
      # label out courses (med_start, med_stop) when the patient was on this medication 
      med_courses <- data[which( (data$subjectnbr==id) & (data[,med_group]==med.code)), c("med_start", "med_stop" ) ]
      
      # one-hot on-medication dates for this patient if there is at least one course
      if (nrow(med_courses)>=1){
        # for each course of medication
        for (course in 1:nrow(med_courses)){
          # find start date and stop date of each medication course
          date_start <- as.Date( med_courses[course, "med_start"][[1]])
          date_stop <- as.Date( med_courses[course, "med_stop"][[1]])
          # for surfactant (doses) count, med_stop = med_start
          if (is.na(date_stop)) {
            date_stop <- date_start
          }
          # add numeric 1 to on-med dates
          data[which( (data$subjectnbr==id) & (data$ts>=date_start & data$ts<=date_stop)), var] <- data[which( (data$subjectnbr==id) & (data$ts>=date_start & data$ts<=date_stop)), var] + 1
        }
      }
    }
    # add readable label to new variable
    label(data[, var]) <- paste(med.name,'doses today') 
    attr(data[, var],"type")<-"num"
    attr(data[, var],"unit")<-"dose"
    attr(data[, var],"unique_per_sbj")<-FALSE
    
    # # add readable twin factor variable
    # data[, paste0(var, ".factor")] <- factor(data[,var], levels = c(0, 1))
    # levels(data[, paste0(var, ".factor")]) <- c("No", "Yes")
    # label(data[, paste0(var, ".factor")]) <- paste(med.name,'doses today')
  }
  rm(med_group, dict, i, med.code, med.name, var, id, med_courses, course, date_start, date_stop)
  
  # ----- one-hot systemic_type variables  -----
  med_group <- "systemic_type"
  dict <- as.data.frame(
    cbind(
      code = c("1","2","3","4","5"),
      name = c("Dexamethasone","Hydrocortisone","Prednisone/Prednisolone","Methylprednisolone","Other (do not specify)")
    )
  )
  for (i in 1:nrow(dict)){
    # set medication code
    med.code <- dict$code[i]
    med.name <- dict$name[i]
    # set new numeric variable (one-hot) name
    var <- paste0(med_group, "___", med.code,"___doses")
    # create new column with default numeric 0
    data[,var] <- 0
    # for each patient, one-hot label on-med dates 
    for (id in unique(data$subjectnbr)){
      # label out courses (med_start, med_stop) when the patient was on this medication 
      med_courses <- data[which( (data$subjectnbr==id) & (data[,med_group]==med.code)), c("med_start", "med_stop" ) ]
      
      # one-hot on-medication dates for this patient if there is at least one course
      if (nrow(med_courses)>=1){
        # for each course of medication
        for (course in 1:nrow(med_courses)){
          # find start date and stop date of each medication course
          date_start <- as.Date( med_courses[course, "med_start"][[1]])
          date_stop <- as.Date( med_courses[course, "med_stop"][[1]])
          # add numeric 1 to on-med dates
          data[which( (data$subjectnbr==id) & (data$ts>=date_start & data$ts<=date_stop)), var] <- data[which( (data$subjectnbr==id) & (data$ts>=date_start & data$ts<=date_stop)), var] + 1
        }
      }
    }
    # add readable label to new variable
    label(data[, var]) <- paste(med.name,'doses today') 
    attr(data[, var],"type")<-"num"
    attr(data[, var],"unit")<-"dose"
    attr(data[, var],"unique_per_sbj")<-FALSE
    # # add readable twin factor variable
    # data[, paste0(var, ".factor")] <- factor(data[,var], levels = c(0, 1))
    # levels(data[, paste0(var, ".factor")]) <- c("No", "Yes")
    # label(data[, paste0(var, ".factor")]) <- paste(med.name,'doses today')
  }
  rm(med_group, dict, i, med.code, med.name, var, id, med_courses, course, date_start, date_stop)
  
  # ----- one-hot methdox_type variables  -----
  med_group <- "methdox_type"
  dict <- as.data.frame(
    cbind(
      code = c("1","2","3","4","5"),
      name = c("Caffeine Citrate","Aminophylline","Theophylline","Other methylxanthine","Doxapram")
    )
  )
  for (i in 1:nrow(dict)){
    # set medication code
    med.code <- dict$code[i]
    med.name <- dict$name[i]
    # set new numeric variable (one-hot) name
    var <- paste0(med_group, "___", med.code,"___doses")
    # create new column with default numeric 0
    data[,var] <- 0
    # for each patient, one-hot label on-med dates 
    for (id in unique(data$subjectnbr)){
      # label out courses (med_start, med_stop) when the patient was on this medication 
      med_courses <- data[which( (data$subjectnbr==id) & (data[,med_group]==med.code)), c("med_start", "med_stop" ) ]
      
      # one-hot on-medication dates for this patient if there is at least one course
      if (nrow(med_courses)>=1){
        # for each course of medication
        for (course in 1:nrow(med_courses)){
          # find start date and stop date of each medication course
          date_start <- as.Date( med_courses[course, "med_start"][[1]])
          date_stop <- as.Date( med_courses[course, "med_stop"][[1]])
          # add numeric 1 to on-med dates
          data[which( (data$subjectnbr==id) & (data$ts>=date_start & data$ts<=date_stop)), var] <- data[which( (data$subjectnbr==id) & (data$ts>=date_start & data$ts<=date_stop)), var] + 1
        }
      }
    }
    # add readable label to new variable
    label(data[, var]) <- paste(med.name,'doses today') 
    attr(data[, var],"type")<-"num"
    attr(data[, var],"unit")<-"dose"
    attr(data[, var],"unique_per_sbj")<-FALSE
    # # add readable twin factor variable
    # data[, paste0(var, ".factor")] <- factor(data[,var], levels = c(0, 1))
    # levels(data[, paste0(var, ".factor")]) <- c("No", "Yes")
    # label(data[, paste0(var, ".factor")]) <- paste(med.name,'doses today')
  }
  
  rm(med_group, dict, i, med.code, med.name, var, id, med_courses, course, date_start, date_stop)
  
  
  # ----- one-hot diuretic_type variables  -----
  med_group <- "diuretic_type"
  dict <- as.data.frame(
    cbind(
      code = c("1","2"),
      name = c("Thiazides","Loop diuretics (Furosemide/Bumetanide, etc.)")
    )
  )
  for (i in 1:nrow(dict)){
    # set medication code
    med.code <- dict$code[i]
    med.name <- dict$name[i]
    # set new numeric variable (one-hot) name
    var <- paste0(med_group, "___", med.code,"___doses")
    # create new column with default numeric 0
    data[,var] <- 0
    # for each patient, one-hot label on-med dates 
    for (id in unique(data$subjectnbr)){
      # label out courses (med_start, med_stop) when the patient was on this medication 
      med_courses <- data[which( (data$subjectnbr==id) & (data[,med_group]==med.code)), c("med_start", "med_stop" ) ]
      
      # one-hot on-medication dates for this patient if there is at least one course
      if (nrow(med_courses)>=1){
        # for each course of medication
        for (course in 1:nrow(med_courses)){
          # find start date and stop date of each medication course
          date_start <- as.Date( med_courses[course, "med_start"][[1]])
          date_stop <- as.Date( med_courses[course, "med_stop"][[1]])
          # add numeric 1 to on-med dates
          data[which( (data$subjectnbr==id) & (data$ts>=date_start & data$ts<=date_stop)), var] <- data[which( (data$subjectnbr==id) & (data$ts>=date_start & data$ts<=date_stop)), var] + 1
        }
      }
    }
    # add readable label to new variable
    label(data[, var]) <- paste(med.name,'doses today') 
    attr(data[, var],"type")<-"num"
    attr(data[, var],"unit")<-"dose"
    attr(data[, var],"unique_per_sbj")<-FALSE
    # # add readable twin factor variable
    # data[, paste0(var, ".factor")] <- factor(data[,var], levels = c(0, 1))
    # levels(data[, paste0(var, ".factor")]) <- c("No", "Yes")
    # label(data[, paste0(var, ".factor")]) <- paste(med.name,'doses today')
  }
  
  rm(med_group, dict, i, med.code, med.name, var, id, med_courses, course, date_start, date_stop)
  
  
  # ----- one-hot bronch_type variables  -----
  med_group <- "bronch_type"
  dict <- as.data.frame(
    cbind(
      code = c("1","2","3"),
      name = c("Albuterol","Ipratropium","Other")
    )
  )
  for (i in 1:nrow(dict)){
    # set medication code
    med.code <- dict$code[i]
    med.name <- dict$name[i]
    # set new numeric variable (one-hot) name
    var <- paste0(med_group, "___", med.code,"___doses")
    # create new column with default numeric 0
    data[,var] <- 0
    # for each patient, one-hot label on-med dates 
    for (id in unique(data$subjectnbr)){
      # label out courses (med_start, med_stop) when the patient was on this medication 
      med_courses <- data[which( (data$subjectnbr==id) & (data[,med_group]==med.code)), c("med_start", "med_stop" ) ]
      
      # one-hot on-medication dates for this patient if there is at least one course
      if (nrow(med_courses)>=1){
        # for each course of medication
        for (course in 1:nrow(med_courses)){
          # find start date and stop date of each medication course
          date_start <- as.Date( med_courses[course, "med_start"][[1]])
          date_stop <- as.Date( med_courses[course, "med_stop"][[1]])
          # add numeric 1 to on-med dates
          data[which( (data$subjectnbr==id) & (data$ts>=date_start & data$ts<=date_stop)), var] <- data[which( (data$subjectnbr==id) & (data$ts>=date_start & data$ts<=date_stop)), var] + 1
        }
      }
    }
    # add readable label to new variable
    label(data[, var]) <- paste(med.name,'doses today') 
    attr(data[, var],"type")<-"num"
    attr(data[, var],"unit")<-"dose"
    attr(data[, var],"unique_per_sbj")<-FALSE
    # # add readable twin factor variable
    # data[, paste0(var, ".factor")] <- factor(data[,var], levels = c(0, 1))
    # levels(data[, paste0(var, ".factor")]) <- c("No", "Yes")
    # label(data[, paste0(var, ".factor")]) <- paste(med.name,'doses today')
  }
  rm(med_group, dict, i, med.code, med.name, var, id, med_courses, course, date_start, date_stop)
  
  
  
  # ----- one-hot antimicro_type variables  -----
  med_group <- "antimicro_type"
  dict <- as.data.frame(
    cbind(
      code = c("1","2","3"),
      name = c("Prophylactic (GU)", "Empiric/treatment", "Unknown")
    )
  )
  for (i in 1:nrow(dict)){
    # set medication code
    med.code <- dict$code[i]
    med.name <- dict$name[i]
    # set new numeric variable (one-hot) name
    var <- paste0(med_group, "___", med.code,"___doses")
    # create new column with default numeric 0
    data[,var] <- 0
    # for each patient, one-hot label on-med dates 
    for (id in unique(data$subjectnbr)){
      # label out courses (med_start, med_stop) when the patient was on this medication 
      med_courses <- data[which( (data$subjectnbr==id) & (data[,med_group]==med.code)), c("med_start", "med_stop" ) ]
      
      # one-hot on-medication dates for this patient if there is at least one course
      if (nrow(med_courses)>=1){
        # for each course of medication
        for (course in 1:nrow(med_courses)){
          # find start date and stop date of each medication course
          date_start <- as.Date( med_courses[course, "med_start"][[1]])
          date_stop <- as.Date( med_courses[course, "med_stop"][[1]])
          # add numeric 1 to on-med dates
          data[which( (data$subjectnbr==id) & (data$ts>=date_start & data$ts<=date_stop)), var] <- data[which( (data$subjectnbr==id) & (data$ts>=date_start & data$ts<=date_stop)), var] + 1
        }
      }
    }
    # add readable label to new variable
    label(data[, var]) <- paste(med.name,'doses today') 
    attr(data[, var],"type")<-"num"
    attr(data[, var],"unit")<-"dose"
    attr(data[, var],"unique_per_sbj")<-FALSE
    # # add readable twin factor variable
    # data[, paste0(var, ".factor")] <- factor(data[,var], levels = c(0, 1))
    # levels(data[, paste0(var, ".factor")]) <- c("No", "Yes")
    # label(data[, paste0(var, ".factor")]) <- paste(med.name,'doses today')
  }
  rm(med_group, dict, i, med.code, med.name, var, id, med_courses, course, date_start, date_stop)
  
  
  
  # ----- one-hot sed_type variables  -----
  med_group <- "sed_type"
  dict <- as.data.frame(
    cbind(
      code = c("1","2","3"),
      name = c("Benzodiazepines","Opiates","Other sedative/analgesic")
    )
  )
  for (i in 1:nrow(dict)){
    # set medication code
    med.code <- dict$code[i]
    med.name <- dict$name[i]
    # set new numeric variable (one-hot) name
    var <- paste0(med_group, "___", med.code,"___doses")
    # create new column with default numeric 0
    data[,var] <- 0
    # for each patient, one-hot label on-med dates 
    for (id in unique(data$subjectnbr)){
      # label out courses (med_start, med_stop) when the patient was on this medication 
      med_courses <- data[which( (data$subjectnbr==id) & (data[,med_group]==med.code)), c("med_start", "med_stop" ) ]
      
      # one-hot on-medication dates for this patient if there is at least one course
      if (nrow(med_courses)>=1){
        # for each course of medication
        for (course in 1:nrow(med_courses)){
          # find start date and stop date of each medication course
          date_start <- as.Date( med_courses[course, "med_start"][[1]])
          date_stop <- as.Date( med_courses[course, "med_stop"][[1]])
          # add numeric 1 to on-med dates
          data[which( (data$subjectnbr==id) & (data$ts>=date_start & data$ts<=date_stop)), var] <- data[which( (data$subjectnbr==id) & (data$ts>=date_start & data$ts<=date_stop)), var] + 1
        }
      }
    }
    # add readable label to new variable
    label(data[, var]) <- paste(med.name,'doses today') 
    attr(data[, var],"type")<-"num"
    attr(data[, var],"unit")<-"dose"
    attr(data[, var],"unique_per_sbj")<-FALSE
    
    # # add readable twin factor variable
    # data[, paste0(var, ".factor")] <- factor(data[,var], levels = c(0, 1))
    # levels(data[, paste0(var, ".factor")]) <- c("No", "Yes")
    # label(data[, paste0(var, ".factor")]) <- paste(med.name,'doses today')
  }
  rm(med_group, dict, i, med.code, med.name, var, id, med_courses, course, date_start, date_stop)
  
  for (new_varname in colnames(data)){
    attr(data[,new_varname],"varname") <- new_varname
  }
  
  
  # ---- remove old meds columns (which would cause duplicate rows) ----
  dict_tmp <- get.dict(data)
  data <- data %>% select(-setdiff(colnames(df_meds), c("subjectnbr","ts"))) %>% distinct() %>% as.data.frame()
  data$any_med___doses <- rowSums(data[,colnames(data)[which(endsWith(colnames(data), "___doses"))]])
  data_keys <- data[,c("subjectnbr","ts")]
  data <- data %>% select(ends_with("___doses")) %>% mutate_all(list(tag=~ifelse(.>0,1,0))) %>% as.data.frame()
  data$subjectnbr <- data_keys$subjectnbr
  data$ts <- data_keys$ts
  
  # ----- default date of birth with surfactant if resuscit == 7 -----
  surfact_birth_list <- df_base[which(df_base$resuscit_options___7==1),c("subjectnbr", "baby_dob")]
  for (rn in rownames(surfact_birth_list)){
    #print( data$medlist___11___doses[which(data$subjectnbr== surfact_birth_list[rn, "subjectnbr"] & data$ts==surfact_birth_list[rn, "baby_dob"])])
    old_val <- data$medlist___11___doses[which(data$subjectnbr== surfact_birth_list[rn, "subjectnbr"] & data$ts==surfact_birth_list[rn, "baby_dob"])]
    data$medlist___11___doses[which(data$subjectnbr== surfact_birth_list[rn, "subjectnbr"] & data$ts==surfact_birth_list[rn, "baby_dob"])] <- old_val + 1
    #print( data$medlist___11___doses[which(data$subjectnbr== surfact_birth_list[rn, "subjectnbr"] & data$ts==surfact_birth_list[rn, "baby_dob"])])
  }
  
  
  
  label(data$any_med___doses) <- 'Doses of any medication today'
  attr(data$any_med___doses,"varname")<-"any_med___doses"
  attr(data$any_med___doses,"type")<-"num"
  attr(data$any_med___doses,"unit")<-"dose"
  attr(data$any_med___doses,"unique_per_sbj")<-FALSE
  
  for(var in colnames(data)[which(endsWith(colnames(data), "___doses_tag"))]){
    label(data[, var]) <- paste("Any ",attr(data[, gsub("_tag", "", var)], "label")) 
    attr(data[, var],  "varname") <- var
    attr(data[, var],"type")<-"fct"
    attr(data[, var],"unit")<-"tag01"
    attr(data[, var],"unique_per_sbj")<-FALSE
  }
  
  dict_tmp2 <- get.dict(data)
  
  data <- derive_vars(data)
  data <- assign.dict(data, dict_tmp)
  data <- assign.dict(data, dict_tmp2)
  
  
  
  return(data)
}


