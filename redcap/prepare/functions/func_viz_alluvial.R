viz_alluvial <- function(bap_event=bap_events[1], num_res, weekly="day1", show=c("Discharged","Dead","NA"), weeks=c(28,36,40)){
  data <- subset_df(data_viz,"40w")
  if (all_enroll){
    data <- data_viz
  }
  dict <- dict_viz
  if (num_res=='Proportion of duration per day'){
    measure <- paste0(bap_event,"_prop")
  } else if (num_res=='Event counts per day'){
    measure <- paste0(bap_event,"_event_count")
  } else if (num_res=='Duration in minutes per day'){
    measure <- paste0(bap_event,"_event_dur_min")
  }
  
  data$measure <- data[,measure]
  if (grepl("PeriodicBreath",measure)){
    data[which(data$posair_ynunk_drvd___tag==1),'measure']<-NA
  }
  
  # --- status of interest ---
  # pct [0,25), [25,50), [50,75), [75,90), [90,100]
  # death
  # discharged
  # NA
  #weeks=c(28,36,40)
  weeks = as.numeric(weeks)
  df_all <- data.frame()
  if (weekly == "day1"){
    pma_snapshots_start <- weeks*7
    pma_snapshots_stop <- weeks*7
  }else if(weekly == "average"){
    pma_snapshots_start <- weeks*7
    pma_snapshots_stop <- weeks*7+7
  }
  
  for(i in 1:length(weeks)){
    snap=pma_snapshots_start[i]
    df <- data %>% filter(pma_days>=pma_snapshots_start[i]&pma_days<=pma_snapshots_stop[i]) %>% 
      select(subjectnbr, measure, pma_days) %>%
      group_by(subjectnbr) %>%
      summarise(measure=mean(measure,na.rm=TRUE)) %>%
      as.data.frame()
    subjectnbr <- as.character( unique(data$subjectnbr) )
    df_id <- data.frame(subjectnbr)
    df <- merge(df_id, df, by=c('subjectnbr'), all.x=TRUE)
    
    df$status <- "NA" 
    intervals <- c(0, 0.25, 0.5, 0.75, 0.90, 0.95, 1)
    scaler <- data.frame(q = quantile(df$measure,probs =intervals, na.rm=TRUE))
    scaler$p <- as.numeric( gsub("%","",rownames(scaler)) )
    scaler <- scaler %>% group_by(q) %>% summarise(min_p=min(p, na.rm = TRUE))
    q <- scaler$q
    p <- as.integer( scaler$min_p )
    
    for(j in 2:length(q)){
      df$status[which(df$measure>=q[j-1]&df$measure<q[j])]<- paste0("[",round(p[j-1]),"th, ", round(p[j]), "th)")
      if (j==length(q)) df$status[which(df$measure>=q[j-1]&df$measure<=q[j])]<- paste0("[",round(p[j-1]),"th, ", round(p[j]), "th]")
    }
    
    sbj_exit <- data %>% group_by(subjectnbr) %>% 
      filter(pma_days<=snap) %>%
      filter(any(exit_date___tag==1)) %>%
      select(subjectnbr) %>%
      as.data.frame()
    df$status[df$subjectnbr %in% sbj_exit$subjectnbr] <- "Discharged"
    sbj_dead <- data %>% group_by(subjectnbr) %>% 
      filter(pma_days<=snap) %>%
      filter(any(dod___tag==1)) %>%
      select(subjectnbr) %>%
      as.data.frame()
    df$status[df$subjectnbr %in% sbj_dead$subjectnbr] <- "Dead"
    if(grepl("PeriodicBreath",measure)){
      sbj_ontube <- data %>% group_by(subjectnbr) %>% 
        filter(pma_days>=pma_snapshots_start[i]&pma_days<=pma_snapshots_stop[i]) %>%
        filter(all(posair_ynunk_drvd___tag==1)) %>%
        select(subjectnbr) %>%
        as.data.frame()
      df$status[df$subjectnbr %in% sbj_ontube$subjectnbr] <- "On-tube"
    }
    
    df$status <- factor(df$status,
                        levels= c("NA","Dead","Discharged","On-tube",
                                  "[0th, 25th)","[0th, 50th)","[0th, 75th)","[0th, 90th)","[0th, 95th)","[0th, 100th]",
                                  "[25th, 50th)","[50th, 75th)","[75th, 90th)","[90th, 95th)","[95th, 100th]"
                                  ) 
                        )
    df$pma_group <- paste0("week ",weeks[i])
    df <- df[,c('subjectnbr','pma_group','status')]
    df_all <- bind_rows(df_all, df)
  }
  exclude <- setdiff(c("NA","Discharged","Dead"),show)
  plot_obj <- ggplot(df_all[!df_all$status%in%exclude,],
         aes(x = pma_group, stratum = status, alluvium =subjectnbr,
             fill = status, label = status)) +
    scale_x_discrete(expand = c(.1, .1)) +
    geom_flow() +
    geom_stratum(alpha = .5) +
    geom_text(stat = "stratum", size = 5) +
    theme(legend.position = "none",
          axis.title.x=element_blank()) 
  
  return(plot_obj)
  
}

