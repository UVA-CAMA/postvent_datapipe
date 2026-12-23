viz_death_star <- function(measure, align_by, sort_by, group_by, mark, scale){
  
  data <- subset_df(data_viz,"40w")
  if (all_enroll){
    data <- data_viz
  }
  dict <- dict_viz
  
  # create death star required variables
  data$measure <- as.numeric(data[,as.character( dict$varname[dict$label==measure])])
  if (group_by=="None") {
    data$group <- 0
  } else {
    data$group <- data[,as.character( dict$varname[dict$label==group_by])]
  }
  if (mark=="None") {
    data$mark <- 0
  } else {
    data$mark <- data[,as.character(dict$varname[dict$label==mark]) ]
  }
  
  data$sort <- data[,dict$varname[dict$label==sort_by]]
  if (align_by == "Day0 of PMA"){
    data$relative_time <- data$pma_days
    data$dop <- 0 # day of pregenant
  } else if (align_by == "Day of Birth") {
    data$relative_time <- data$ca_days
    data$dop <- 0 - data$ga_days
  }
  
  if (scale=="Raw"){
    data$measure_final <- data$measure
    label(data$measure_final) <- measure
  }else if(scale=='Percentile (overall/2D)'){
    data$measure_pct <- est_pctl(data$measure)
    data$measure_final <- data$measure_pct 
    label(data$measure_final) <- paste0("joint percentile of ", measure)
  }else if(scale=='Percentile (by age)'){
    data$measure_scaled  <- NA
    data$measure_pct  <- NA
    for (t in unique(data$relative_time)){
      idx = data$relative_time==t # conditioned on time
      data$measure_scaled[which(idx)] <- (data$measure[which(idx)]-min(data$measure[which(idx)],na.rm=TRUE))/(max(data$measure[which(idx)],na.rm=TRUE)-min(data$measure[which(idx)],na.rm=TRUE))
      cuts <- seq(0,1,0.05)
      scaler <- data.frame(qt=as.vector(quantile(data$measure_scaled[which(idx)],cuts,na.rm=TRUE)),pt=cuts)
      scaler <- scaler %>% group_by(round(qt,4)) %>% summarise(pt=mean(pt)) %>% as.data.frame()
      colnames(scaler) <- c('qt','pt')
      for (i in 2:nrow(scaler)){
        data[which(idx & data$measure_scaled>=scaler$qt[i-1] & data$measure_scaled<scaler$qt[i]),'measure_pct']<-scaler$pt[i-1]
      }
    }
    data$measure_final <- data$measure_pct 
    label(data$measure_final) <- paste0("Age-grouped percentile of ", measure)
  }
  if (grepl("PeriodicBreath",measure)){
    data[which(data$posair_ynunk_drvd___tag==1),'measure_final']<-NA
  }
  
  # reset index
  new_idx_df <- data %>%
    group_by(subjectnbr) %>%
    summarise(sort_len = max(sort), group=unique(group), total_len=max(pma_days))%>%
    arrange(group,desc(sort_len)) %>% as.data.frame()
  new_idx_df$new_idx <- 1:nrow(new_idx_df)
  data <- merge(data, new_idx_df, by=c('subjectnbr'), all.x=TRUE)

  plot_obj <- ggplot(data, aes(x=relative_time/7, y=new_idx)) +
    geom_tile(aes(fill=measure_final)) + 
    geom_point(aes(x=dop/7),color='black',size=0.3, shape=1)+
    scale_fill_gradientn(colours = topo.colors(30)) +
    geom_point(data=data[which(data$baby_dob___tag==1),c('relative_time','new_idx')],color='black',size=0.3, shape=2) +
    geom_point(data=data[which(data$dod___tag==1),c('relative_time','new_idx')],color='black',size=1, shape=4) +
    geom_point(data=data[which(data$mark==1),c('relative_time','new_idx')], color='red',size=0.5, shape=3) +
    xlab(paste0('week relative to ',align_by))+
    labs(fill="") + 
    theme(axis.title.y=element_blank()) 
    

  
  return(plot_obj)
}
