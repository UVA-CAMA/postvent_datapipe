viz_pct_curve <- function(bap_event, num_res, group_by, age_by){
  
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
  
  data$measure <- data[, measure]
  data$group <- as.character(data[,as.character(dict$varname[dict$label==group_by])])
  data$time <- as.numeric(data[,as.character(dict$varname[dict$label==age_by])])
  if (grepl("PeriodicBreath",measure)){
    data <- data[which(data$posair_ynunk_drvd___tag==0),]
  }
  
  
  intervals <- c(0.5, 0.25, 0.75, 0.90, 0.95)
  df_all <- data %>% group_by(time) %>% summarise(n_sbj = n_distinct(subjectnbr), # how many babies have the data
                                               q_val = quantile(measure, probs = intervals, na.rm=TRUE),
                                               percentile = as.factor(intervals)) %>% as.data.frame()
  df_all$group <- 'All'
  df_grouped <- data %>% group_by(group, time) %>% summarise(n_sbj = n_distinct(subjectnbr),
                                                           q_val = quantile(measure, probs = intervals, na.rm=TRUE),
                                                           percentile = as.factor(intervals)) %>% as.data.frame()
  df <- dplyr::bind_rows(df_all, df_grouped)
  df$group <- factor(df$group,levels = c('All',sort(unique(data$group))))
  
  p1 <- ggplot(df[!is.na(df$group),], aes(x=time/7, y=q_val)) +
    geom_line(aes(linetype=percentile),size=0.5, color='grey') +
    geom_smooth(aes(linetype=percentile),size=0.5, color='black') +
    geom_smooth(data=df[!is.na(df$group)&df$percentile==0.5,], size=0.7, color='red') +
    scale_linetype_manual(values=c(5,1,2,3,4)) +
    xlab(age_by)+
    ylab(dict$label[which(dict$varname==measure)])+
    #ylab("selected measurement")+
    ylim(min(df$q_val,na.rm=TRUE)*0.9, max(as.numeric(quantile(df$q_val, 0.99,na.rm = TRUE)),na.rm=TRUE)) + 
    facet_wrap(~ group, ncol = 3) + 
    theme(axis.title.x=element_blank()) 
  
  # ---- histogram for denominator
  df_all_denom <- data %>% group_by(time) %>% summarise(n_sbj = n_distinct(subjectnbr)) %>% as.data.frame()
  df_all_denom$group="All"
  df_grouped_denom <- data %>% group_by(group, time) %>% summarise(n_sbj = n_distinct(subjectnbr)) %>% as.data.frame()
  df_denom <- dplyr::bind_rows(df_all_denom, df_grouped_denom)
  df_denom$group <- factor(df_denom$group,levels = c('All',sort(unique(data$group))))
  
  p2 <- ggplot(df_denom[!is.na(df_denom$group),], aes(x=time/7, y=n_sbj)) +
    geom_bar(stat="identity") + 
    facet_wrap(~ group, ncol = 3) +
    xlab(age_by) +
    ylab('denominator')
  
  
  plot_obj <- ggpubr::ggarrange(p1,p2,
                    ncol=1,nrow=2,
                    heights=c(1,0.8),
                    common.legend = TRUE,
                    legend="right")
  
  return(plot_obj)
}


viz_2d_heat <- function(bap_event, num_res, group_by, age_by){


  data <- data_viz
  dict <- dict_viz
  if (num_res=='Proportion of duration per day'){
    measure <- paste0(bap_event,"_prop")
  } else if (num_res=='Event counts per day'){
    measure <- paste0(bap_event,"_event_count")
  } else if (num_res=='Duration in minutes per day'){
    measure <- paste0(bap_event,"_event_dur_min")
  }

  data$measure <- data[, measure]
  data$group <- data[,as.character(dict$varname[dict$label==group_by])]
  data$time <- data[,as.character(dict$varname[dict$label==age_by])]
  if (grepl("PeriodicBreath",measure)){
    data <- data[which(data$posair_ynunk_drvd___tag==0),]
  }


  data_new <- data
  data_new$group <- "All"
  df_2d <- bind_rows(data_new, data)
  df_2d <- df_2d[complete.cases(df_2d$group),]

  plot_obj <- ggplot(df_2d, aes(x=time/7, y=ga_days/7 )) +
    geom_tile(aes(fill=measure)) +
    facet_wrap(~ group, ncol = 3) +
    #scale_fill_gradientn(colours = rev(rainbow(7))) +
    scale_fill_gradientn(colours = terrain.colors(10)) +
    #scale_fill_gradientn(colours = colorspace::diverge_hcl(7)) +
    ylab("Gestational Age(w)") +
    xlab(age_by) +
    labs(fill="selected measurement")+
    theme(legend.key.height = unit(dev.size()[2] / 400, "inches"),
          legend.key.width = unit(dev.size()[1] / 30, "inches"),
          legend.position = "bottom" )
  
  return(plot_obj)

}








