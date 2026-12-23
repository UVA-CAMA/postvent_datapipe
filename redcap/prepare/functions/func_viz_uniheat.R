viz_uniheat <- function(num_inputs,fct_output,method="logit_rcs"){
  data <- subset_df(data_viz,"40w")
  if (all_enroll){
    data <- data_viz
  }
  dict <- dict_viz
  fct_output <- ifelse(fct_output=='Kernel Density Estimates',fct_output, dict$varname[which(dict$label==fct_output)])
  num_inputs <- dict$varname[which(dict$label%in%num_inputs)]
  
  if(fct_output=='Kernel Density Estimates'){
    plot_obj <- viz_uniheat_kde(data, num_inputs)
  }else{
    plot_obj <- viz_uniheat_prob(data, num_inputs, fct_output, method)
  }
  
  return(plot_obj)
  
}

viz_uniheat_prob <- function(data, num_inputs, fct_output, method){
  
  if ("ca_days"%in%colnames(data)){
    keys=c('subjectnbr','ca_days')
  }else{
    keys=c('subjectnbr')
  }
  data <- dplyr::distinct( data[,c(num_inputs,fct_output,keys)])
  main_level <- 1 # as.character( max(factor(data[,fct_output], ordered=TRUE)) )#maximum level 
  dof_max <- n_distinct(data[which(data[,fct_output]==main_level),"subjectnbr"])/15
  dof_list <- c(3,4,5)
  dof <- max(dof_list[which(dof_list<=dof_max)],na.rm=TRUE)
  
  df_result_all = data.frame()
  for(num_input in num_inputs){
    df_mdl <- NULL
    df_mdl <- data.frame(num_input=est_pctl(data[,num_input]), fct_output=data[,fct_output], cluster=as.factor(data[,"subjectnbr"]))
    df_mdl <- df_mdl[complete.cases(df_mdl$fct_output),]
    df_mdl$fct_output <- ifelse(df_mdl$fct_output==0, 0, 1) # until now fct_output should be num tag 01 
    
    if (method=="bootstrap"){
      df_result <- uni_bootstrap(df_mdl, num_input, fct_output)
    }else if(method=="loess"){
      df_result <- uni_loess(df_mdl, num_input, fct_output)
    }else if (method=="logit_rcs"){
      df_result <- uni_lrm_rcs(df_mdl, num_input, fct_output, dof)
    }
    if (!is.null(df_result)){
      df_result$var_name <- num_input
      df_result_all <- bind_rows(df_result_all, df_result)
    }
  }
  var_order <- df_result_all %>% group_by(var_name) %>% summarise(max_prob=max(prob)) %>% arrange(max_prob) %>% as.data.frame()
  df_result_all_sort <- dplyr::left_join(var_order,df_result_all)
  plot_obj <- ggplot(df_result_all_sort, aes(x=pctl,y=var_name))+
    geom_tile(aes(fill=prob)) +
    labs(fill="Probability",x="Percentile") + 
    theme(axis.title.y=element_blank()) + 
    scale_fill_gradientn(colours = rev(rainbow(7))) +
    scale_y_discrete(limits=var_order$var_name)
  
  return(plot_obj)
}

viz_uniheat_kde <- function(data, num_inputs){
  
  df_result_all = data.frame()
  for(num_input in num_inputs){
    x <- est_pctl(data[,num_input])
    den <- density(x[!is.na(x)])
    df_result_all <- bind_rows(df_result_all, data.frame(
      pctl=round((den$x-min(den$x))/(max(den$x)-min(den$x)),2), 
      density_scaled=round((den$y-min(den$y))/(max(den$y)-min(den$y)),2),
      var_name=num_input
    ))
  }
  plot_obj <- ggplot(df_result_all, aes(x=pctl,y=var_name))+
    geom_tile(aes(fill=density_scaled)) +
    labs(fill="KDE",x="Percentile") + 
    theme(axis.title.y=element_blank()) + 
    scale_fill_gradientn(colours = terrain.colors(10))
  
  return(plot_obj)
}

uni_lrm_rcs <- function(df_mdl,num_input,fct_output, dof){
  df_result <- NULL
  try({
        fml <- formula(paste0("as.factor(fct_output) ~ rcs(num_input,",dof,")"))
        dd <- rms::datadist(df_mdl)
        base::options(datadist=dd, na.action=na.omit)
        mdl <- rms::robcov(rms::lrm(fml, x=TRUE, y=TRUE, data=df_mdl), cluster=df_mdl$cluster)
        df_fit <- rms::Predict(mdl,num_input, fun=plogis)
        df_result <- data.frame(pctl=df_fit$num_input, prob=df_fit$yhat)
        df_result$pctl <- round(df_result$pctl,2)
      
    },TRUE
  )
  return(df_result)
}


uni_loess <- function(df_mdl, num_input, fct_output){
  df_result <- NULL
  tryCatch({
    df_mdl$num_output <- df_mdl$fct_output
    fml <- formula("num_output ~ num_input")
    mdl <- loess(fml,data=df_mdl)
    newx <- c(seq(0,100,1)/100)[2:101]
    yhat <- predict(mdl,newx)
    df_result <- data.frame(pctl=newx, prob=yhat)
    df_result$pctl <- round(df_result$pctl,2)
  },error=function(e){message(paste0("skip ",num_input, "for ", fct_output, " because: ", e))})
  return(df_result)
}

uni_bootstrap <- function(df_mdl, num_input, fct_output, ncut=50){
  df_mdl <- df_mdl[complete.cases(df_mdl),]
  df_mdl$num_output <- as.numeric(df_mdl$fct_output)-1
  cuts <- c(seq(0,ncut,1)/ncut)
  us <- cuts[2:length(cuts)]
  ls <- cuts[1:length(cuts)-1]
  prob_vec <- c()
  for (i in 1:ncut){
    prob <- NA
    out_lst <- df_mdl[which(df_mdl$num_input>=ls[i] & df_mdl$num_input<us[i]),'num_output']
    if (length(out_lst)>0){
      prob <- mean(sample(out_lst,100,replace=TRUE))
    }
    prob_vec <- c(prob_vec,prob)
  }
  df_result <- data.frame(pctl=us, prob=prob_vec)
  df_result$pctl <- round(df_result$pctl,2)
  return(df_result)
}
