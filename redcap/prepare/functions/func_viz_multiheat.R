viz_multiheat <-function(){
  
}
# multi-variable logistic regression modeling
multi_lrm <- function(df_mdl, x_names=c(), tag_y_name, key_name, cv=NULL){
  
  df_mdl$key <- df_mdl[,key_name]
  df_mdl$tag_y <- df_mdl[,tag_y_name]
  
  # assure tag_y is binary
  
  
  # prepare formula
  fml <- formula("")
  
  tryCatch({
    # use rms package
  },
  error = function(e){
    message("rms failed. using glm instead.")
    # use glm package
    
  })
  
  
}