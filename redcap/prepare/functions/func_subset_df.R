subset_df <- function(df, paper, exclude_list=c()){
  
  if (paper == "40w"){
    exclude_list <- union(exclude_list, as.character( c(1073, 1076, 2008, 2043, 2069,
                                                        3026, 4042, 4053, 4054, 4092, 
                                                        5007, 5008, 5014, 2139, 2140, 
                                                        3050, 3059, 3078, 3097, 3144,
                                                        5004, 5030) ))
    
    if (!is.null(df$subjectnbr_deid)) df$subjectnbr <- as.character( round(as.numeric(df$subjectnbr_deid)/3) )
    if ("pma_days" %in% colnames(df)) df <- df %>% filter(pma_days<=40*7) %>%as.data.frame()
    df <- df %>% filter(!subjectnbr %in% exclude_list) %>% as.data.frame()# losing attributes
  }
  
  if (paper == "36w"){
    # exclude_list <- union(exclude_list, as.character( c(1073, 1076, 2008, 2043, 2069, 
    #                                                     3026, 4042, 4053, 4054, 4092, 
    #                                                     5007, 5008, 5014, 2139, 2140, 
    #                                                     3059, 3078, 5004, 5030) ))
    exclude_list <- union(exclude_list, as.character( c(1073, 1076, 2008, 2043, 2069,
                                                        3026, 4042, 4053, 4054, 4092, 
                                                        5007, 5008, 5014, 2139, 2140, 
                                                        3050, 3059, 3078, 3097, 3144,
                                                        5004, 5030) ))
    if (!is.null(df$subjectnbr_deid)) df$subjectnbr <- as.character( round(as.numeric(df$subjectnbr_deid)/3) )
    if ("pma_days" %in% colnames(df)) df <- df %>% filter(pma_days<=36*7) %>%as.data.frame()
    df <- df %>% filter(!subjectnbr %in% exclude_list) %>% as.data.frame()# losing attributes
  }
  
  return(df)
}

