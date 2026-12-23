fix_vars <- function(data){
  
  # fix levels for factor variables if possible 
  data = fix_levels(data)
  
  # fix numeric variables if possible
  data = fix_nums(data)
  
  # fix date variables if possible
  data = fix_dats(data)
  
  # fix time variables of possible
  data = fix_tims(data)
  
  return(data)
}
