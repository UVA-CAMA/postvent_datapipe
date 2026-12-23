fix_tims <- function(data){
  # ---- base ----
  try(
    {
      # baby_time
      stopifnot(!is.null(data$baby_time))
      stopifnot(is.na(data$baby_time[data$subjectnbr==5034]))
      data$baby_time[data$subjectnbr==5034] <- "12:00"
      
    },TRUE
  )
  
  # ---- prnt ----
  try(
    {
      TRUE
    },TRUE
  )
  
  # ---- brea ----
  try(
    {
      TRUE
    },TRUE
  )
  
  # ---- brla ----
  try(
    {
      TRUE
    },TRUE
  )
  
  # ---- meds ----
  try(
    {
      TRUE
    },TRUE
  )
  
  # ---- resp ----
  try(
    {
      TRUE
    },TRUE
  )
  
  # ---- exit ----
  try(
    {
      TRUE
    },TRUE
  )
  
  # ---- dscg ----
  try(
    {
      TRUE
    },TRUE
  )
  
  
  # ---- outc ----
  try(
    {
      TRUE
    },TRUE
  )
  
  # ---- return factor-level-fixed dataframe ----
  return(data)
}

