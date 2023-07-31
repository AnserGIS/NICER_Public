# plumber.R
source("NICER_Main3.R")
source("NICER_SetUp2.R")
#* Echo the parameter that was sent in
#* @param msg The message to echo back.
#* @get /echo
function(msg=""){
  list(msg = paste0("The message is: '", msg, "'"))
  print(msg)
  System14.R.SystemRun(msg)
}


