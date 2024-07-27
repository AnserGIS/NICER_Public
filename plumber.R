#### The file which actually runs is in /app within the container and created on build ###
##########################################################################################
# plumber.R

#browser("test")
source("/home/rstudio/foobar/NICER/NICER_SetUp2.R")
source("/home/rstudio/foobar/NICER/System16.R")

#pr <- plumb("plumber.R")
#options("plumber.port" = 8004)
# get port number from environment variable
#port <- strtoi(Sys.getenv("PORT"))
#pr$run(port=8004, host='0.0.0.0', docs = TRUE)

#* Echo the parameter that was sent in
#* @param msg The message to echo back.
#* @get /echo
function(msg=""){
  list(msg = paste0("The message is: '", msg, "'"))
  print(msg)
  #browser("test")
  retmsg <- System16.R.SystemRun(msg)
  list(msg = paste0("NICER: Run Complete on'",msg, retmsg, "'"))
}

