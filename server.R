#### The file which actually runs is in /app within the container and created on build ###
##########################################################################################

# plumber.R
library(plumber)
pr <- plumb("/home/rstudio/foobar/NICER/plumber.R")
#pr$run("interactive", port=8004, host='0.0.0.0', docs = FALSE)

log_file <- file("/home/rstudio/foobar/NICER/PlumLog.txt")
sink(log_file, type = "output")
pr$run("interactive", port=8004, host='0.0.0.0', docs = FALSE)
sink(type = "message")  # Stop logging console output





