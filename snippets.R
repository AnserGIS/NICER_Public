#https://stackoverflow.com/questions/6034655/convert-string-to-a-variable-name/56929853#56929853
# test <- function() {
#   do.call("<<-",list("vartest","xxx"))
# }
# test()
# vartest
#
# [1] "xxx"
#
# iCreateTankLoadingArray <- function (tankName, loadNames) {
#
#   #Adds a blank loadingArray to the tank
#   cnames <- loadNames #NB Period and FlowRate is Number or RAND#
#   rnames <- toString(c(1:Systemdf$Period[CaseEnum])+1)
#   rnames <- str(rnames)
#   tankLoadArray
#   cnames <- append(cnames, "TotalVolume")
#   cnames <- append(cnames, "TimePeriod")
#   tankLoadArray <- array(c(length(rnames):length(cnames)), dim=c(length(rnames), length(cnames)))
#   colnames(tankLoadArray) <- cnames
#
#   #Name the new loading matrix
#   return(tankLoadArray)
# }
#
