#Ctl shift f10 to reset
#rm(list=ls()) to clear

#install.packages("jsonlite")
#install.packages("segmented")
#install.packages("Lm")
#install.packages("DBI")
##library(segmented)
#library(jsonlite)
#install.packages("xlsx")

# USE THIS TO  UPLOAD NEW REGRESSION BASED NBS TO THE DATABASE

NICER_NBSManager.AddRegressionModel <- function(Absdf, regressionType, LoadingName, regressionModel, dependentVarName, DeviceID) {

# # Test Vals
#   regressionType <- "linear.filter"
#   dependentVarName <- "COD"



dependentVarIndex <- grep(dependentVarName, colnames(Absdf), ignore.case = TRUE)
AbsdfRowIndex <- which(Absdf$nbs_device_id == DeviceID)

############################# Load Dependent Packages

# install.packages("jsonlite")
# install.packages("segmented")
# install.packages("Lm")
# install.packages("DBI")
# library(segmented)
# library(jsonlite)

######################### Make a Regression Model ###############################

# COD  <- c(0,2,5,8,10,15)
# BOD  <- c(0,4,8,10,20,30)
# Temperature <- c(0,1,6,9,12,12)
# Ecoli <- c(0,10,20,30,60,60)
# FlowCapacityRatio <- c(0.8,0.8,0.8,0.8,0.8,1)
#
# TestModeldf<-data.frame(COD, BOD, Temperature, FlowCapacityRatio)

  #regressionModel <- lm(dependentVar ~ BOD+FlowCapacityRatio, data = TestModeldf)

########################### Make a CaseModel Data Frame
#The case Model is used to pass condition parameters per CASE from which to predict)

# COD <- c(0)
# BOD<- c(0)
# Ecoli <- c(0)
# FlowCapacityRatio <- c(0.8)
# Temperature <- c(10)
#
# CaseModeldf <- data.frame(COD, BOD, Ecoli, Temperature, FlowCapacityRatio)


# parcel the model as binary

#https://stackoverflow.com/questions/1395115/storing-r-objects-in-a-relational-database
regressionClass <- 0

if (regressionType == "linear.filter") {
regressionClass <- 1
}
if (regressionType == "glm.filter") {
  regressionClass <- 1
}
if (regressionType == "segmented.filter") {
  regressionClass <- 2
}
if(regressionType == "CWBiModel.filter") {
  regressionClass <- 3
}


if (regressionClass == 1) {
  zz<-textConnection('tempConnection', 'wb')
  saveRDS(iLmDevN, zz, ascii = T)
  serialisedModel <-paste(textConnectionValue(zz), collapse='\n')

  # Test the model can be unparcelled

  #2. recover the object
  recoveredData <- readRDS(textConnection(serialisedModel))

  # List of elements
  JList <- as.list(c(regressionType, serialisedModel))
  #JList <- as.list(c("lm.Filter",3))
  #names(JList) <- c("NBSType","C")
  names(JList) <- c("NBSType","Serialised")   ##### Servialised must be the last column
  testJIO <- toJSON(JList)
  JListOut <- as.list(fromJSON(testJIO))

  #Absdf$Abs1[2] <- JListOut$Serialised
  #TEXT <- Absdf$Abs1[2]

  ########################### write the model to the relevant loading in Absdf
  Absdf[dependentVarIndex][AbsdfRowIndex] <-JListOut$Serialised

  ##################### Check update is correct ###############################


  TEXT <- Absdf[dependentVarIndex][AbsdfRowIndex]
  OutModel <- readRDS(textConnection(TEXT))
}

else if (regressionClass == 2) {
  #store a segmented model
}
else if(regressionClass == 3) {
  #store a bi modal model
}





# zz<-textConnection('tempConnection', 'wb')#######################################
# saveRDS(iLmDevN, zz, ascii = T)
# serialisedModel <-paste(textConnectionValue(zz), collapse='\n')
#
# # Test the model can be unparcelled
#
# #2. recover the object
# recoveredData <- readRDS(textConnection(serialisedModel))
#
# # List of elements
# JList <- as.list(c(regressionType, serialisedModel))
# #JList <- as.list(c("lm.Filter",3))
# #names(JList) <- c("NBSType","C")
# names(JList) <- c("NBSType","Serialised")   ##### Servialised must be the last column
# testJIO <- toJSON(JList)
# JListOut <- as.list(fromJSON(testJIO))
#
# #Absdf$Abs1[2] <- JListOut$Serialised
# #TEXT <- Absdf$Abs1[2]
#
# ########################### write the model to the relevant loading in Absdf
# Absdf[dependentVarIndex][AbsdfRowIndex] <-JListOut$Serialised
#
#
#
#
# ##################### Check update is correct ###############################
#
#
# TEXT <- Absdf[dependentVarIndex][AbsdfRowIndex]
# OutModel <- readRDS(textConnection(TEXT))



############## Update Database??? ##############################################
if (regressionClass > 0) {

### When all updates to the NBS Device Table are complete the following code will
# REPLACE the table in database.

########################### write the model to the relevant loading in Absdf

#rename the old table (for saftey, deletion must be manual via pgAdmin)
# DBI::dbWriteTable(con,'NBSDevices',Absdf, row.names=FALSE)
Base <- "ALTER TABLE nbs_device_tbl RENAME TO "
qTime <- Sys.time()
qTime <- str_replace_all(qTime, "-", "_")
qTime <- str_replace_all(qTime, " ", "_")
qTime <- str_replace_all(qTime, ":", "_")
qName <- "nbs_device_tbl_"


qAll <- paste0(qBase, qName, qTime)
qAllSQL <- sql(qAllSQL)
DBI::dbSendQuery(con, qAllSQL)

#Write the new tabl
DBI::dbWriteTable(con,'nbs_device_tbl',Absdf, row.names=FALSE)

}

return(OutModel)

}



#Write the mnodel to the relevat variable in Abdsf


#################################################################################
####################### START UP ################################################
#################################################################################


#################################################################################
######################### MAIN CLASS ############################################
#################################################################################

setClass("DevSimple", list(name="SimpleSUD1", id="numeric", contact="character"))

#SET UP ########################################################################
#
#
# POUR <- TRUE #True if content of tank to be release, false if not
# IOSwitch <- 0 #0 for inlwo, 1 for outflow
# MixSwitch <- FALSE #True if the influent is to be mixed with any existing water FALSE if to go into new subtank.
# aTankPourRate <- 500  # Sets the rate at which aTank outputs back into the system. #0 switches off code #!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! Hard Coded - To be controlled from setup.
#
# #Indexes
# LoadingsColName <- "NoName"


#TableSetUP

# cnames <- c("Nitrates","Phosphates","Coloids","FlowRate", "Period", "Temperature", "ProcessingTime", "TimeUnit") #NB Period and FlowRate is Number or RAND#
# rnames <- c("Case1","Case2","Case3", "Case4", "Case5") #NB Loadings are Values or RANGE"
# bipcnames <- c("NO4_N03", "NO4_N02","COD_BiP1", "COD_BiP2", "BOD_BiP1", "BOD_BiP2")

#deviceCnames <- c("Abs1","Abs2","Abs3", "Capacity", "Temperature", "ProcessingTime", "TimeUnit") #In DevSimple abstraction capacities are fixed. With error will be a new device#
#deviceRnames <- c("Device1","Device2","Device3", "Device4", "Device5")


#CaseOutputNames <- c("Nitrates","Phosphates","Coloids","TotalVolume", "Period")


#loadings <- array(c(1:9),dim=c(5,8),dimnames= list(rnames,cnames))
#CaseOutPut <- array(c(0),dim=c(5,5),dimnames= list(rnames, CaseOutputNames)) #net loadings after 1 case of X time steps period

#' CaseOutPut <- loaddf
#' for (i in 1:(ncol(CaseOutPut))) {
#'   for (r in 1:(nrow(CaseOutPut))) {
#'     CaseOutPut[i,r] <- "NA"
#'   }
#' }
#'
#'
#'
#'
#'
#' #BiPRatioTable <- array(c(1:9),dim=c(5,4),dimnames= list(rnames, bipcnames)) #BiProductRatioTable
#' #dfSystanksOld <- dfSysTanks
#'
#' dfSysTanks <- as.data.frame(CaseOutPut)  #a dataframe array of tanks which can take the output from Cases
#'
#' #Add ID columns and set all to Null
#'
#' #'Get a list which is same length as roas in Case TAble
#'
#' empty_vec <- rep(NA, nrow(CaseOutPut))
#'
#' #TankCol <- c("test", "test", "test","test", "test")
#' TankCol <- empty_vec
#' dfSysTanks['TankCol'] <- TankCol
#' #subTankCol <- c("test", "test", "test", "test")
#' subTankCol <- empty_vec
#' dfSysTanks['subTankCol'] <- TankCol
#' dfSysTanks <- dfSysTanks[NULL,]

#Abstractions <- array(c(1:9),dim=c(5,7),dimnames= list(deviceRnames, deviceCnames))


##################################################################################
##################  OLD TEST DATA ##############################################


# loadings[1,1] <- 15 #mg per liter nitrate#
# loadings [1,2] <- 10 #mg per liter phosphate#
# loadings [1,3] <- 50 #viral particles per liter#
# loadings [1,4] <- 1000 #liters per time step#
# loadings [1,5] <- 1 #time steps#q
# loadings [1,6] <- 1 #time steps#q
# loadings [1,7] <- 2 #time period
#
#
# loadings[2,1] <- 25 #mg per liter nitrate#
# loadings [2,2] <- 200 #mg per liter phosphate#
# loadings [2,3] <- 2000 #viral particles per liter#
# loadings [2,4] <- 2000 #liters per time step#
# loadings [2,5] <- 2 #time steps#
# loadings [2,6] <- 2 #time steps#q
# loadings [2,7] <- 2 #time period
#
# loadings[3,1] <- 300 #mg per liter nitrate#
# loadings [3,2] <- 30 #mg per liter phosphate#
# loadings [3,3] <- 30000 #viral particles per liter#
# loadings [3,4] <- 3000 #liters per time step#
# loadings [3,5] <- 3 #time steps#
# loadings [3,6] <- 3 #time steps#q
# loadings [3,7] <- 2 #time period
# loadings [3,7] <- 2 #time period
#
# loadings[4,1] <- 400 #mg per liter nitrate#
# loadings [4,2] <- 40 #mg per liter phosphate#
# loadings [4,3] <- 40000 #viral particles per liter#
# loadings [4,4] <- 4000 #liters per time step#
# loadings [4,5] <- 4 #time steps#
# loadings [4,6] <- 3 #time steps#q
# loadings [4,7] <- 2 #time period
#
# loadings[5,1] <- 500 #mg per liter nitrate#
# loadings [5,2] <- 50 #mg per liter phosphate#
# loadings [5,3] <- 50000 #viral particles per liter#
# loadings [5,4] <- 4000 #liters per time step#
# loadings [5,5] <- 5 #time steps#
# loadings [5,6] <- 5 #time steps#q
# loadings [5,7] <- 2 #time period
#
# loaddf <- as.data.frame(loadings)
# loaddf$TimeUnit <- c("Hour", "Hour", "Hour", "Hour", "Hour")
# loaddf$NBSDeviceID <- c("Device1", "Device2", "Device3", "Device4", "Device5")
# loaddf$pulsePattern <- c("NA","NA","NA", "NA", "10:20:10:20:10:30")  #% period time wet vs recover alternating pattern
#
#
# #For each loading the device needs an abstraction %.
#
# Abstractions[1,1] <- 10 #% nitrate  #
# Abstractions [1,2] <- 10 #% phosphate#
# Abstractions [1,3] <- 10 #%  particles #
# Abstractions [1,4] <- 1000 #%  liters per time step #
# Abstractions [1,6] <- 2 #%  ProcessingTime #
#
# Abstractions[2,1] <- 20 #% nitrate  #
# Abstractions [2,2] <- 20 #% phosphate#
# Abstractions [2,3] <- 20 #%  particles #
# Abstractions [2,4] <- 2000 #%  liters per time step #
# Abstractions [2,6] <- 2 #%  ProcessingTime #
#
# Abstractions[3,1] <- 30 #% nitrate  #
# Abstractions [3,2] <- 30 #% phosphate#
# Abstractions [3,3] <- 30 #%  particles #
# Abstractions [3,4] <- 3000 #%  liters per time step #
# Abstractions [3,6] <- 2 #%  ProcessingTime #
#
# Abstractions[4,1] <- 40 #% nitrate  #
# Abstractions [4,2] <- 40 #% phosphate#
# Abstractions [4,3] <- 40 #%  particles #
# Abstractions [4,4] <- 4000 #%  liters per time step #
# Abstractions [4,6] <- 2 #%  ProcessingTime #
#
# Abstractions[5,1] <- 50 #% nitrate  #
# Abstractions [5,2] <- 50 #% phosphate#
# Abstractions [5,3] <- 50 #%  particles #
# Abstractions [5,4] <- 5000 #%  liters per time step #
# Abstractions [5,6] <- 2 #%  ProcessingTime #
#
# Absdf <- as.data.frame(Abstractions)
# Absdf$TimeUnit <- c("Hour", "Hour", "Hour", "Hour", "Hour")
# Absdf$DeviceType <- c("simple.Filter", "lm.Filter", "glm.Filter", "Segmented.Filter", "CWBiModel.Filter")



#Absdf <- transform(Absdf, Abs1 = as.character(Abs1))
#Absdf <- transform(Absdf, Abs2 = as.character(Abs2))
#Absdf <- transform(Absdf, Abs3 = as.character(Abs3))


# TEST DATA iLinear . Save Model to DF and retrieve $$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$ #####################################################
################################################################################

################################################################################
########################  UNIT TESTS ###########################################
################################################################################
#########  TEST DATA LINIEAR ######################################################################

# COD  <- c(0,2,5,8,10,15)
# BOD  <- c(0,4,8,10,20,30)
# Temperature <- c(0,1,6,9,12,12)
# Ecoli <- c(0,10,20,30,60,60)
# FlowCapacityRatio <- c(0.8,0.8,0.8,0.8,0.8,1)
#
# TestModeldf<-data.frame(COD, BOD, Temperature, FlowCapacityRatio)
#
# iLmDevN <- lm(COD ~ BOD+FlowCapacityRatio, data = TestModeldf)


# COD <- c(0)
# BOD<- c(0)
# Ecoli <- c(0)
# FlowCapacityRatio <- c(0.8)
# Temperature <- c(10)
#
# CaseModeldf <- data.frame(COD, BOD, Ecoli, Temperature, FlowCapacityRatio)

#parcel the model as binary

#https://stackoverflow.com/questions/1395115/storing-r-objects-in-a-relational-database

zz<-textConnection('tempConnection', 'wb')
saveRDS(iLmDevN, zz, ascii = T)
serialisedModel <-paste(textConnectionValue(zz), collapse='\n')

#2. recover the object
recoveredData <- readRDS(textConnection(serialisedModel))

# List of elements
JList <- as.list(c("lm.Filter", serialisedModel))
#JList <- as.list(c("lm.Filter",3))
#names(JList) <- c("NBSType","C")
names(JList) <- c("NBSType","Serialised")   ##### Servialised must be the last column
testJIO <- toJSON(JList)
JListOut <- as.list(fromJSON(testJIO))

#Absdf$Abs1[2] <- JListOut$Serialised
#TEXT <- Absdf$Abs1[2]

Absdf$COD[14] <-JListOut$Serialised
TEXT <- Absdf$COD[14]
OutModel <- readRDS(textConnection(TEXT))
#
# # TEST DATA iLinear END $$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$
# # TEST DATA iGlm ######################################################################################################################
#
#
# COD  <- c(0,1,2, 50, 90,100)
# BOD  <- c(0,4,8,80,90,100)
# Temperature <- c(0,1,6,9,12,12)
# Ecoli <- c(0,10,20,30,60,60)
#
# FlowCapacityRatio <- c(0.8,0.8,0.8,0.8,0.8,1)
#
#
#
# TestModeldf<-data.frame(COD, BOD, Ecoli, Temperature, FlowCapacityRatio)
#
# #Use normal as predictor is as %..   #
# iGlmDevCol <- glm(COD ~ Temperature+FlowCapacityRatio, family = gaussian(link = "identity"), data = TestModeldf)
#
#
# COD <- c(0)
# BOD <- c(0)
# Ecoli <- c(0)
# FlowCapacityRatio <- c(0.8)
# Temperature <- c(10)
#
#
# CaseModeldf <- data.frame(COD, BOD, Ecoli, Temperature, FlowCapacityRatio)
#
# #parcel the model as binary
#
# #https://stackoverflow.com/questions/1395115/storing-r-objects-in-a-relational-database
#
# glmz <-textConnection('tempConnectionGlm', 'wb')
# saveRDS(iGlmDevCol, glmz, ascii = T)
# serialisedModelGlm <-paste(textConnectionValue(glmz), collapse='\n')
#
# #2. recover the object
# #recoveredData <- readRDS(textConnection(serialisedModel))
#
# # List of elements
# JList <- as.list(c("glm.Filter", serialisedModelGlm))
# #JList <- as.list(c("lm.Filter",3))
# #names(JList) <- c("NBSType","C")
# names(JList) <- c("NBSType","Serialised")   ##### Servialised must be the last column
# testJIO <- toJSON(JList)
# JListOut <- as.list(fromJSON(testJIO))
#
# Absdf$cod[15] <- JListOut$Serialised
# TEXTGlm <- Absdf$cod[15]
# OutModelGlm <- readRDS(textConnection(TEXTGlm))
#
#
# # Test Data iGlm End ############################################################################################
#
#
# # TEST DATA for iSegmented ######################################################################################################
#
# #Generate a ramdom segmented dist
# set.seed(12)
# xx <- 1:100
# zz <- runif(100)
# yy <- 2 + 1.5*pmax(xx - 35, 0) - 1.5*pmax(xx - 70, 0) + 15*pmax(zz - .5, 0) +
#   rnorm(100,0,2)
# dati <- data.frame(x = xx, y = yy, z = zz)
#
#
# COD <- yy
#
# #PercentExtN  <- c(1,3,4,5,7, 8,  9, 7, 8,6,5,4,3,2,21,2, 3, 4, 5, 6,8,15,20,25,30,25,20,15,10,5,1)
#
#
# COD  <-     sample(0:30, size = 100, replace = TRUE)
# Temperature <-     sample(0:30, size = 100, replace = TRUE)
# Ecoli <-     sample(0:30, size = 100, replace = TRUE)
# FlowCapacityRatio <-  sample(0:30, size = 100, replace = TRUE)
# XPL <- 1:100
#
# TestModeldf<-data.frame(COD, Temperature, Ecoli, FlowCapacityRatio, XPL)
# iLmDevN <- lm(COD ~ Temperature+Ecoli+FlowCapacityRatio+XPL, data = TestModeldf)
#
# #Use normal as predictor is as %..   #
# iSegDev <-segmented(iLmDevN, seg.Z=~XPL, psi = list(XPL = c(30,60)))
# dat2 = data.frame(XPL = TestModeldf$XPL, Extracted = broken.line(iSegDev)$fit)
# library(ggplot2)
# ggplot(dat2, aes(x = XPL , y = Extracted)) +
#   geom_point() +
#   geom_line(data = dat2, color = 'blue')
#
#
# COD <- c(0)
# BOD <- c(0)
# Ecoli <- c(0)
# FlowCapacityRatio <- c(0.8)
# Temperature <- c(10)
# XPL <- c(70)
# segConstantPercent <- TRUE   #HARD CODED ??????????????????????????????????????????
#
# CaseModeldf <- data.frame(COD, Temperature, Ecoli, FlowCapacityRatio, XPL)
#
# #parcel the model as binary
#
# #https://stackoverflow.com/questions/1395115/storing-r-objects-in-a-relational-database
#
# Segz <-textConnection('tempConnectionSegLm', 'wb')
# saveRDS(iSegDev, Segz, ascii = T)
# serialisedModelSegmented <-paste(textConnectionValue(Segz), collapse='\n')
#
# #2. recover the object
# #recoveredData <- readRDS(textConnection(serialisedModel))
#
# # List of elements
# JList <- as.list(c("Seglm.Filter", serialisedModelSegmented))
# #JList <- as.list(c("lm.Filter",3))
# #names(JList) <- c("NBSType","C")
# names(JList) <- c("NBSType","Serialised")   ##### Servialised must be the last column
# testJIO <- toJSON(JList)
# JListOut <- as.list(fromJSON(testJIO))
#
# Absdf$cod[16] <- JListOut$Serialised
# TEXTSeg <- Absdf$cod[16]
# OutModel <- readRDS(textConnection(TEXTSeg))
#
#
#
# # Test Data iSegmented End ############################################################################################
#
# # Test Data CW  ##############################################################
#
# #Make Fliter model ###########################################################
#
# set.seed(12)
# xx <- 1:100
# zz <- runif(100)
# yy <- 2 + 1.5*pmax(xx - 35, 0) - 1.5*pmax(xx - 70, 0) + 15*pmax(zz - .5, 0) +
#   rnorm(100,0,2)
# dati <- data.frame(x = xx, y = yy, z = zz)
#
#
# COD <- yy
#
# #PercentExtN  <- c(1,3,4,5,7, 8,  9, 7, 8,6,5,4,3,2,21,2, 3, 4, 5, 6,8,15,20,25,30,25,20,15,10,5,1)
#
#
# COD  <-     sample(0:30, size = 100, replace = TRUE)
# Temperature <-     sample(0:30, size = 100, replace = TRUE)
# Ecoli <-     sample(0:30, size = 100, replace = TRUE)
# FlowCapacityRatio <-  sample(0:30, size = 100, replace = TRUE)
# Additive <- sample(1:10, size = 100, replace = TRUE)
# XPL <- 1:100
#
# TestModeldf<-data.frame(COD, Temperature, Ecoli, FlowCapacityRatio, Additive, XPL)
# iLmDevN <- lm(COD~ Temperature+Ecoli+FlowCapacityRatio+XPL, data = TestModeldf)
#
# #Use normal as predictor is as %..   #
# iSegDev <-segmented(iLmDevN, seg.Z=~XPL, psi = list(XPL = c(30,60)))
# dat2 = data.frame(XPL = TestModeldf$XPL, Extracted = broken.line(iSegDev)$fit)
# library(ggplot2)
# ggplot(dat2, aes(x = XPL, y = Extracted)) +
#   geom_point() +
#   geom_line(data = dat2, color = 'blue')
#
#
# COD <- c(0)
# BOD <- c(0)
# Ecoli <- c(0)
# FlowCapacityRatio <- c(0.8)
# Temperature <- c(10)
# Additive <- sample(1:10, size = 100, replace = TRUE)
# XPL <- c(70)
# segConstantPercent <- TRUE   #HARD CODED ??????????????????????????????????????????
#
# CaseModeldf <- data.frame(COD, Temperature, Ecoli, FlowCapacityRatio, Additive, XPL)
#
# #parcel the model as binary
#
# #https://stackoverflow.com/questions/1395115/storing-r-objects-in-a-relational-database
#
# #close(SegOutModeltc)
# serialisedModelSegm <-
#   SegOutModeltc <-textConnection('tempConnectionSegCW', 'wb')
# saveRDS(iSegDev, SegOutModeltc, ascii = T)
# serialisedModelSegmented <-paste(textConnectionValue(SegOutModeltc), collapse='\n')
#
# OutModel <- readRDS(textConnection(serialisedModelSegmented))
# #lose(SegOutModeltc)
#
# #2. recover the object
# #recoveredData <- readRDS(textConnection(serialisedModel))
#
# # List of elements
# JList <- as.list(c("CWBinaryModel.Filter", serialisedModelSegmented))
# #JList <- as.list(c("lm.Filter",3))
# #names(JList) <- c("NBSType","C")
# names(JList) <- c("NBSType","Serialised")   ##### Servialised must be the last column
# testJIO <- toJSON(JList)
# JListOut <- as.list(fromJSON(testJIO))
#
# Absdf$COD[17] <- JListOut$Serialised
# TEXTSegCWFilter <- Absdf$COD[17]
# OutModel <- readRDS(textConnection(TEXTSegCWFilter))
# close(SegOutModeltc)
#
#
#
#
# #Make Recovery Model################################################################
#
# set.seed(3)
# xx <- 1:100
# zz <- runif(100)
# yy <- 1 + 0.1*pmax(xx - 2, 0) - 0.1*pmax(xx - 1, 0) + 1*pmax(zz - 0.1, 0)
# dati <- data.frame(x = xx, y = yy, z = zz)
#
#
# COD <- yy
#
# #PercentExtN  <- c(1,3,4,5,7, 8,  9, 7, 8,6,5,4,3,2,21,2, 3, 4, 5, 6,8,15,20,25,30,25,20,15,10,5,1)
#
#
# COD  <-     sample(0:30, size = 100, replace = TRUE)
# Temperature <-     sample(0:30, size = 100, replace = TRUE)
# Ecoli <-     sample(0:30, size = 100, replace = TRUE)
# FlowCapacityRatio <-  sample(0:30, size = 100, replace = TRUE)
# Additive <- sample(1:10, size = 100, replace = TRUE)
# XPL <- 1:100
# p <- 1:100
#
# TestModeldf<-data.frame(COD, Temperature, Ecoli, FlowCapacityRatio, Additive, XPL, p)
# iLmDevN <- lm(p ~ Temperature+Ecoli+FlowCapacityRatio+Additive+COD+XPL, data = TestModeldf)
#
# #Use normal as predictor is as %..   #
# iSegDev <-segmented(iLmDevN, seg.Z=~p, psi = list(p = c(20)))
# dat2 = data.frame(p = TestModeldf$p, XPLRecovered = broken.line(iSegDev)$fit)
# library(ggplot2)
# ggplot(dat2, aes(x = p, y = XPLRecovered)) +
#   geom_point() +
#   geom_line(data = dat2, color = 'red')
#
#
# COD <- c(0)
# BOD <- c(0)
# Ecoli <- c(0)
# FlowCapacityRatio <- c(0.8)
# Temperature <- c(10)
# XPL <- c(70)
# segConstantPercent <- TRUE   #HARD CODED ??????????????????????????????????????????
#
# CaseModeldf <- data.frame(COD, Temperature, Ecoli, FlowCapacityRatio, Additive, XPL,p )
#
# #parcel the model as binary
#
# #https://stackoverflow.com/questions/1395115/storing-r-objects-in-a-relational-database
#
# ICRecz <-textConnection('tempConnectionSegCWRecover', 'wb')
# saveRDS(iSegDev, ICRecz, ascii = T)
# RecserialisedModelSegmented <-paste(textConnectionValue(ICRecz), collapse='\n')
#
# #2. recover the object
# #recoveredData <- readRDS(textConnection(serialisedModel))
#
# # List of elements
# RecJList <- as.list(c("Seglm.Filter", RecserialisedModelSegmented))
# #JList <- as.list(c("lm.Filter",3))
# #names(JList) <- c("NBSType","C")
# names(RecJList) <- c("NBSType","Serialised")   ##### Servialised must be the last column
# RectestJIO <- toJSON(RecJList)
# RecJListOut <- as.list(fromJSON(RectestJIO))
#
# Absdf$COD[17] <- RecJListOut$Serialised
# RecTEXTSeg <- Absdf$COD[17]
# TempRecModel <- readRDS(textConnection(RecTEXTSeg))
#
#
# #Format for the BimodalModelString
# # Cleaning : CleaningModelTEXT : Recover : RecoveryModelTEXT
# Absdf$COD[17] <- 0
#
# ### BimodalModelString <- paste("Clean", serialisedModelSegmented, "Recover", RecJListOut$Serialised, sep = ":") #
# BiModalString <- paste("Clean", JListOut$Serialised, "Recover", RecJListOut$Serialised, sep = ":") #
# Absdf$COD[17] <- BiModalString
#
# close(ICRecz)
#
#
#
# # Test Data CW End ############################################################################################

#NICER_NBSManager.AddBiModalModel <- function(CaseEnum, TimeStart, TimeStep, dfSysTanks, CaseOutPut, loadsf, Absdf)
