#Environment

# install.packages("gitcreds")
library(gitcreds)
gitcreds_set()

install.packages("usethis")
library(usethis)
use_github()

#First Class#

#Ctl shift f10 to reset
#rm(list=ls()) to clear

#install.packages("jsonlite")
#install.packages("segmented")
#install.packages("Lm")
#install.packages("DBI")
##library(segmented)
#library(jsonlite)
#install.packages("xlsx")


#################################################################################
####################### START UP ################################################
#################################################################################

newstart <- 0
if (newstart == 1) { 
  con <- DBI::dbConnect(drv = RPostgres::Postgres(),dbname = "NICER",  host = "db", user = "sang", password = "pass", port = 5432)
  
  #Get Excel
  #read_xlsx(“Excel File Path”, sheetName = “sheet name”, …)
  library(readxl)
  #NBSDevExcelDevices <- read_xlsx("~/foobar/NICERExcel.xlsx", "nbs_devices_tbl")
  #NBSDevExcelloadings <- read_xlsx("~/foobar/NICERExcel.xlsx", "loadings_tbl")
  #NBSDevdf <- as.data.frame(NBSDevExcelDevices)
  #BiPExcel <- read_xlsx("~/foobar/NICERExcel.xlsx", "BiPRatioTable_tbl")
  #BiPRatioTable <- as.data.frame(BiPExcel)
  #DBI::dbWriteTable(con,'BiPRatioTable_tbl',BiPRatioTable, row.names=FALSE)
  
  #install.packages("RPostgres")
  
  #Write Table to database
  #NBSDevice
  #DBI::dbWriteTable(con,'NBSDevicesTableNew',NBSDevicesTable, row.names=FALSE)
  #DBI::dbWriteTable(con,'loadingsNew_tbl',NBSDevExcelloadings, row.names=FALSE)
  #BiPdf <- BiPRatioTable
  #BiPdf <- as.dataframe(BiPRatioTable)
  #DBI::dbWriteTable(con,'BiPRatioTable_tbl',BiPdf, row.names=TRUE)
  #DBI::dbWriteTable(con,'NBSDevices',Absdf, row.names=FALSE)
  #CaseTable
  #DBI::dbWriteTable(con,'casetable',loaddf, row.names=TRUE)
  #SystemTable
  
  
  NBSDevExcelDevices <- DBI::dbReadTable(con,'NBSDevicesTable',NBSDevExcelDevice, row.names=FALSE)
  #NBSDevicesTable
        
  loadingsPG <- DBI::dbReadTable(con,'loadings_tbl', loadings_tbl, row.names=FALSE)
  library(tidyverse)
  loaddf <- loadingsPG %>% remove_rownames %>% column_to_rownames(var="...1")
  #Absdf <- as.data.frame(NBSDevExcelDevices) #Absdf stanbds for Abstraction Data Frame, to provide a working table (it may eventually be a subset of NBSDevices)
  AbdsfPG <- DBI::dbReadTable(con,'NBSDevicesTable', NBSDevicesTable, row.names=FALSE)
  Absdf <- AbdsfPG %>% remove_rownames %>% column_to_rownames(var="nbs_device_name")
  
  BiPRatioTable <- DBI::dbReadTable(con,'BiPRatioTable_tbl', loadings_tbl, row.names=TRUE)
  BiPRatioTable <- as.data.frame(BiPRatioTable)
}

#################################################################################
######################### MAIN CLASS ############################################
#################################################################################

setClass("DevSimple", list(name="SimpleSUD1", id="numeric", contact="character"))

#SET UP ########################################################################

#Switches
recirculate <- TRUE
FirstPass <- 0
BiPRatSwitch <- FALSE
NBSDevType <- "NOT PICKED UP"

#Switch to control how effluent is stored/mixed between periods and cases
CaseIndependence <- TRUE
DeviceIndependence <- TRUE
subTankPerPeriod <- TRUE

POUR <- TRUE #True if content of tank to be release, false if not
IOSwitch <- 0 #0 for inlwo, 1 for outflow
MixSwitch <- FALSE #True if the influent is to be mixed with any existing water FALSE if to go into new subtank.
aTankPourRate <- 500  # Sets the rate at which aTank outputs back into the system. #0 switches off code #!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! Hard Coded - To be controlled from setup.

#Indexes
LoadingsColName <- "NoName"


#TableSetUP

# cnames <- c("Nitrates","Phosphates","Coloids","FlowRate", "Period", "Temperature", "ProcessingTime", "TimeUnit") #NB Period and FlowRate is Number or RAND#
# rnames <- c("Case1","Case2","Case3", "Case4", "Case5") #NB Loadings are Values or RANGE"
# bipcnames <- c("NO4_N03", "NO4_N02","COD_BiP1", "COD_BiP2", "BOD_BiP1", "BOD_BiP2")

#deviceCnames <- c("Abs1","Abs2","Abs3", "Capacity", "Temperature", "ProcessingTime", "TimeUnit") #In DevSimple abstraction capacities are fixed. With error will be a new device# 
#deviceRnames <- c("Device1","Device2","Device3", "Device4", "Device5")


#CaseOutputNames <- c("Nitrates","Phosphates","Coloids","TotalVolume", "Period")


#loadings <- array(c(1:9),dim=c(5,8),dimnames= list(rnames,cnames))
#CaseOutPut <- array(c(0),dim=c(5,5),dimnames= list(rnames, CaseOutputNames)) #net loadings after 1 case of X time steps period

CaseOutPut <- loaddf
for (i in 1:(ncol(CaseOutPut))) {
  for (r in 1:(nrow(CaseOutPut))) {
    CaseOutPut[i,r] <- "NA"    
  }
}





#BiPRatioTable <- array(c(1:9),dim=c(5,4),dimnames= list(rnames, bipcnames)) #BiProductRatioTable
#dfSystanksOld <- dfSysTanks

dfSysTanks <- as.data.frame(CaseOutPut)  #a dataframe array of tanks which can take the output from Cases

#Add ID columns and set all to Null

#'Get a list which is same length as roas in Case TAble

empty_vec <- rep(NA, nrow(CaseOutPut)) 

#TankCol <- c("test", "test", "test","test", "test") 
TankCol <- empty_vec
dfSysTanks['TankCol'] <- TankCol
#subTankCol <- c("test", "test", "test", "test")
subTankCol <- empty_vec
dfSysTanks['subTankCol'] <- TankCol
dfSysTanks <- dfSysTanks[NULL,]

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
# #########  TEST DATA LINIEAR ######################################################################
# 
# COD  <- c(0,2,5,8,10,15)
# BOD  <- c(0,4,8,10,20,30)
# Temperature <- c(0,1,6,9,12,12)
# Ecoli <- c(0,10,20,30,60,60)
# FlowCapacityRatio <- c(0.8,0.8,0.8,0.8,0.8,1)
# 
# TestModeldf<-data.frame(COD, BOD, Temperature, FlowCapacityRatio) 
# 
# iLmDevN <- lm(COD ~ BOD+FlowCapacityRatio, data = TestModeldf)
# 
# 
# COD <- c(0)
# BOD<- c(0)
# Ecoli <- c(0)
# FlowCapacityRatio <- c(0.8)
# Temperature <- c(10)
# 
# CaseModeldf <- data.frame(COD, BOD, Ecoli, Temperature, FlowCapacityRatio)
# 
# #parcel the model as binary
# 
# #https://stackoverflow.com/questions/1395115/storing-r-objects-in-a-relational-database 
# 
# zz<-textConnection('tempConnection', 'wb')
# saveRDS(iLmDevN, zz, ascii = T)
# serialisedModel <-paste(textConnectionValue(zz), collapse='\n')
# 
# #2. recover the object
# recoveredData <- readRDS(textConnection(serialisedModel))
# 
# # List of elements
# JList <- as.list(c("lm.Filter", serialisedModel))
# #JList <- as.list(c("lm.Filter",3))
# #names(JList) <- c("NBSType","C")
# names(JList) <- c("NBSType","Serialised")   ##### Servialised must be the last column
# testJIO <- toJSON(JList)
# JListOut <- as.list(fromJSON(testJIO))
# 
# #Absdf$Abs1[2] <- JListOut$Serialised
# #TEXT <- Absdf$Abs1[2]
# 
# Absdf$COD[14] <-JListOut$Serialised
# TEXT <- Absdf$COD[14]
# OutModel <- readRDS(textConnection(TEXT))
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
# Absdf$COD[15] <- JListOut$Serialised
# TEXTGlm <- Absdf$COD[15]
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
# Absdf$COD[16] <- JListOut$Serialised
# TEXTSeg <- Absdf$COD[16]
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








####################################################################################
############################### BI PRODUCTS ########################################
####################################################################################
# Set up Bi Product Table #########################################################


DevName = "Constant1"

# BiPRatioTable[1,1] <- 0.1 #Convertion Ratio (divide the removed pollutant by this value to get the weight in the new compound)
# BiPRatioTable [1,2] <-0.11 
# BiPRatioTable[1,3] <- 0.20 
# BiPRatioTable[1,4] <- 0.22
# 
# 
# BiPRatioTable[2,1] <- 0.11 
# BiPRatioTable [2,2] <- 0.13 
# BiPRatioTable[2,3] <- 0.22 
# BiPRatioTable[2,4] <- 0.23 
# 
# BiPRatioTable[3,1] <- 0.33
# BiPRatioTable [3,2] <- 0.34 
# BiPRatioTable[3,3] <- 0.43 
# BiPRatioTable[3,4] <- 0.42 

#BiProductTable

BiPTable <- NULL
if(is.null(BiPRatioTable)){} else {
  BiPRatSwitch <- TRUE
  BiPTable <- BiPRatioTable #Copy the BiPRatioTable Structure and Set all to Null
  #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%% ERROR 1 BiP is not all NA
  #BiPTable <- NA
  
  BiPTable[BiPTable > -1] <- 0
  
  #Create an Overflow table
  
  
  tankName <- "overflowTank"
  subTank <- 1
  overFlowTank = subset(dfSysTanks, TankCol == tankName & subTankCol == subTank)
  overFlowTank[nrow(overFlowTank)+1,] <- NA
  
  overFlowTank[1,6] <- "Overflow" 
  overFlowTank[1,7] <- 1
  
  tankName <- NULL
  subtank <- NULL
}




#Define afew hard coded variables for now.

FlowRateIn <- 1000
FlowCapacity <- 1000

tankName <- NULL
aTank <- NULL
#NBSDeviceID <- "Device5" #The ID of the device to find it in the Abstractions table.





#######################################################################################################################################
############################################# NBSDEVICES ##############################################################################
#######################################################################################################################################


## FOR NOW EACH DEVICE TYPE WILL BE SELF CONTAINED WITH ITS OWN HANDLING OF CASE DATA ETC. EVENTUALLY CASE DATA WILL BE HANDLED BY THE NBSSYSTEM
## WITH DEVICE SELECTED PER CASE.




Filt.Simple <- function(DevName, Loadings, FlowRateIn, FlowCapacity, Abstractions, tankName) {
  
  #Parameters
  
  loadTracker <- loaddf
  FlowIn <- FlowRateIn
  FlowOut <- FlowCapacity
  TimeStep <- 0
  Saturation <- 0
  Saturation <- 0
  TimeStepMax <- 3
  Remainder <- -1
  Overflow <- -1
  returnflow <- FALSE
  Mixer <- 0
  
  
  
  
  #{RunDevice#
  FlowIn <- FlowRateIn
  
  CaseEnumMax <- nrow(loadTracker)
  CaseEnum <- 1
  
  
  
  
  
  XPL <- 0  #XPL is whatever the bas x axis is on a semented model, which has the break points. In this code it is assumed to be ProcessedLiters
  XPLStart <- 0
  XPLEnd <- 0
  
  
  ####################################################################################
  #################### CASELOOP ######################################################
  ####################################################################################
  
  
  while (CaseEnum <= CaseEnumMax){  
    
    CaseEnum <- 5 ############################# Hard Coded Case Enum to select case for testing #
    
    #browser(text = "CaseLoop")
    #Add a new overflow tank overflow cannot pass between cases via the NBS device it is overflowing from, so if not handled by the NBSSystem it is discharged.
    #browser(text = "CaseLoop")
    #overFlowTank[nrow(overFlowTank)+1,] <- 0
    #overFlowRowName <- paste(c("Case",CaseEnum),collapse="")
    #row.names(overFlowTank)[CaseEnum] <- overFlowRowName
    
    #££££££££££££££££££££££££££££££££  temporary to avoid CaseEnum exceeding overflow tank length """""""""""""
    overFlowTank[nrow(overFlowTank)+1,] <- 0
    overFlowRowName <- paste(c("Case",2),collapse="")
    row.names(overFlowTank)[2] <- overFlowRowName
    ###############################################################################
    
    
    
    
    if(CaseIndependence == TRUE){#resets tank name so new tank will be created
      #browser(text = "tankName")
      tankName <- NULL} else {
        #eventually tankName should be supplied by NBS System but for now take previous Case's aTank
        
        
      } 
    
    if (DeviceIndependence == TRUE){XLPStart <- 0} else {XLPStart <- XLPEnd}  #HARD CODED, NEED TO SET FROM LOADINGS??????????
    
    
    #Find ther NBS absraction infor for the NBSDevice for this CASE
    loadNBSDevIndex <- grep("NBSDeviceID", colnames(loaddf))
    NBSDeviceID <- loaddf[CaseEnum,loadNBSDevIndex]
    NBSDeviceIndex <- grep(NBSDeviceID, rownames(Absdf))
    
    
    #Get the flow capacity for the NBSDe
    NBSDeviceCapacityIndex <- grep("CAPACITY", colnames(Absdf))
    FlowCapacity <- as.numeric(Absdf[NBSDeviceIndex, NBSDeviceCapacityIndex])
    
    #Get the NBSDeviceType
    NBSDeviceTypeIndex <- grep("DeviceType", colnames(Absdf))
    NBSDevType <- Absdf[NBSDeviceIndex, NBSDeviceTypeIndex]
    #??????????????????????????????????????????????   Need Txt Based Device Name  to Match grep for NBSDeviceIndex ????????????????????
    
    #ADD AND MIX INFLUENT FROM aTanks Here ..
    if(IOSwitch == 0){
      
      
      #Vol 1 from Loadings
      
      
      aTankVol <- 0
      
      #Vol 2 from aTank (tank to come from 1st prior subtank)
      
      #Find the relevant tank by name and subTank (Default is the last tank created, or can be specified during setup)
      
      dfSysTanksIndex <- nrow(dfSysTanks)
      lastTankColIndex <- grep("^TankCol$", colnames(dfSysTanks))
      lastTankSubIndex <- grep("^subTankCol$", colnames(dfSysTanks))
      
      lastTankName <- dfSysTanks[dfSysTanksIndex, lastTankColIndex]
      lastTankSub  <- dfSysTanks[dfSysTanksIndex, lastTankSubIndex]
      lastTank = subset(dfSysTanks, TankCol == lastTankName & subTankCol  == lastTankSub)
      lastTankRowIndex <- which(dfSysTanks$TankCol == lastTankName & dfSysTanks$subTankCol == lastTankSub)
      
      aTankVolIndex <- grep("^TotalVolume$", colnames(lastTank))
      aTankVol <- lastTank[1, aTankVolIndex]
      
      
      #Pour Rate from Tank Per Timestep
      
      
      #Check available volume in lastTank
      AddFromaTank <- 0
      FlowRateIndex <- grep("^FlowRate$", colnames(loadTracker)) 
      if (CaseIndependence == FALSE){
        if (aTankPourRate < (aTankVol / loadTracker[CaseEnum, FlowRateIndex])){#Check if enough water in tank
          AddFromaTank <- aTankPourRate
          dfSysTanks[lastTankRowIndex, aTankVolIndex] <- (aTankVol - (aTankPourRate * loadTracker[CaseEnum, FlowRateIndex])) #remove the poured water from the tank
          
          
        } else {
          AddFromaTank <- (aTankVol / loadTracker[CaseEnum, FlowRateIndex] )
          dfSysTanks[lastTankRowIndex, aTankVolIndex] <- 0
        } 
        
      }
      
      
      
      # <- grep("FlowRate", colnames(loaddf))
      
      
      # Loop over the loadings in loadtracker and mix with the tank water
      LoadEnumMax <- ncol(loadTracker)
      LoadEnum <- 1
      while (LoadEnum <= (FlowRateIndex -1)) {
        
        Load1 <- (loadTracker [CaseEnum, LoadEnum])
        Vol1 <- loadTracker[CaseEnum, FlowRateIndex]
        
        Load2 <- lastTank[1, LoadEnum]
        Vol2 <- AddFromaTank
        
        mixedLoadList <- iMix(Vol1, Load1, Vol2, Load2)
        mixedLoading <- mixedLoadList[[1]]
        mixedVol <- mixedLoadList[[2]]
        loadTracker[CaseEnum, LoadEnum] <- mixedLoading
        loadTracker[CaseEnum, FlowRateIndex] <- mixedVol
        LoadEnum <- LoadEnum + 1
      }
      
    }
    
    #The load tracker is now updated with the influent from the lastTank.
    
    ########################################
    
    
    
    
    
    FlowRateIn <-loaddf[CaseEnum, FlowRateIndex] #get the water in liters per time step.
    FlowIn <- FlowRateIn
    TimeStep <- 0  
    
    #browser(text = "case loop")
    #if (subTankPerPeriod == FALSE) {subTank <- CaseEnum}  #Switch for subtank #TANKS ONLY PER CASE
    
    
    PeriodIndex <- grep("Period", colnames(loaddf))
    
    ####################################################################################
    #################### TIME STEP LOOP ################################################
    ####################################################################################
    
    
    while (TimeStep < loaddf[CaseEnum,PeriodIndex]) {  
      
      browser(text= 'Timestep')
      
      
      if (Remainder > -1)  
      {FlowIn <- (Remainder + FlowRateIn)} else {
        FlowIn <- FlowRateIn}
      
      
      
      if (FlowIn > FlowCapacity) {
        Overflow <- (FlowIn - FlowCapacity)
        FlowIn <- FlowCapacity
        
        # direct the overflow to the the overFlowTank
        LoadEnumMax <- ncol(loadTracker)
        LoadEnum <- 1
        
        FlowRateIndex <- grep("FlowRate", colnames(loaddf))
        
        while (LoadEnum <= (FlowRateIndex -1)) {
          #Addthe
          overFlowTank[CaseEnum, LoadEnum] <- loadTracker[CaseEnum, LoadEnum]
          LoadEnum <- (LoadEnum + 1)}
        #Then sum the volume per time step, no need to iMIX as the loadings are the same within Cases
        overFlowTotVolIndex <- grep("^TotalVolume$", colnames(overFlowTank))
        overFlowTank[CaseEnum, overFlowTotVolIndex] <- (overFlowTank[CaseEnum, overFlowTotVolIndex] + FlowIn)
      }
      
      XPLEnd <- XPLStart + FlowIn #For use in Segmented or as condition
      
      
      
      #Calculate Change in Loadings
      
      LoadEnumMax <- ncol(loadTracker)
      LoadEnum <- 1
      
      FlowRateIndex <- grep("FlowRate", colnames(loaddf))
      
      ####################################################################################
      #################### LOADING LOOP ##################################################
      ####################################################################################
      
      while (LoadEnum <= (FlowRateIndex -1)) {    #LOADING LOOP
        
        loadingsColNames <- colnames(loaddf)
        loadingName <- loadingsColNames[LoadEnum]
        #browser(text = "Load Loop")
        
        ########### LOAN ENUM TEMP HARD CODE ??????????????????????????????????????????????
        #LoadEnum <- 4
        
        ################# LOAD LOOP WITH RECICULATION ##################################
        
        if (recirculate != FALSE) {
          
          
          if (loadTracker [CaseEnum, LoadEnum] > 0) {   
            ################## Types are case sensitive !!!!!!!!!!!!!!!! ###########
            ###################################################################################################### SWITCH HERE FOR OTHER DEVICE TEMPLATES 
            if (NBSDevType == "simple.filter") {
            browser("Simple Filt")
            
              #Check Select if the laod is a simple, range or errormargin.
              
              if (grepl("±", Absdf[NBSDeviceIndex, LoadEnum] , fixed=TRUE)) {
                #calculate a random number from normal distribution within the range, then randomly add or minus  this
                
                #Parse the string into mean and max-min
                testString <- "87.2±3"
                AbsStr <- str_split(Absdf[NBSDeviceIndex, LoadEnum], "±", n = Inf, simplify = FALSE)
                AbsMean <- as.numeric(AbsStr[[1]][1])
                AbsRange <- as.numeric(AbsStr[[1]][2])
                
                
                #Get the SD using the range rule  s = (Maximum – Minimum)/4
                AbsSD = ((AbsMean+AbsRange)-(AbsMean - AbsRange))/4
                # Draw a value from the normal distribution
                AbsValRand <- rnorm(1, AbsMean, AbsSD)
          
                loadExtract <- ((loadTracker [CaseEnum, LoadEnum] / 100) * AbsValRand]))
                
              } else if (grepl(":", Absdf[NBSDeviceIndex, LoadEnum] , fixed=TRUE)) {
                #Calculate a random value in the range.
                
                testString <- "80:90"
                AbsStr <- str_split(Absdf[NBSDeviceIndex, LoadEnum], ":", n = Inf, simplify = FALSE)
                AbsMin <- as.numeric(AbsStr[[1]][1])
                AbsMax <- as.numeric(AbsStr[[1]][2])
    
                AbsValRand <- runif(1, min=AbsMin, max=AbsMax)
                
                loadExtract <- ((loadTracker [CaseEnum, LoadEnum] / 100) * AbsValRand))
                
              } else if(grepl("&", Absdf[NBSDeviceIndex, LoadEnum] , fixed=TRUE)) { 
                # Assume the second term is the actual standard deviation
                testString <- "80&20.1"

                AbsStr <- str_split(Absdf[NBSDeviceIndex, LoadEnum], "&", n = Inf, simplify = FALSE)
                AbsMean <- as.numeric(AbsStr[[1]][1])
                AbsSD <- as.numeric(AbsStr[[1]][2])
                AbsValRand <- rnorm(1, AbsMean, AbsSD)
                
                loadExtract <- ((loadTracker [CaseEnum, LoadEnum] / 100) * AbsValRand)
                
              } else {
                
                loadExtract <- ((loadTracker [CaseEnum, LoadEnum] / 100) * as.numeric(Absdf[NBSDeviceIndex, LoadEnum])) } ####  Abstraction point with Reciculate 
                
              }
              
            if (NBSDevType == "lm.Filter") {
              
              #retrieve the model
              
              #https://stackoverflow.com/questions/1395115/storing-r-objects-in-a-relational-database 
              
              zz<-textConnection('tempConnection', 'wb')
              TEXT <- Absdf[CaseEnum, LoadEnum]
              OutModel <- readRDS(textConnection(TEXT))
              
              
              
              #TEST DATA END
              
              
              #DEFAULT ConditionsDF
              #PercentExtN <- c(0)
              #PercentExtP <- c(0)
              #PercentExtColoid <- c(0)
              #FlowCapacityRatio <- c(0.8)
              #Temperature <- c(10)
              
              #Read required conditions from the lm model
              Conditions <- OutModel$coefficients
              names(Conditions) <- names(OutModel$coefficients)
              #Set the fist column to the dependent variable (the loading)
              names(Conditions)[1] <- loadingName
              Conditions[1] <- 0
              
              #loop over each condition and get its value from the loadings table.
              Conditional_index <- 0
              for (i in 2: length(Conditions)) {
                
                ConditionName <- names(Conditions)[i]
                Conditional_index <- grep(ConditionName, colnames(loaddf))
                Conditions[i] <- loaddf[CaseEnum, Conditional_index]
              }
              
              # HardCoded Conditionals  ##############################################################
              # A list of special conditions which might be part of a model but must be calculated ###
              ########################################################################################
              
              if (ConditionName == "FlowCapacityRatio") {
                Conditional_index <- grep("FlowRate", colnames(loaddf))
                FlowR <- loaddf[CaseEnum, Conditional_index]
                
                Conditional_index <- grep("Capacity", colnames(Absdf))
                CapacityR <-Absdf[CaseEnum, Conditional_index]
                
                Conditional_index <- grep("FlowCapacityRatio", names(Conditions))
                Conditions[Conditional_index] <- FlowR/CapacityR
              } 
              
              
              
              
              CaseModeldf <- data.frame(as.list(Conditions))
              
              
              
              #CALL iLinear
              AbstractionPercent <- iLinear(OutModel, CaseModeldf)  #Pass model and prediction terms here
              
              loadExtract <- ((loadTracker [CaseEnum, LoadEnum] / 100) * AbstractionPercent)
              
            }
            
            if (NBSDevType == "glm.Filter") {
              
              
              #retrieve the model
              
              #https://stackoverflow.com/questions/1395115/storing-r-objects-in-a-relational-database 
              
              zz<-textConnection('tempConnection', 'wb')
              TEXT <- Absdf[CaseEnum, LoadEnum]
              OutModel <- readRDS(textConnection(TEXT))
              
              
              #DEFAULT ConditionsDF
              #PercentExtN <- c(0)
              #PercentExtP <- c(0)
              #PercentExtColoid <- c(0)
              #FlowCapacityRatio <- c(0.8)
              #Temperature <- c(10)
              
              
              
              
              #Read required conditions from the lm model
              Conditions <- OutModel$coefficients
              names(Conditions) <- names(OutModel$coefficients)
              #Set the fist column to the dependent variable (the loading)
              names(Conditions)[1] <- loadingName
              Conditions[1] <- 0
              
              #loop over each condition and get its value from the loadings table.
              Conditional_index <- 0
              for (i in 1: length(Conditions)) {
                
                ConditionName <- names(Conditions)[i]
                Conditional_index <- grep(ConditionName, colnames(loaddf))
                Conditions[i] <- loaddf[CaseEnum, Conditional_index] #NB Error once itruns out of matchable columns.
              }
              
              # HardCoded Conditionals  ##############################################################
              # A list of special conditions which might be part of a model but must be calculated ###
              ########################################################################################
              
              if (ConditionName == "FlowCapacityRatio") {
                Conditional_index <- grep("FlowRate", colnames(loaddf))
                FlowR <- loaddf[CaseEnum, Conditional_index]
                
                Conditional_index <- grep("Capacity", colnames(Absdf))
                CapacityR <-Absdf[CaseEnum, Conditional_index]
                
                Conditional_index <- grep("FlowCapacityRatio", names(Conditions))
                Conditions[Conditional_index] <- FlowR/CapacityR
              } 
              
              
              
              CaseModeldf <- data.frame(as.list(Conditions))
              
              #CALL iLinear
              AbstractionPercent <- iGlm(OutModelGlm, CaseModeldf)  #Pass model and prediction terms here
              
              loadExtract <- ((loadTracker [CaseEnum, LoadEnum] / 100) * AbstractionPercent)
              
              
            }
            
            if (NBSDevType == "Segmented.Filter") {
              
              OutModel <- 0
              loadExtract <- iSegmentedCaller(OutModel, CaseEnum, LoadEnum, loadingName, XPLStart, XPLEnd)
              
            }
            
            # WORKING DRAFT
            if (NBSDevType == "CWBiModel.Filter") {
              
              
              loadExtract <- iCWetland.BiModal.Caller(CaseEnum, LoadEnum, loadingName, FlowIn, XPLStart)
              
              
            } 
            
            if (NBSDevType == "Bespoke") {
              
              #UNSUSED PLACE HOLDER FOR JSON Held Class
            }
            
            loadTracker [CaseEnum, LoadEnum] <-  loadTracker [CaseEnum, LoadEnum] - loadExtract
            
            
          } else {
            loadTracker [CaseEnum, LoadEnum] <- 0
            loadExtract <-0
          }
          
          ###########if (recirculate > 0) FirstPass <- 0  #resets first pass so that  CaseOutput fully updated if recirulation used and thus total volume does not accumulate
          ###
          
          CaseOutPut [CaseEnum, LoadEnum]  <-  loadTracker [CaseEnum, LoadEnum]
          
          #Find Field 'TotalVolume' in CaseOutPut
          TotVolIndex <- grep("^TotalVolume$", colnames(CaseOutPut)) 
          #FindField 'FlowRate' in LaodingTracker
          FlowRateIndex <- grep("^FlowRate$", colnames(loadTracker)) 
          CaseOutPut [CaseEnum, TotVolIndex]  <-  loadTracker [CaseEnum, FlowRateIndex]  
          
          #Output BiProducts
          if(BiPRatSwitch <- TRUE) {
            #Get the Columns in the BIPRatioTable with common Field Name element
            browser(text = "BiP")
            loadingsColNames <- colnames(loadTracker)
            loadingName <- loadingsColNames[LoadEnum]
            loadingBiPIndex <- grep(loadingName, colnames(BiPRatioTable)) 
            
            #Multiple the loadExtract by the ratio in BiPRatioTable and add to BiPTable
            i <- 0
            
            for (i in loadingBiPIndex){
              BiPTable[CaseEnum, i] <- BiPTable[CaseEnum,i] + (loadExtract * BiPRatioTable[CaseEnum, i])
            }
            
          }
          
        } else { #No reciculate i.e. load tracker not updated and volume accumulates per case
          ################# LOAD LOOP WITHOUT RESICULATION ############################################
          
          if (FirstPass == 0) {
            
            
            if (loadTracker [LoadEnum,1 ] > 0) {
              
              
              ######################################################################################################SWITCH HERE FOR OTHER DEVICE TEMPLATES 
              
              if (NBSDevType == "Simple.Filter") {
                loadExtract <- ((loadTracker [CaseEnum, LoadEnum] / 100) * as.numeric(Absdf[NBSDeviceIndex, LoadEnum])) } #######  Abstraction point No Reciculate
              
              if (NBSDevType == "lm.Filter") {
                
                #retrieve the model
                
                #https://stackoverflow.com/questions/1395115/storing-r-objects-in-a-relational-database 
                
                zz<-textConnection('tempConnection', 'wb')
                TEXT <- Absdf[CaseEnum, LoadEnum]
                OutModel <- readRDS(textConnection(TEXT))
                
                
                
                
                #TEST DATA END
              
                
                #DEFAULT ConditionsDF
                #PercentExtN <- c(0)
                #PercentExtP <- c(0)
                #PercentExtColoid <- c(0)
                #FlowCapacityRatio <- c(0.8)
                #Temperature <- c(10)
                
                #Read required conditions from the lm model
                Conditions <- OutModel$coefficients
                names(Conditions) <- names(OutModel$coefficients)
                
                #Set the fist column to the dependent variable (the loading)
                names(Conditions)[1] <- loadingName
                Conditions[1] <- 0
                
                #loop over each condition and get its value from the loadings table.
                Conditional_index <- 0
                for (i in 2: length(Conditions)) {
                  
                  ConditionName <- names(Conditions)[i]
                  Conditional_index <- grep(ConditionName, colnames(loaddf))
                  Conditions[i] <- loaddf[CaseEnum, Conditional_index]
                }
                
                # HardCoded Conditionals  ##############################################################
                # A list of special conditions which might be part of a model but must be calculated ###
                ########################################################################################
                
                if (ConditionName == "FlowCapacityRatio") {
                  Conditional_index <- grep("FlowRate", colnames(loaddf))
                  FlowR <- loaddf[CaseEnum, Conditional_index]
                  
                  Conditional_index <- grep("Capacity", colnames(Absdf))
                  CapacityR <-Absdf[CaseEnum, Conditional_index]
                  
                  Conditional_index <- grep("FlowCapacityRatio", names(Conditions))
                  Conditions[Conditional_index] <- FlowR/CapacityR
                } 
                
                
                
                CaseModeldf <- data.frame(as.list(Conditions))
                
                #CALL iLinear
                AbstractionPercent <- iLinear(OutModel, CaseModeldf)  #Pass model and prediction terms here
                loadExtract <- ((loadTracker [CaseEnum, LoadEnum] / 100) * AbstractionsPercent)
              }  
              
              if (NBSDevType == "glm.Filter") {
                
                
                #retrieve the model
                
                #https://stackoverflow.com/questions/1395115/storing-r-objects-in-a-relational-database 
                
                zz<-textConnection('tempConnection', 'wb')
                TEXT <- Absdf[CaseEnum, LoadEnum]
                OutModel <- readRDS(textConnection(TEXT))
                
                
                #DEFAULT ConditionsDF
                #PercentExtN <- c(0)
                #PercentExtP <- c(0)
                #PercentExtColoid <- c(0)
                #FlowCapacityRatio <- c(0.8)
                #Temperature <- c(10)
                
                
                
                
                #Read required conditions from the lm model
                Conditions <- OutModel$coefficients
                names(Conditions) <- names(OutModel$coefficients)
                #Set the fist column to the dependent variable (the loading)
                names(Conditions)[1] <- loadingName
                Conditions[1] <- 0
                
                #loop over each condition and get its value from the loadings table.
                Conditional_index <- 0
                for (i in 2: length(Conditions)) {
                  
                  ConditionName <- names(Conditions)[i]
                  Conditional_index <- grep(ConditionName, colnames(loaddf))
                  Conditions[i] <- loaddf[CaseEnum, Conditional_index]
                }
                
                # HardCoded Conditionals  ##############################################################
                # A list of special conditions which might be part of a model but must be calculated ###
                ########################################################################################
                
                if (ConditionName == "FlowCapacityRatio") {
                  Conditional_index <- grep("FlowRate", colnames(loaddf))
                  FlowR <- loaddf[CaseEnum, Conditional_index]
                  
                  Conditional_index <- grep("Capacity", colnames(Absdf))
                  CapacityR <-Absdf[CaseEnum, Conditional_index]
                  
                  Conditional_index <- grep("FlowCapacityRatio", names(Conditions))
                  Conditions[Conditional_index] <- FlowR/CapacityR
                } 
                
                
                
                CaseModeldf <- data.frame(as.list(Conditions))
                
                #CALL iLinear
                AbstractionPercent <- iGlm(OutModelGlm, CaseModeldf)  #Pass model and prediction terms here
                
                loadExtract <- ((loadTracker [CaseEnum, LoadEnum] / 100) * AbstractionPercent)
                
                
              }
              
              if (NBSDevType == "Segmented.Filter") {
                
                OutModel <- 0
                loadExtract <- iSegmentedCaller(OutModel, CaseEnum, LoadEnum, loadingName, XPLStart, XPLEnd)
                Return(loadExtract) } 
              
              
              #!!!!!!!!!! UNLIKE LM AND GLM, WHICH RETURN THE RAW RESULT OFTHE MODEL (A PERCENTAGE) WHICH IS THEN CONVERTED TO A TOTAL
              #!!!!!!!!!! iSegmented RETURNS THE TOTAL DIRECTLY AS IT MUST BE CALCULATED FROM MULTIPLE CALLS TO THE MODEL.
              
              loadTracker [CaseEnum, LoadEnum] <-  loadTracker [CaseEnum, LoadEnum] - loadExtract
              
            } else {loadTracker [CaseEnum, LoadEnum] <- 0}
            
            #Find Index for TotalVolume
            TotVolIndex <- grep("^TotalVolume$", colnames(CaseOutPut)) 
            #FindField 'FlowRate' in LaodingTracker
            FlowRateIndex <- grep("^FlowRate$", colnames(loadTracker)) 
            
            CaseOutPut [CaseEnum, LoadEnum]  <-  loadTracker [CaseEnum, LoadEnum]
            CaseOutPut [CaseEnum, TotVolIndex]  <-  loadTracker [CaseEnum, FlowRateIndex]  
            
            
            #Output BiProducts
            if(BiPRatSwitch <- TRUE) {
              #Get the Columns in the BIPRatioTable with common Field Name element
              loadingsColNames <- colnames(loadTracker)
              loadingName <- loadingsColNames[LoadEnum]
              loadingBiPIndex <- grep(loadingName, colnames(BiPRatioTable)) 
              
              #Multiple the loadExtract by the ratio in BiPRatioTable and apply to BiPTable
              i <- 0
              for (i in loadingBiPIndex){
                BiPTable[CaseEnum, i] <- BiPTable[CaseEnum,i] + (loadExtract * BiPRatioTable[CaseEnum, i])
                browser()
              }
              
            }
            
            
            
          } else {CaseOutPut [CaseEnum, 4]  <- CaseOutPut [CaseEnum, 4]  + loadings [CaseEnum, 4]  #Calculate loadExtract from loadings but do not update loadTracker
          
          #Output BiProducts
          loadExtract <- ((loadTracker [CaseEnum, LoadEnum] / 100) * as.numeric(Absdf[1, LoadEnum]))   #!!!!!!!!!!!!!!!!!!!!!!!!!   CHECK HARD CODED !!!!!!!!!!!!!!!!!!!!!!!!!!#
          
          
          ####### NOT loadTracker [CaseEnum, LoadEnum] <-  loadTracker [CaseEnum, LoadEnum] - loadExtract #######
          if(BiPRatSwitch <- TRUE) {
            #Get the Columns in the BIPRatioTable with common Field Name element
            loadingsColNames <- colnames(loadTracker)
            loadingName <- loadingsColNames[LoadEnum]
            loadingBiPIndex <- grep(loadingName, colnames(BiPRatioTable)) 
            
            #Multiple the loadExtract by the ratio in BiPRatioTable and apply to BiPTable
            i <- 0
            for (i in loadingBiPIndex){
              BiPTable[CaseEnum, i] <- BiPTable[CaseEnum,i] + (loadExtract * BiPRatioTable[CaseEnum, i])
            }
            
          }
          
          
          }
          
        }
        
        LoadEnum <- (LoadEnum + 1) }
      
      
      FirstPass <- 1
      TimeStep = TimeStep + 1
      
      #XLP Within on CASE the XLP cannot be independent, the device always starts from the state of the previous period.
      #To reset device state use a new CASE. 
    }  
    
    Remainder <- -1
    FirstPass <- 0
    
    #Handle Overflow (recycle or into tank)
    
    
    if (returnflow == FALSE)  { #put effluent into a tank
      Remainder <- Overflow
      Overflow <- 0
      
      #browser(text = "new aTank")
      if (is.null(aTank)) { #Check if a tank is already assigned for the system 
        
        #storageTank HERE
        #CHECK IF TANK SELECTED AND CREATE IF NOT Create a name for a new tank
        if (is.null(tankName)) {
          timeS <- as.character(Sys.time())
          
          tN1 <- gsub(":", "", timeS)
          tN2 <- gsub(" ", "_", tN1)
          tN3 <-gsub("-", "", tN2)
          tankName <- paste("Filt.Simple_",tN3)
          tankName <- gsub(" ", "", tankName)
          subTank <- 1
        }  else {
          
          # Continue with current tank name
          
          #aTankColIndex <- grep("^TankCol$", colnames(dfSysTanks)) 
          #tankName <- aTank[5]  
          #subTank <- as.double(aTank[6])
          #browser()
          if (MixSwitch == FALSE){subTank <- subTank +1} #Creates a newsubtank
        } 
      }
      
      
      
      
      
      # !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
      #browser(text = "Call iTank")
      dfSysTanks <- iTank(tankName, subTank, CaseOutPut, CaseEnum, MixSwitch, IOSwitch, dfSysTanks)
      
      # !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!  
      
      
    }
    
    CaseOutPut [CaseEnum, 5] <- CaseEnum
    CaseEnum <- CaseEnum + 1
  } 
  
  
  print("loadings")
  print(loadings)
  
  print("loadTracker")
  print(loadTracker)
  
  
  print("BiPTable")
  print(BiPTable)
  
  
  print("CaseOutPut")
  print(CaseOutPut)
  
  
  print("dfSysTanks")
  print(dfSysTanks)
  
  
  
  
  
}



###############################################################################################################################
########################  TANKS AND MIXING   ##################################################################################
###############################################################################################################################

#iStore //////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////

#a storage tank accumulates remainder from previous steps as an array of the same structure as 
#the loading tracker. From each run the total remaining volume will be added and the net concentration of each loading calculated via iMix
#each device can have one or more storage tanks, each tank may have a fixed or infinite capacity and outflow may be set to a spefic rate in 
#liters/time step of the device *from zero to all.


#a Tank is in practice an array with the same dimensions as CaseOutPut and Loadings. Each row of the Tank represents a separate compartment. 
#if MixSwitch is not set to True then a new row is added to the array, with CaseID else the incomeing water is mixed with the existing water in the target compartment..
#functions allow for mixing of contents of different compartments on PourIn, PourOut and PourBetween  


#TANK NAMING CONVENTION > CONCATENATE  TANKID & CASEID .. TANKID MAY BE TAKE FROM EITHER THE FIRST INPUT DEVICE NAME OR THE INPUT SYSTEM NAME FOR MULTIPLE DEVICES.

#IOSWITCH DETERMINES WHETEHR THE TANK IS BEING ASKE TO RECIEVE OR RELEASE WATER
#MIXSWITCH DETERMINES IF INCOMING WATER SHOULD BE KEPT SEPERATE OR MIXED IN AN EXISTING SUBTANK
#IF TANKID MISSING (NEW TANK) THEN AND ID IS GENERATED FROM THE NAME OF THE DEVICE/SYSTEM + YYYYMMDDHHMMSS
#IF SUBTANK IS MISSING THEN THIS IS IS GENERATED SEQUENTIALLY PER TANK
#POUR  IS REQUIRED IF MIXSWITCH = 1 TO DETERMINE HOW MUCH OF THE TANK TO RELEASE IN LITERS PER TIME STEP




iTank <- function(tankName, subTank, CaseOutPut, CaseEnum, MixSwitch, IOSwitch, dfSysTanks) {
  #browser(text = "iTank")
  #Look for an existing tank and subtank
  
  
  
  aTank = subset(dfSysTanks, TankCol == tankName & subTankCol == subTank)
  
  if (is.na(aTank[1,6])) { #add the caseoutput as a new tank)
    #dfSysTanks[1, 6] <- "test"
    dfSysTanks <- rbind(dfSysTanks, CaseOutPut[CaseEnum,])
    sysTankRLen <- nrow(dfSysTanks)
    
    dfSysTanks[sysTankRLen, 6] <- tankName
    dfSysTanks[sysTankRLen, 7] <- subTank
    
  } else {# MIX the influent with existing contents of the target aTank
    sysTankRLen <- nrow(dfSysTanks)
    #iMix <- function(Vol1, Load1, Vol2, Load2)
    
    Vol1 <- as.double(aTank[4])
    
    dfSysTotVolIndex <- grep("^TotalVolume$", colnames(dfSysTanks)) #Get Colum Index
    Vol2 <- dfSysTanks[sysTankRLen, dfSysTotVolIndex]  
    Load1 <- CaseOutPut[1:3]
    Load2 <- aTank[1:3]
    mixedLoad <- iMix(Vol1, Load1, Vol2, Load2)
    
    
    #Now replace the original content of a tank with the mixed new load
    
    tankColCounter <- 1
    while (tankColCounter < length(mixedLoad[[1]])) {
      
      aTank[tankColCounter] <- mixedLoad[[1]][ ,tankColCounter] 
      tankColCounter <- tankColCounter + 1
    }
    aTank[tankColCounter] <- mixedLoad[2][1]
    
    aTankRow <- which(dfSysTanks$TankCol == tankName & dfSysTanks$subTankCol == subTank)
    
    dfaTank <- as.data.frame(aTank)
    dfSysTanks[aTankRow,] <- dfaTank
  }
  
  
  
  
  
  
  if (IOSwitch == 0) {
    #IN
    
    
    
    if (is.null(subTank)) {  #Assume first tank as receptacle
      
      if (MixSwitch == 1) {
        #Mix inflow with existing contents.
        
        #iMix()
        
        
        
      }
      
      
      if (MixSwitch == TRUE) {
        #Check if Tank Empty
        #If tank is not empty create new tank and warning message.
        
        #iMix()
        
      }
      
    } else {#check if subtank exists, if not create new one.
      
      if (MixSwitch == TRUE) {
        #Mix inflow with existing contents of subtank.
        
        #iMix()
        
        
        
      }
      
      
      if (MixSwitch == TRUE) {
        #Check if Tank Empty
        #If tank is not empty create new tank and warning message that newsubtank needed.
        
        #iMix()
        
      }
      
      
    }
    
  } else {
    
    #OUT
    
    
    
  }
  
  return(dfSysTanks) 
}



#iMix /////////////////////////////////////////////////////////////////////////////////////

# The iMix function will take two input concentrations and volumes and return the combined volume and concentration for two loadings.

iMix <- function(Vol1, Load1, Vol2, Load2) {
  
  #Formula to caclulate absolute total volume "ml & liter X number of liters"
  

  #browser("iMix")

  
  if (is.na(Load1)) {Load1 <- 0}
  if (is.na(Load2)) {Load2 <- 0}
  if (is.na.data.frame(Vol1)) {Vol1 <- 0}
  if (is.na(Vol2)) {Vol1 <- 0}
  
  LoadingVol1 <- Load1*Vol1
  LoadingVol2 <- Load2*Vol2
  
  
  MixedLoading <- LoadingVol1 + LoadingVol2  
  TotalVolume <- Vol1 + Vol2
  MixedLoading <- MixedLoading / TotalVolume  #to get new concentration
  
  MixedLoadingList <- list(MixedLoading, TotalVolume)
  
  return(MixedLoadingList)
}






################################################################################################################################
######################## NBSDeviceTemplates   ##################################################################################
################################################################################################################################





iLinear <- function(OutModel, CaesModeldf) {  
  
  
  #Function parameters > either the dataframe of the data to regress, or the fitted model, a xalue for X representing
  #a vector with a value for each coefficient using the sakme names as the original model.
  
  
  #CALLED ONCE PER LOADING PER CASE
  
  #If from data fit here
  
  PredictediLmDevN <- predict(OutModel, newdata = CaseModeldf) 
  
  return(PredictediLmDevN)
  
  
}

iGlm <- function(OutModel, CaesModeldf) {  
  
  
  #Function parameters > either the dataframe of the data to regress, or the fitted model, a xalue for X representing
  #a vector with a value for each coefficient using the sakme names as the original model.
  
  
  #CALLED ONCE PER LOADING PER CASE
  
  #If from data fit here
  
  
  PredictediGlmDevCol <- predict(OutModel, newdata = CaseModeldf) 
  
  return(PredictediGlmDev)
  
  
}

iSegmentedCaller <- function(OutModel, CaseEnum, LoadEnum, loadingName, XPLStart, XPLEnd) {
  
  
  #retrieve the model
  browser('SegCaller')
  #https://stackoverflow.com/questions/1395115/storing-r-objects-in-a-relational-database 
  #if (OutModel <- 0) {
  #  zz<-textConnection('tempConnection', 'wb')
  #  TEXT <- Absdf[CaseEnum, LoadEnum]
  #  OutModel <- readRDS(textConnection(TEXT))
  #  
  #}
  
  
  
  #DEFAULT ConditionsDF
  #PercentExtN <- c(0)
  #PercentExtP <- c(0)
  #PercentExtColoid <- c(0)
  #FlowCapacityRatio <- c(0.8)
  #Temperature <- c(10)
  #XPL <- c(70)
  
  
  
  #Read required conditions from the lm model
  Conditions <- OutModel$coefficients
  names(Conditions) <- names(OutModel$coefficients)
  #Set the fist column to the dependent variable (the loading)
  names(Conditions)[1] <- loadingName
  Conditions[1] <- 0
  
  #loop over each condition and get its value from the loadings table.
  Conditional_index <- 0
  lastCondition_index <- (grep("^U1", names(Conditions))) - 1
  
  for (i in 2: lastCondition_index) {
    
    ConditionName <- names(Conditions)[i]
    Conditional_index <- grep(ConditionName, colnames(loaddf))
    if (length(Conditional_index) > 0) { 
      Conditions[i] <- loaddf[CaseEnum, Conditional_index]}
    
    # HardCoded Conditionals  ##############################################################
    # A list of special conditions which might be part of a model but must be calculated ###
    ########################################################################################
    
    if (ConditionName == "FlowCapacityRatio") {
      Conditional_index <- grep("FlowRate", colnames(loaddf))
      FlowR <- loaddf[CaseEnum, Conditional_index]
      
      Conditional_index <- grep("Capacity", colnames(Absdf))
      CapacityR <-Absdf[CaseEnum, Conditional_index]
      
      Conditional_index <- grep("FlowCapacityRatio", names(Conditions))
      Conditions[Conditional_index] <- FlowR/CapacityR ################ HardCoded toby dynamically calculated
    }
    #if (ConditionName == "XPL") { 
    #  XPL <- 70
    #  Conditional_index <- grep("XPL", names(Conditions))
    #  Conditions[Conditional_index] <- XPL
    #  } 
  }
  
  
  if (segConstantPercent == TRUE) { #Y return from isecgmented treated as a constant percent extraction
    
    Conditional_index <- grep("^XPL$", names(Conditions))
    Conditions[Conditional_index] <- XPL
    CaseModeldf <- data.frame(as.list(Conditions))
    
    #data.frame(Nitrates, Temperature, Coloids, FlowCapacityRatio, XPL) 
    
    #CALL iSegmented
    segConstantY <- iSegmented(OutModel, CaseModeldf) 
    segTotal <- (segConstantY[1] * (XPLEnd - XPLStart)) #Convert Percent to Total here   Seems to havebecome a list, bug in segmented??
    
    
    
  } else {# Y Returned treated as a cumulative weight
    
    #Build List of XPL and PSI
    
    XPLBreakPoints <- rep(0, (as.integer((length(OutModel$psi)/2))+1))
    
    
    
    
    i <- 1
    while ((i <= (length(OutModel$psi)/3))) {
      
      if ( c(OutModel$psi[i,2])  > XPLStart) {
        if ( c(OutModel$psi[i,2])  > XPLEnd) {
          XPLBreakPoints[i] <- c(OutModel$psi[i,2])
          
        }
      }   
      i <- i + 1
    } 
    
    
    XPLBreakPoints[i] <- XPLStart
    XPLBreakPoints[i+1] <- XPLEnd
    XPLBreakPointsSorted <- XPLBreakPoints
    i <- 0
    XPLBreakPointsOrder <- sort.list(XPLBreakPoints)
    for (i in  XPLBreakPointsOrder) {
      XPLBreakPointsSorted[i] <-  XPLBreakPoints[XPLBreakPointsOrder[i]]
    }
    
    
    #CALCULATE THE AREA UNDER THE Segmented graph#####################
    i <- 1
    segTotal <- 0
    while (i < (length(XPLBreakPointsSorted))) {
      
      #caclular segStart by passing XLBreakPointsSorted[i] as XPL
      
      Conditional_index <- grep("XPL", names(Conditions))
      Conditions[Conditional_index] <- XPLBreakPointsSorted[i]
      CaseModeldf <- data.frame(as.list(Conditions))
      
      segStartY <- iSegmented(OutModel, CaseModeldf) 
      i = i+1
      #caclulate segEnd by passing XLBreakPointsSorted[i] as XPL
      Conditional_index <- grep("XPL", names(Conditions))
      Conditions[Conditional_index] <- XPLBreakPointsSorted[i]
      CaseModeldf <- data.frame(as.list(Conditions))
      segEndY <- iSegmented(OutModel, CaseModeldf) 
      
      segSquare <- segStartY * (XPLBreakPointsSorted[i] - XPLBreakPointsSorted[i-1])  #y times X diff
      segYdiff <- segEndY - segStartY
      segTriangle <- segYdiff * (XPLBreakPointsSorted[i] - XPLBreakPointsSorted[i-1]) #y diff / 2 times X diff
      segTotal <- segTotal + (segSquare + (segTriangle/2))
      
      
    } 
  }
  
  #!!!!!!!!!! UNLIKE LM AND GLM, WHICH RETURN THE RAW RESULT OFTHE MODEL (A PERCENTAGE) WHICH IS THEN CONVERTED TO A TOTAL
  #!!!!!!!!!! iSegmented RETURNS THE TOTAL DIRECTLY AS IT MUST BE CALCULATED FROM MULTIPLE CALLS TO THE MODEL.
  
  
  
  loadExtract <- segTotal / (XPLEnd - XPLStart)
  ##################################################################
  
  #AbstractionTotal > Assumed thatthe the returned values is the cumulative volume of extracted pollutant in the same units as the laoding.
  return (loadExtract)
}

iSegmented <- function(OutModel, CaesModeldf) {
  
  #This class implements abstraction via one or more linear trends,where X is the state of saturation and Y the abstraction efficiency.
  
  # https://CRAN.R-project.org/package=segmented
  #the package will find the correct model type from the Obj
  
  
  
  PredictedSegDev <- predict(OutModel,newdata = CaseModeldf)
  
  
  return(PredictedSegDev)
  
}

iCWetland.BiModal.Caller  <- function(CaseEnum, LoadEnum, loadingName, FlowIn, XPLStart) {
  
  
  # The first phase must be Cleaning, with each cleaning phase interrupted by on recover phase. Each period may end with either type of phase.
  # Each cycle will start with the device in the state at which the previous cycle,or period, ended. If the Case is following a previous
  # Case on the same device, whether the state caries between cases will depend on the setting of the Case Independence parameter..
  
  # Determine if there will be WITHIN Case recycling??   FOR NOT ASSUME NOTE ???????????????????????????????????????????????????????????????????
  #If Recyling then the inflow is devided by the number of cleaning phases and the output from one wet phase is input to the next.
  #If no recyling then then the inflow is divided by the number of cleaning phases, with output from each wet phase accumulated and mixed each time.
  
  
  
  loadExtractAccumulator <- 0
  # Get the pattern of wetting and drying
  
  loadingCase <- loaddf[CaseEnum,]
  loadingPatternlist <- as.list(as.numeric(scan(text = loadingCase$pulsePattern, what = "", sep = ":")))  
  
  
  #Get the bimodal models
  
  zz<-textConnection('tempConnection', 'wb')
  TEXT <- Absdf[CaseEnum, LoadEnum]
  biModalList <- as.list(scan(text = TEXT, what = "", sep = ":")) 
  biModalVector<- strsplit(TEXT, split = ":")
  biModalList <- c("","","","","")
  
  OutModel <- 0
  RecoveryModel <- 0
  
  
  i <- 1
  for (i in biModalVector) {
    
    biModalList[i] <- i
    
  }
  
  
  
  OutModel <- 0
  RecoveryModel <- 0
  
  
  i <- 1
  for (i in biModalVector) {
    
    biModalList[i] <- i
    
  }
  
  i <- 2
  while (i <= length(biModalList)) {
    
    if (biModalList[i-1] == "Clean") {
      OutModel <- readRDS(textConnection(biModalList[i]))
      
      
      
      
      
      
    }
    
    if(biModalList[i-1] == "Recover") {
      RecoveryModel <- readRDS(textConnection(biModalList[i]))
      
    }
    i <- i+1
  }
  
  
  
  #CaseModel
  
  
  
  p <-1
  
  browser("peven")
  while (p <= length(loadingPatternlist)) {
    
    
    #Create Logical to check if the loadPattern index is even or odd
    p_logical <- p %% 2 == 0
    #p <- 5
    p_even <- p[p_logical] 
    p_even 
    
    if (isTRUE(p_even != 0)) { #recovery phase
      
      #RECOVER PRECONDITIONS - only enter recover if conditions are met
      
      #Recovery period - given conditions calcutae what proportion of the phase the device is in recovery.
      
      #Calculate device state at and of recovery period.
      
      
      XPLRecovered <- 0
      
      XPLRecovered <- iSegmentedCaller(RecoveryModel, CaseEnum, LoadEnum, loadingName, 0, as.numeric(loadingPatternlist[[p+1]]))
      
      XPLStart <- XPLEnd - XPLRecovered 
      if (XPLStart < 0) {XPLStart <- 0} 
      
      
      
      #Calculate BiProducts???????????????
      
      #Return
      
    } else {#Filter phase
      
      
      browser(text= 'BiModalCaller')
      XPLEnd <- XPLStart + ((FlowIn/ 100) * as.numeric(loadingPatternlist[[p+1]])) #adust XPLEnd based on the % of the maximum inflow to be processed
      loadExtract <- iSegmentedCaller(OutModel, CaseEnum, LoadEnum, loadingName, XPLStart, XPLEnd)
      
      loadExtractAccumulator <- loadExtractAccumulator + loadExtract
      
    }
    
    
    p <- p + 1
    
  }
  
  
  
  return (loadExtractAccumulator)
}

iCWetland.BiModal.Filter <- function(OutModel, CaseModeldf, XPLStart, p) {
  
  loadExtract <- iSegmented(OutModel, CaseModeldf)
  
  return(loadExtract)
  
}

iCWetland.BiModal.Recover <- function(RecoveryModel, CaseModeldf, XPLStart, p) {
  
  recoveredXLP <- iSegmented(RecoveryModel, CaseModeldf)
  
  return(recoveredXLP)
  
  
}

#iConditionals() #This class will adjust abstraction based on If/Then conditions

Filt.Simple(DevName, Loadings, FlowRateIn, FlowCapacity, Absdf, tankName)  # For calling function from source. #