################################################################################
### THIS SCRIPT CHECKS FOR AND ENSURES DEPENDENT PACKAGE AVAILABILITY        ###
### CONNECTS R STUDIO TO THE NICER DATABASE AND DEFINES DATAFRAMES BASED ON  ###
### THE lOADING AND NBS UNIT TABLES IN THAT DATABASE                         ###
###                                                                          ###
### COMMENTED OUT CODE ALLOWS UPLOAD OF EXCEL FILES TO THE DATABASE          ###
################################################################################

############  SET UP NICER #####################################################

#Disable Warnings During Set Up
oldw <- getOption("warn")
options(warn = -1)
on.exit(options(warn = oldw))

if (exists("Systemdf", inherits = TRUE)) {
  Systemdf <- 9999
}

#TEST

############  DEPENDENCIES ######################################################

# install.packages("textshape")
# install.packages("tidyverse")
# install.packages("tibble")
# install.packages("openxlsx2")
# install.packages("segmented")
# install.packages("Lm")
# install.packages("readxl")
#install.packages("plumber")

#################  lIBRARIES ####################################################
# Check if dependencies need to be installed and run library
## NB Plumber in installed when the image is created.
#browser("packageTest")
pckgTest <- system.file(package='tidyverse')
if(pckgTest == ""){
  install.packages("tidyverse")
  library(tidyverse)
  library(tidyr)
} else {
  library(tidyverse)
  library(tidyr)
}

pckgTest <- 0
pckgTest <- system.file(package='dplyr')
if(pckgTest == ""){
  install.packages("dplyr")
  library(dplyr)
} else {
  library(dplyr)
}

pckgTest <- 0
pckgTest <- system.file(package='textshape')
if(pckgTest == ""){
  install.packages("textshape")
  library(textshape)
} else {
  library(textshape)
}

pckgTest <- 0
pckgTest <- system.file(package='tibble')
if(pckgTest == ""){
  install.packages("tibble")
  library(tibble)
} else {
  library(tibble)
}

pckgTest <- 0
pckgTest <- system.file(package='openxlsx2')
if(pckgTest == ""){
  install.packages("openxlsx2")
  library(openxlsx2)
} else {
  library(openxlsx2)
}

pckgTest <- 0
pckgTest <- system.file(package='segmented')
if(pckgTest == ""){
  install.packages("segmented")
  library(segmented)
} else {
  library(segmented)
}

pckgTest <- 0
pckgTest <- system.file(package="sn")
if(pckgTest == ""){
  install.packages("sn", dependencies = TRUE)
  library(sn)
} else {
  library(sn)
}


#pckgTest <- 0
#pckgTest <- system.file(package='stats')
#if(pckgTest == ""){
#  install.packages("stats")
#  library(Lm)
#} else {
#  library(Lm)
#}

pckgTest <- 0
pckgTest <- system.file(package='readxl')
if(pckgTest == ""){
  install.packages("readxl")
  library(readxl)
} else {
  library(readxl)
}


pckgTest <- 0
pckgTest <- system.file(package='openxlsx')
if(pckgTest == ""){
  install.packages("openxlsx")
  library(openxlsx)
} else {
  library(openxlsx)
}

pckgTest <- 0
pckgTest <- system.file(package='data.table')
if(pckgTest == ""){
  install.packages("data.table")
  library(data.table)
} else {
  library(data.table)
}


warning("Packages Checked")

#
# library(segmented)
# library(dplyr)
# library(textshape)
# library(tibble)
# library(readxl)
# library(plumber)
# library(write.xlsx)

##################  READ EXCEL FILES INTO R STUDIO ##############################
#
# NBSDevExcelDevices <- read_xlsx("~/foobar/NICERXL.xlsm", "nbs_units_tbl")
# NBSDevExcelloadings <- read_xlsx("~/foobar/NICERXL.xlsm", "loadingsnew_tbl")
# SystemTableExcel <- read_xlsx("~/foobar/NICERExcel_Demo.xlsx", "system_CWBi")
# Systemdf <- as.data.frame(SystemTableExcel)
#
# NBSDevdf <- as.data.frame(NBSDevExcelDevices)
# BiPExcel <- read_xlsx("~/foobar/NICERExcel.xlsx", "bip_ratio_tbl")
# BiPRatioTable <- as.data.frame(BiPExcel)
#
#
#
# Absdf <- as.data.frame(NBSDevExcelDevices)
# loaddf <- as.data.frame(NBSDevExcelloadings)


#SystemTableExcel <- read_xlsx("~/foobar/NICERExcel.xlsx", "system_Case1_5_hf1to4_97")
#Systemdf <- as.data.frame(SystemTableExcel)
# DBI::dbWriteTable(con,'system_small',Systemdf, row.names=FALSE)

###################### WRITE EXCEL FILES TO DATABASE ###########################
#
# DBI::dbWriteTable(con,'bip_ratio_tbl',BiPRatioTable, row.names=TRUE)
# DBI::dbWriteTable(con,'system_small2',Systemdf, row.names=FALSE)
# DBI::dbWriteTable(con,'loadingsnew_tbl',loadingsPG, row.names=FALSE, overwrite=TRUE)
# DBI::dbWriteTable(con,'nbs_device_tbl',Absdf, row.names=FALSE)

#Upload Systems From Excel
# SystemTableExcel <- read_xlsx("~/foobar/NICERExcel_Demo.xlsx", "system_small")
# Systemdf <- as.data.frame(SystemTableExcel)
# Systemdf <- Systemdf %>% drop_na(casename)
# DBI::dbWriteTable(con,'system_small2',Systemdf, row.names=FALSE)

# #Upload Systems From Excel
# SystemTableExcel <- read_xlsx("~/foobar/NICERExcelNov.xlsx", "system_tbl2")
# Systemdf <- as.data.frame(SystemTableExcel)
# Systemdf <- Systemdf %>% drop_na(casename)
# DBI::dbWriteTable(con,'system_small3',Systemdf, row.names=FALSE)
#
# SystemTableExcel <- read_xlsx("~/foobar/NICERExcel_Demo.xlsx", "system_lm")
# Systemdf <- as.data.frame(SystemTableExcel)
# Systemdf <- Systemdf %>% drop_na(CaseName)
# DBI::dbWriteTable(con,'system_lm',Systemdf, row.names=FALSE)
#
# SystemTableExcel <- read_xlsx("~/foobar/NICERExcel_Demo.xlsx", "system_lm")
# Systemdf <- as.data.frame(SystemTableExcel)
# Systemdf <- Systemdf %>% drop_na(CaseName)
# DBI::dbWriteTable(con,'system_glm',Systemdf, row.names=FALSE)
#
# SystemTableExcel <- read_xlsx("~/foobar/NICERExcel_Demo.xlsx", "system_seg")
# Systemdf <- as.data.frame(SystemTableExcel)
# Systemdf <- Systemdf %>% drop_na(CaseName)
# DBI::dbWriteTable(con,'system_seg',Systemdf, row.names=FALSE)
#
# SystemTableExcel <- read_xlsx("~/foobar/NICERExcel_Demo.xlsx", "system_CWBi")
# Systemdf <- as.data.frame(SystemTableExcel)
# Systemdf <- Systemdf %>% drop_na(CaseName)
# DBI::dbWriteTable(con,'system_small2',Systemdf, row.names=FALSE)



#browser("test")
#### DEFAULT EXCEL FILE PATH #####################################################
#excelFilePath <- "~/foobar/NICERExcel_Demo.xlsx"
excelFilePath <- "/home/rstudio/foobar/Results/NICER_Output.xlsx"

####################### CONNECT TO DATA BSED AND READ IN TABLES ##################

#Default CSV file path
csvFilePath <- "/home/rstudio/foobar/Results/NICER_Output.csv"

# Connect to the database
con <- DBI::dbConnect(drv = RPostgres::Postgres(),dbname = "NICER",  host = "db", user = "nice", password = "pass", port = 5432)
warning("Database Connected")

Systemdf <- DBI::dbReadTable(con,'system_small2', Systemdf, row.names=FALSE)
drop <- c('row_names')
Systemdf = Systemdf[,!(names(Systemdf) %in% drop)]

loadingsPG <- DBI::dbReadTable(con,'loadingsnew_tbl', loadings_tbl, row.names=FALSE)

#browser("set up")
loaddf = loadingsPG[,!(names(loadingsPG) %in% drop)]
#loaddf <- loaddf %>% drop_na(...1)
#loaddf <- loaddf %>% remove_rownames %>% column_to_rownames("...1")
loaddf <- loaddf %>% remove_rownames %>% column_to_rownames("casename")
loaddf <- loaddf[order(row.names(loaddf)), ]

############################### loadings ###########################################

AbdsfPG <- DBI::dbReadTable(con,'nbs_device_tbl', NBSDevicesTable, row.names=FALSE)
#AbdsfPG <- DBI::dbReadTable(con,'NBSDevices', NBSDevicesTable, row.names=FALSE)
Absdf = AbdsfPG[,!(names(AbdsfPG) %in% drop)]
Absdf <<- Absdf

#BiPRatioTable <- DBI::dbReadTable(con,'bip_ratio_tbl', loadings_tbl, row.names=TRUE)
#BiPRatioTable <- as.data.frame(BiPRatioTable)


########################### PLUMBER SETUP ######################################
# pr <- plumb("plumber.R")
# #pr$run(host = "0.0.0.0", port = 8004)
# pr$run(port=port, host='0.0.0.0', swagger=TRUE)

#TEST FOR MALMFORMED FIELD NAMES

loadingFlds <- colnames(loaddf)
t <- 1
#browser("test row names")
while (t < length(loadingFlds)){
  colNameTest <- loadingFlds[1]
  UTF8 <- iconv(colNameTest, "UTF-8", "ASCII", sub="A")
  if(grepl("AAA",UTF8) == TRUE){
    warning(paste0("WARNING - UTF8 Detected in loading name"))
    stop(paste0("WARNING - Error in loading"))
  }
  capTest <- x <- grepl("[A-Z]", colNameTest)
  if(capTest == TRUE){
    warning(paste0("WARNING - capital letter detected in loading name"))
    stop(paste0("WARNING - Error in loading:"))
  }
  t <- t+1
}



warning("NICER Set Up Complete")
