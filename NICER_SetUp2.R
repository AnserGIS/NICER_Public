############  DEPENDENCIES ######################################################
# install.packages("tidyverse")
# install.packages("dplyr")
# install.packages("textshape")
# install.packages("tidyverse")
# install.packages("tibble")
# install.packages("openxlsx2")
# install.packages("segmented")
# install.packages("Lm")
# install.packages("readxl")
#install.packages("plumber")

#################  lIBRARIES ####################################################
# # #
# library(tidyverse)
# library(segmented)
# library(dplyr)
# library(textshape)
# library(tibble)
# library(readxl)
# library(write.xlsx)

##################  READ EXCEL FILES INTO R STUDIO ##############################

# NBSDevExcelDevices <- read_xlsx("~/foobar/NICERExcel_Demo.xlsx", "nbs_units_tbl")
# NBSDevExcelloadings <- read_xlsx("~/foobar/NICERExcel_Demo.xlsx", "loadingsnew_tbl")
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

# DBI::dbWriteTable(con,'bip_ratio_tbl',BiPRatioTable, row.names=FALSE)
# DBI::dbWriteTable(con,'system_CWBi',Systemdf, row.names=FALSE)
# DBI::dbWriteTable(con,'loadingsnew_tbl',loaddf, row.names=FALSE)
# DBI::dbWriteTable(con,'nbs_device_tbl',Absdf, row.names=FALSE)

#Upload Systems From Excel
# SystemTableExcel <- read_xlsx("~/foobar/NICERExcel_Demo.xlsx", "system_small")
# Systemdf <- as.data.frame(SystemTableExcel)
# Systemdf <- Systemdf %>% drop_na(CaseName)
# DBI::dbWriteTable(con,'system_small',Systemdf, row.names=FALSE)

# #Upload Systems From Excel
# SystemTableExcel <- read_xlsx("~/foobar/NICERExcel_Demo.xlsx", "system_large")
# Systemdf <- as.data.frame(SystemTableExcel)
# Systemdf <- Systemdf %>% drop_na(CaseName)
# DBI::dbWriteTable(con,'system_large',Systemdf, row.names=FALSE)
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
# DBI::dbWriteTable(con,'system_CWBi',Systemdf, row.names=FALSE)


#### DEFAULT EXCEL FILE PATH #####################################################
excelFilePath <- "~/foobar/NICERExcel_Demo.xlsx"


####################### CONNECT TO DATA BSED AND READ IN TABLES ##################

con <- DBI::dbConnect(drv = RPostgres::Postgres(),dbname = "NICER",  host = "db", user = "sang", password = "pass", port = 5432)


Systemdf <- DBI::dbReadTable(con,'system_CWBi', Systemdf, row.names=FALSE)
drop <- c('row_names')
Systemdf = Systemdf[,!(names(Systemdf) %in% drop)]

loadingsPG <- DBI::dbReadTable(con,'loadingsnew_tbl', loadings_tbl, row.names=FALSE)

#browser("set up")
loaddf = loadingsPG[,!(names(loadingsPG) %in% drop)]
loaddf <- loaddf %>% drop_na(...1)
loaddf <- loaddf %>% remove_rownames %>% column_to_rownames("...1")
loaddf <- loaddf[order(row.names(loaddf)), ]

AbdsfPG <- DBI::dbReadTable(con,'nbs_device_tbl', NBSDevicesTable, row.names=FALSE)
#AbdsfPG <- DBI::dbReadTable(con,'NBSDevices', NBSDevicesTable, row.names=FALSE)
Absdf = AbdsfPG[,!(names(AbdsfPG) %in% drop)]
Absdf <<- Absdf

#BiPRatioTable <- DBI::dbReadTable(con,'bip_ratio_tbl', loadings_tbl, row.names=TRUE)
#BiPRatioTable <- as.data.frame(BiPRatioTable)



