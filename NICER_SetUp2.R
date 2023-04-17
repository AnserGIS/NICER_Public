  con <- DBI::dbConnect(drv = RPostgres::Postgres(),dbname = "NICER",  host = "db", user = "sang", password = "pass", port = 5432)

  #install.packages("tidyverse")
  #install.packages("dplyr")
  #install.packages("textshape")
  #install.packages("tidyverse")
  #install.packages("tibble")
  library(tidyverse)
  library(dplyr)
  #library(textshape)
  library(tibble)

  # library(readxl)
  # NBSDevExcelDevices <- read_xlsx("~/foobar/NICERExcel.xlsx", "nbs_devices_tbl")
  # NBSDevExcelloadings <- read_xlsx("~/foobar/NICERExcel.xlsx", "loadings_tbl")
  # SystemTableExcel <- read_xlsx("~/foobar/NICERExcel.xlsx", "System_tbl")
  # Systemdf <- as.data.frame(SystemTableExcel)
  #
  # NBSDevdf <- as.data.frame(NBSDevExcelDevices)
  # BiPExcel <- read_xlsx("~/foobar/NICERExcel.xlsx", "BiPRatioTable_tbl")
  # BiPRatioTable <- as.data.frame(BiPExcel)
  # DBI::dbWriteTable(con,'BiPRatioTable_tbl',BiPRatioTable, row.names=FALSE)
  #
  # Absdf <- as.data.frame(NBSDevExcelDevices)
  # loaddf <- as.data.frame(NBSDevExcelloadings)


  Systemdf <- DBI::dbReadTable(con,'SystemTable', Systemdf, row.names=FALSE)
  drop <- c('row_names')
  Systemdf = Systemdf[,!(names(Systemdf) %in% drop)]

  loadingsPG <- DBI::dbReadTable(con,'loadingsnew_tbl', loadings_tbl, row.names=FALSE)
  loaddf = loadingsPG[,!(names(loadingsPG) %in% drop)]
  loaddf <- loadingsPG %>% remove_rownames %>% column_to_rownames(var="...1")

  AbdsfPG <- DBI::dbReadTable(con,'NBSDevices', NBSDevicesTable, row.names=FALSE)
  Absdf = AbdsfPG[,!(names(AbdsfPG) %in% drop)]

  BiPRatioTable <- DBI::dbReadTable(con,'BiPRatioTable_tbl', loadings_tbl, row.names=TRUE)
  BiPRatioTable <- as.data.frame(BiPRatioTable)
