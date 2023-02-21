  con <- DBI::dbConnect(drv = RPostgres::Postgres(),dbname = "NICER",  host = "db", user = "sang", password = "pass", port = 5432)

  install.packages("tidyverse")
  library(tidyverse)
  
  Systemdf <- DBI::dbReadTable(con,'SystemTable', Systemdf, row.names=FALSE)
  loadingsPG <- DBI::dbReadTable(con,'loadings_tbl', loadings_tbl, row.names=FALSE)
  loaddf <- loadingsPG %>% remove_rownames %>% column_to_rownames(var="...1")
  AbdsfPG <- DBI::dbReadTable(con,'NBSDevices', NBSDevicesTable, row.names=FALSE)
  Absdf <- AbdsfPG %>% remove_rownames %>% column_to_rownames(var="nbs_device_name")
  
  BiPRatioTable <- DBI::dbReadTable(con,'BiPRatioTable_tbl', loadings_tbl, row.names=TRUE)
  BiPRatioTable <- as.data.frame(BiPRatioTable)
