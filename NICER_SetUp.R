  con <- DBI::dbConnect(drv = RPostgres::Postgres(),dbname = "NICER",  host = "db", user = "sang", password = "pass", port = 5432)

  install.packages("tidyverse")
  library(tidyverse)
  
  Systemdf <- DBI::dbReadTable(con,'SystemTable', Systemdf, row.names=FALSE)
  drop <- c('row_names')
  Systemdf = Systemdf[,!(names(Systemdf) %in% drop)]
  
  loadingsPG <- DBI::dbReadTable(con,'loadings_tbl', loadings_tbl, row.names=FALSE)
  loaddf = loadingsPG[,!(names(loadingsPG) %in% drop)]

  loaddf <- loadingsPG %>% remove_rownames %>% column_to_rownames(var="...1")
  
  AbdsfPG <- DBI::dbReadTable(con,'NBSDevices', NBSDevicesTable, row.names=FALSE)
  Absdf = AbdsfPG[,!(names(AbdsfPG) %in% drop)]
  
  BiPRatioTable <- DBI::dbReadTable(con,'BiPRatioTable_tbl', loadings_tbl, row.names=TRUE)
  BiPRatioTable <- as.data.frame(BiPRatioTable)
