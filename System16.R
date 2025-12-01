###########################################################################
###########################################################################
###                                                                     ###
### System16.R: Reads the NBS System Table and directs code flow        ###
###                                                                     ###
###########################################################################
###########################################################################


#This  code will read the NBS System table row by row and run the NBS System in the order
#specified by the casename and Outout.to columns.

#Connect to the CASE table in postgress and read each line in order,

#######################################  SOURCES ###################################
#source("System16.R")
#source("~/foobar/NICER/NICER_Main3.R")
#source("~/foobar/NICER/NICER_SetUp2.R")

source("/home/rstudio/foobar/NICER/NICER_Main3.R")
#source("/home/rstudio/foobar/NICER/NICER_SetUp2.R")  #Comment Out to run without database

############################## Report to Excel must be sourced first #############


iStoreGraphs <- function(p){

  library(ggplot2)
  browser("store graph")
  # Initialize empty list to store plots
  if (!exists("plotList", envir = .GlobalEnv)) {
    plotList <<- list()
  }

  # Append `p`
  plotList[[length(plotList) + 1]] <<- p
  # END store graphs
}

iPlotStoredGraphs <- function(){
  if (!is.null(dev.list()["RStudioGD"])) dev.off(dev.list()["RStudioGD"])
  library(ggplot2)

  # Make sure plotList exists
  if (exists("plotList", envir = .GlobalEnv) && length(plotList) > 0) {

    # Extract titles (the part after the colon ":")
    titles <- sapply(plotList, function(p) {
      fullTitle <- p$labels$title
      # Split at ":" and take the last part, trimmed
      trimws(tail(strsplit(fullTitle, ":", fixed = TRUE)[[1]], 1))
    })

    uniqueTitles <- unique(titles)  # preserves first appearance order

    # Compute YMax per title group
    YMaxByTitle <- list()
    for (t in uniqueTitles) {
      plotsGroup <- plotList[titles == t]

      # Max Y across all layers in all plots of this group
      YMax <- max(sapply(plotsGroup, function(p) {
        layers_data <- ggplot_build(p)$data
        max(sapply(layers_data, function(layer) max(layer$y, na.rm = TRUE)), na.rm = TRUE)
      }), na.rm = TRUE)

      # Round up for nice tick marks
      YMaxByTitle[[t]] <- ceiling(YMax / 10) * 10
    }

    # Optional: define number of ticks
    nTicks <- 5

    # Standardize Y axis per group and plot
    for (t in uniqueTitles) {
      plotsGroup <- plotList[titles == t]
      YMax <- YMaxByTitle[[t]]
      tickMarks <- seq(0, YMax, length.out = nTicks)

      for (i in seq_along(plotsGroup)) {
        p <- plotsGroup[[i]] + scale_y_continuous(limits = c(0, YMax), breaks = tickMarks)
        print(p)
      }
    }

  } else {
    message("No plots found in plotList.")
  }

}

iReporttoExcel <- function(dfSysTanks, tankName, tabName, excelFileName, excelFilePath) {

  #library(xlsx)
  #write.xlsx(your_dataframe, "test.xlsx", sheetName="New_Sheet", append=TRUE)
  gittest <- "test"
  #Assume Default Output location unless specified here
  #tempPath <- readline("Enter Excel File Path (or type 'd' for default:")
  tempPath <- "d"
  warning(paste("temp path is", tempPath))
  warning(paste("Proceeding with report to Excel", excelFilePath, excelFileName, tabName))
  #browser("SourceTank")
  warning(paste("excelFileName Is", excelFileName))
  warning(paste("excelFilePath Is", excelFilePath))

  if(tempPath == "d"){} else {excelFilePath <- tempPath}

  fullPathName <- paste0(excelFileName, excelFilePath)
  #fullSheetName <- paste0("Report_", tabName)


  sourceTankIndex <- which(dfSysTanks$TankCol == tankName)
  sourceTank <- dfSysTanks['loadArray'][sourceTankIndex ,1]


  tank1CaseLoadM <- sourceTank[[1]]
  writedf <- as.data.frame(tank1CaseLoadM)
  print(writedf)
  warning(writedf)

  #Write Excel file

  #write_xlsx(writedf, fullPathName, sheetName= tabName, append=TRUE) #####OLD package
  #browser("Excel")

  warning(paste("full path name is", fullPathName))
  workbookExists <- tryCatch({
    fullPathCheck <- grep("NICERExcel2", fullPathName, ignore.case = TRUE)
    z <- length(fullPathCheck)
    if(z > 0){
      fullPathName <- "/home/rstudio/foobar/Results/NICER_Output.xlsx"
      warning("full path name changed")}

    wb <- loadWorkbook(fullPathName)
    #cat("Workbook loaded successfully.\n")
    1  # Set x to 0 if there's no error
  }, error = function(err) {
    #cat("Error occurred while loading the workbook:\n")
    #cat(err$message, "\n")
    0  # Set x to 1 if an error occurs
  })

  cat("Value of workbookExists:", workbookExists, "\n")


  if(workbookExists == 0){
    #Create Workbook
    wb <- createWorkbook()
    new_workbook_path <- "/home/rstudio/foobar/Results/NICER_Output.xlsx"
    saveWorkbook(wb, new_workbook_path)
    #close(wb)
    warning(paste("Created New Workbook:", new_workbook_path, excelFileName))
    warning(paste("new workbook path is", new_workbook_path))
  }else{

    workbookExists == 0
  }




  fullPathCheck <- grep("NICERExcel2", fullPathName, ignore.case = TRUE)
  z <- length(fullPathCheck)
  if(z > 0){
    fullPathName <- "/home/rstudio/foobar/Results/NICER_Output.xlsx"
    warning("full path name changed")}
  #browser("Exce2")
  wb <- loadWorkbook(fullPathName)

  #new_workbook_path <- "/home/rstudio/foobar/Results/NICER_Output.xlsx"
  #wb <- loadWorkbook(new_workbook_path)
  addWorksheet(wb, sheetName = tabName)
  saveWorkbook(wb, fullPathName, overwrite = TRUE)
  #close(wb)

  #wb <- loadWorkbook(fullPathName)
  writeData(wb, tabName, writedf)
  #writeData(wb, tabName, 2)
  #saveWorkbook(wb, fullPathName, overwrite = TRUE)

  saveWorkbook(wb,fullPathName, overwrite = TRUE)
  #close(wb)   CLOSING CRASHES IDE, PERHAPS DUE TO UNKILLABLE OFFICE KERNEL pRESS STOP INSTEAD


  #browser("END")
  msg <- "Output Exported to Excel"
  return(msg)} #End iReporttoExcel

iReporttoGraph <- function(df, usrSystemTbl) {
 browser("graph")
 #df <- na.omit(df)
  # Load necessary library
  library(ggplot2)

  # -----------------------------
  # Step 2: Assume clean data frame 'df'
  # Last column is TotalVolume
  # -----------------------------

  # Assign row names P1, P2, ... (optional)
  rownames(df) <- paste0("P", 1:nrow(df))

  # Identify concentration columns
  conc_cols <- setdiff(names(df), "TotalVolume")
  weights <- df$TotalVolume

  # -----------------------------
  # Step 3: Compute summary statistics
  # -----------------------------

  # Weighted averages
  weighted_avg <- colSums(df[, conc_cols] * weights, na.rm = TRUE) / sum(weights, na.rm = TRUE)

  # Maximum values
    max_values <- apply(df[, conc_cols], 2, max, na.rm = TRUE)

  # Total dry weight
  total_dry_weight <- colSums(df[, conc_cols] * weights, na.rm = TRUE)

  # Combine into summary table with
  result <- data.frame(
    Loading = conc_cols,
    Weighted_Avg = weighted_avg,
    Max_Value = max_values,
    Total_Dry_Weight = total_dry_weight,
    row.names = NULL
  )

  resultStr <- paste0(usrSystemTbl, ": Results")
  print(resultStr)
  print(result)

  # -----------------------------
  # Step 4: Create separate bar graphs
  # -----------------------------

  #Get the maxmimum value - Set in Enviroment so the same can be used for later plots.
  if(!exists("YMaxWA",  envir = .GlobalEnv)){YMaxWA <- 0}
  YMaxWA1 <<- max(result$Weighted_Avg, na.rm = TRUE)
  if(YMaxWA < YMaxWA1){YMaxWA <<- YMaxWA1}
  titleStr <- paste0(usrSystemTbl, ":", "Volume Weighted Average")
  # Weighted Average
  p <- ggplot(result, aes(x = Loading, y = Weighted_Avg)) +
    geom_col(fill = "steelblue") +
    labs(title = titleStr, x = "Loading", y = "Weighted Average") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
    coord_cartesian(ylim = c(0, YMaxWA))
  print(p)
  iStoreGraphs(p)

  # Maximum Value
  #Get the maxmimum value - Set in Enviroment so the same can be used for later plots.
  if(!exists("YMaxMV",  envir = .GlobalEnv)){YMaxMV <- 0}
  YMaxMV1 <<- max(result$Max_Value, na.rm = TRUE)
  if(YMaxMV < YMaxMV1){YMaxMV <<- YMaxMV1}
  titleStr <- paste0(usrSystemTbl, ":", "Maximum Value")
  p <- ggplot(result, aes(x = Loading, y = Max_Value)) +
    geom_col(fill = "darkorange") +
    labs(title = titleStr, x = "Loading", y = "Max Value") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
    coord_cartesian(ylim = c(0, YMaxMV))
  print(p)
  iStoreGraphs(p)
  # Total Dry Weight
  #Get the maxmimum value - Set in Enviroment so the same can be used for later plots.
  if(!exists("YMaxDW",  envir = .GlobalEnv)){YMaxDW <- 0}
  YMaxDW1 <<- max(result$total_dry_weight, na.rm = TRUE)
  if(YMaxDW < YMaxDW1){YMaxDW <<- YMaxDW1}
  titleStr <- paste0(usrSystemTbl, ":", "Total Dry Weight")
  p <- ggplot(result, aes(x = Loading, y = Total_Dry_Weight)) +
    geom_col(fill = "forestgreen") +
    labs(title = titleStr, x = "Loading", y = "Total Dry Weight") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
    coord_cartesian(ylim = c(0, YMaxDW))
  print(p)
  iStoreGraphs(p)

  ###### Extra Code to print plots on standard Y Axes
  iPlotStoredGraphs()
}



############################# END REPORTTO EXCEL #################################


#Hard Coded Variables and Switches
#browser("API Test")
FlowRateIn <- 1000
FlowCapacity <- 1000

tankName <- NULL
aTank <- NULL

#Switches
recirculate <- TRUE
FirstPass <- 0
BiPRatSwitch <- FALSE
NBSDevType <- "NOT PICKED UP"

#Switch to control how effluent is stored/mixed between periods and cases
CaseIndependence <- FALSE
DeviceIndependence <- TRUE
subTankPerPeriod <- TRUE

POUR <- TRUE #True if content of tank to be release, false if not
IOSwitch <- 0 #0 for inlwo, 1 for outflow
MixSwitch <- FALSE #True if the influent is to be mixed with any existing water FALSE if to go into new subtank.
aTankPourRate <- 500  # Sets the rate at which aTank outputs back into the system. #0 switches off code #!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! Hard Coded - To be controlled from setup.


############################# Functions Calls ######################################

System16.R.SystemRun <- function(usrSystemTbl = NULL) {
  #Define Case Output Table
  # Get the index range for loadings up to FlowRate
  debug(System16.R.SystemRun)
  testRun <- 0
  browser("START")

  #############################  CHECK IF SINGLE SYSTEM OR LIST ##################
  #For unit testing
  #usrSystemTbl <- "List&system_small2;system2;system3"
  #usrSystemTbl <- "List&system_small2"
  if(is.null(usrSystemTbl)) {
    #NB cannot run list of tables through R at present

    usrSystemTbl <- "List~system_small2"
    #usrSystemTbl <- "List~system_geo1"#"List~system_small2"
  }
  if(grepl("List", usrSystemTbl, ignore.case = TRUE)) {

    #Get 1D List
    usrSystemTblList <- strsplit(usrSystemTbl, split='~')
    usrSystemTblList <- usrSystemTblList[[1]]
    usrSystemTblList <- usrSystemTblList[2]
    usrSystemTblList <- strsplit(usrSystemTblList, split=';')
    usrSystemTblList <- usrSystemTblList[[1]]
    #browser("list parse")
  } else {
    usrSystemTblList <- as.list(usrSystemTbl)
    usrSystemTblList <- usrSystemTblList[[1]]
  }



  ################################ Loop List of Systems Start #####################

  sysTabIndex <- 1
  while(sysTabIndex <= length(usrSystemTblList)){
    usrSystemTbl <- usrSystemTblList[sysTabIndex]
    #browser("Started System Loop")
    print(usrSystemTbl)                                                 # SYSTEM TABLE P!


  ############################## HARD CODE SWITCH FOR R-STUDIO ONLY ##############
    usrSystemTbl <- NULL #Comment out to use API

  tryCatch({

    if(is.null(usrSystemTbl)) {
      #CodeSection1a
      #Get User Input on the loadings table
      warning(paste("usrSystemTbl:", usrSystemTbl))
      usrSystemTbl <- readline("Enter  System table name")
    }
    else if(usrSystemTbl == "PlaceHolder"){
      #CodeSection1a
      #Get User Input on the loadings table
      usrSystemTbl <- readline("Enter  System table name")
    } else {
      usrSystemTbl <- usrSystemTbl
      #browser("name supplied")
      warning(paste0("User System Table", usrSystemTbl))
      #stop()
    }

    #browser(text = "User Enters System Table Break")
    warning(paste("usrSystemTbl:", usrSystemTbl))
    Systemdf <- DBI::dbReadTable(con,usrSystemTbl, Systemdf, row.names=FALSE)
    Systemdf <<- Systemdf[,!(names(Systemdf) %in% drop)]
    Systemdf <- Systemdf %>% drop_na(casename)
    Systemdf <<- Systemdf
    print("!!!!!!!!!!!!!!!!!!!!!!!!!!!! System df from usrSystemTbl!!!!!!!!!!!!!!!!!!!!!")
    print(Systemdf)
  }, error = function(e) {
    # Custom error handling
    message("The system table entered was not found. ", conditionMessage(e))
    message("Developer's Details: System16.R.SystemRun, CodeSection1a")
    warning(paste0("system not found (use lower case ASCII names only)", usrSystemTbl))
    stop()
    # Add any additional error handling code as needed
  })

  warning(paste("Proceeding with system", usrSystemTbl))
    print("!!!!!!!!!!!!!!!!!!!!!!!!!!!!system table name:!!!!!!!!!!!!!!!!!!!!!")
    print(usrSystemTbl)                                                 # SYSTEM TABLE P2
  #browser("loaddf")

  ######################## GEO ##################################################
  # This section adds the columns to loaddf which are after the overflow column in the
  # system table. Nomenclature assumes the origin of these is spatial data but they can be
  # any value.
  # Values are added to these columns when the relevant row in the system is processed by recognising the term
  # "_geovar_" in the CaseName.
  ###############################################################################

  #browser("geo")
  #Check if there are vars after overlow
    overflowIndex <- grep("overflow", colnames(Systemdf), ignore.case = TRUE)
    if(overflowIndex < length(Systemdf)) {
    geoColName <- colnames(Systemdf[overflowIndex + 1])
    geoColNumber <- ((length(Systemdf[1,])) - (overflowIndex))
    geoColList <-  rep(NA, geoColNumber)

  # Get all the names of the additional loadings
  geoColListIndex <- 1
    if(length(geoColName) > -1) {
      geoColLooper <- overflowIndex + 1
      geoColList <- list()
      while(geoColLooper <= length(Systemdf[1,])) {
        geoColList[geoColListIndex] <- colnames(Systemdf[geoColLooper])
        geoColListIndex <- geoColListIndex + 1
        geoColLooper <- geoColLooper + 1
      }

      browser("geocollist")
      #for each new loading
      geoColListIndex <- 1
      loaddf2 <- 0
      while(geoColListIndex <= length(geoColList)) {
  #

      #Check the field does not already exist

        fieldExists <- any(grepl((paste0("\\<",geoColList[geoColListIndex][[1]],"\\>")), colnames(loaddf)))
        if (fieldExists == FALSE) {
          #Create a blank vector
          newCol <- rep(NA, length(loaddf[,1]))
          # Insert a new loading
          loaddf2 <- add_column(loaddf, newCol, .before = "flowrate")
          #Change its name to the Geo loadings name
          names(loaddf2)[names(loaddf2) == 'newCol'] <- geoColList[geoColListIndex]
        }
        #browser("geoColListIndex")
        if(loaddf2 == 0){}else{loaddf <- loaddf2}
        geoColListIndex <- geoColListIndex + 1
        }
    }
  } #End if overlowIndex not null
  #browser("geo field added")
  ######################## End Geo ###############################################
  FlowRateColIndex <- grep("FlowRate", colnames(loaddf), ignore.case = TRUE)
  loadNames <- colnames(loaddf)
  loadNames <- loadNames[1:FlowRateColIndex-1]
  loadNames <- append(loadNames, "FlowRate")
  loadNames <- append(loadNames, "TotalVolume")
  loadNameLength <- length(loadNames)

  casenames <- colnames(loaddf)
  casenames <- append(casenames, "TotalVolume")
  casenames <- casenames[FlowRateColIndex: (length(casenames))]
  #casenames <- append(casenames,"loadings")

  loadRows <- length(rownames(loaddf))

  # tryCatch({  #Try Catch Code Section 1

  ##############################################################################
  ##### CodeSection1  START Get the maximum number of time steps #############
  ##############################################################################

  #Look at the System table to determine the maximum number of time periods

  #loop Systemdf
  systemdflooper <- 1
  systemEndTime <- 0
  longestRetentionTime <- 0


  #browser("calculate system end time")
  PeriodIndexSystemdf <- 0
  while (systemdflooper < length(Systemdf[,1])) {
  #browser("while systemdf")
    #If the row is a case


    if(grepl("^Case", Systemdf$casename[systemdflooper], ignore.case = TRUE)) { # fixed=TRUE,
      #If there is a field in Systemdf called "periods" then use this to caclculate maximum time step.
      #if(systemdflooper > 37) {browser("CASE ")}
      PeriodIndexSystemdf <- 0
      PeriodIndexSystemdf <- grep("Periods", colnames(Systemdf), ignore.case = TRUE)

      SysP <- length(PeriodIndexSystemdf)
      if(SysP == 0) {
        #There is no periods field in the System so look for the highest value in the used Cases
        PeriodIndexLoaddf <- grep("Periods", colnames(loaddf), ignore.case = TRUE)
        CaseIndex <- which(rownames(loaddf) == Systemdf$casename[systemdflooper])
        NumberofPeriodsloaddf <-  as.integer(loaddf[CaseIndex, PeriodIndexLoaddf])
        if (length(NumberofPeriodsloaddf) < 1) {NumberofPeriodsloaddf <- 1} ############### Hard Coded Default for unit testing
        if (is.na(NumberofPeriodsloaddf)) {NumberofPeriodsloaddf <- 1}  ############### Hard Coded Default for unit testing
        #replace default with time range
        #browser("timing")
        pStart <- as.numeric(Systemdf$time_start[systemdflooper])
        pStop <- as.numeric(Systemdf$end_time[systemdflooper])
        if(NumberofPeriodsloaddf < (pStop-pStart)){NumberofPeriodsloaddf <- (pStop-pStart) }

        if ((as.integer(Systemdf$time_start[systemdflooper]) + NumberofPeriodsloaddf) > systemEndTime) {systemEndTime <- (as.integer(Systemdf$time_start[systemdflooper]) + NumberofPeriodsloaddf)}



      } else {
        #There is a periods field in the System so look for the highest value once this is added tp start time
        if (! Systemdf$time_start[systemdflooper] == "NA") {
          rowEndTime <- (as.integer(Systemdf[systemdflooper, PeriodIndexSystemdf])) + as.integer(Systemdf$time_start[systemdflooper])
          if (rowEndTime > systemEndTime){systemEndTime <- rowEndTime}
        }

      }
      print("!!!!!!!!!!!!!!!!!!!!!!!!!!!!Systemdf$casename[systemdflooper]:!!!!!!!!!!!!!!!!!!!!!")
      print(Systemdf$casename[systemdflooper])                                                 # SYSTEM TABLE P3
      print("!!!!!!!!!!!!!!!!!!!!!!!!!!!!Case Index Found:!!!!!!!!!!!!!!!!!!!!!")
      print(CaseIndex)                                                 # SYSTEM TABLE P5


    } else {




      # Check of the row is an NBS and what its retentioan timxe is

      #if(grepl("Case", Systemdf$casename[systemdflooper] , fixed=TRUE)) {} else {

      if(grepl("^Tank", Systemdf$casename[systemdflooper] , ignore.case = TRUE)) {} else {#fixed=TRUE,

        if(grepl("Report", Systemdf$casename[systemdflooper], ignore.case = TRUE)) {#fixed=TRUE,

          #browser("Report")
        } else {
          #browser("RetentionTime")
          #The ron must be an NBS, so get its retention time
          NBSRetentionTimeIndex <- grep("retention_time", colnames(Absdf), ignore.case = TRUE)
          NBSRowIndex <- which(Absdf$nbs_device_id == Systemdf$nbs_device_id[systemdflooper])
          warning(paste0("NBSRowIndex:", NBSRowIndex))
          #if(NBSRowIndex == 76){8

            #browser("Abs Row Index")
          #}
          if(length(NBSRowIndex) == 0){
            warning(paste0("NBS without NBS ID"))
            stop(paste0("WARNING - NBS Without NBS ID"))
          }
          if(Absdf$retention_time[NBSRowIndex] > longestRetentionTime) { longestRetentionTime <- Absdf$retention_time[NBSRowIndex]}

        }


      }

    }


    systemdflooper <- systemdflooper + 1

    #if (systemdflooper > 196) {browser("temp")}
  }
  #browser("set end time")
  systemEndTime <- systemEndTime + as.integer(longestRetentionTime)

  systemEndTime <- systemEndTime + 1



  #browser("End of Systemdflooper")


  ##############################################################################
  ######################## END - Get the maximum number of time steps ##########
  ##############################################################################

  # }, error = function(e) {
  #   # Custom error handling
  #   message("NICER was unable to determine System End Time. Check that the System Table has a field called 'Periods', if not the field 'Period' in the case table is used. All Cases must have values one of these. Also check that any NBS in the system have a retention time", conditionMessage(e))
  #   message("Developer's Details: System14.R.SystemRun, CodeSection1")
  #   stop()
  #   # Add any additional error handling code as needed
  # })

  #End Try Catch Code Section 1 ##################################################


  #tryCatch({  #Try Catch Code Section 2

  ##############################################################################
  ##### CodeSection2  START Build the Case Output Table Template ###############
  ##############################################################################




  #loadP <- rep("P", 11)   #OLD, Hard Coded to fix number of time steps at 11 for unit testing
  #loadN <- c(1:11)
  warning(paste0("system end time:", systemEndTime))
  loadP <- rep("P", systemEndTime)
  loadN <- c(1:systemEndTime)

  rowPnames <- c(t(outer(loadP, loadN, paste, sep = "")))
  rowPnames <- rowPnames[1:systemEndTime]

  loadCols <- length(casenames)
  rnames <-rownames(loaddf)
  CaseOutPutB <- array(c(0),dim=c(loadRows, loadCols),dimnames= list(rnames, casenames)) #net loadings after 1 case of X time steps period
  CaseOutPutB <- as.data.frame(CaseOutPutB)
  #browser("myDF")
  #Cut Case Output B to the number of rows in the System
  CaseOutPutB <- CaseOutPutB[1:systemEndTime,]

  myDFSize <- loadNameLength * systemEndTime #loadRows  ONLY NOT META DATA!!!!

  #Create a dataframe with a matrix in on column
  myDF <- data.frame(i=integer(), loadArray=I(list()))
  #myDF[1:11, 'i'] <- 1


  #myDF[1:(length(CaseOutPutB)), 'i'] <- 1
  myDF[1:systemEndTime, 'i'] <- 1
  myDF[[1, 'loadArray']] <- matrix(1:myDFSize, nrow =  length(rowPnames), ncol = length(loadNames))
  colnames(myDF[[1,2]]) <- loadNames
  rownames(myDF[[1,2]]) <- rowPnames

  #Cbind CaseOutPut to myDF
  #browser("1")
  CaseOutPut <- cbind(myDF, CaseOutPutB)
  CaseOutPut[[1,2]][] <- NA #Format to read CaseOutPut CaseOutPut[[1,2]][CaseEnum,loadEnum]

  #Add ID columns and set all to Null

  #'Get a list which is same length as roas in Case TAble

  empty_vec <- rep(NA, nrow(CaseOutPut))

  #TankCol <- c("test", "test", "test","test", "test")
  #browser(text = "Tank Col Break")
  TankCol <- empty_vec
  CaseOutPut['TankCol'] <- TankCol
  dfSysTanks <- as.data.frame(CaseOutPut)  #a dataframe array of tanks which can take the output from Cases
  dfSysTanks <- dfSysTanks[NULL,]


  #Indexes
  LoadingsColName <- "NoName"


  #browser(text = "SystemSetup")

  ##############################################################################
  ##### CodeSection2  END Build the Case Output Table Template #################
  ##############################################################################


  # }, error = function(e2) {
  #   # Custom error handling
  #   message("NICER was unable to build the case output table. Check all loading names in loadings table are valid", conditionMessage(e2))
  #   message("Developer's Details: System14.R.SystemRun, CodeSection2")
  #   stop()
  #   # Add any additional error handling code as needed
  # })

  #End tryCatch codesection2

  ##############################################################################
  ##### CodeSection3  START For  each Row in the System Table  #################
  ##############################################################################

  #NB NO TRY CATCH HERE, Each if else directs to NICER_Main3 so catch errors there.

  sysRowIndex <- 1

  for (sysRowIndex in rownames(Systemdf)) {
    sysRowIndex <- as.numeric(sysRowIndex)
    iSysRow <- Systemdf[sysRowIndex,1]
    sysRowInt <- as.integer(sysRowIndex)

    reportCheck <- FALSE

    systemTypeIndex <- grep("^casename$", colnames(Systemdf), ignore.case = TRUE)
    sysRowName <- iSysRow[systemTypeIndex]
    testforCase <- grepl("^Case$", iSysRow[systemTypeIndex], ignore.case = TRUE)

    ############################################################################
    #                   XPL - RESET BETWEEN NBS                                #
    #               NB : NBS Conditions cannot be preserved between uses       #
    #       Apply all Cases to one tank in order to model re-use               #
    ############################################################################

    XPLStart <- 0
    XPLEnd <- 0

    #browser("geo fields")
    if (grepl("^CASE", sysRowName, ignore.case = TRUE)) {

      ##############################################################################
      #    ADD GEO CASES TO loaddf here ############################################
      ##############################################################################

      if (grepl("_GEO$", sysRowName, ignore.case = TRUE)) {
        #browser("geo cases 1")
      glistCount = 1

      while (glistCount <= length(geoColList)) {
        geoColName <- paste0("\\<",geoColList[glistCount][[1]],"\\>")
        #browser("geoCase")
        loadColIndex <- grep(geoColName, colnames(loaddf), ignore.case = TRUE)
        SystemColIndex <- grep(geoColName, colnames(Systemdf), ignore.case = TRUE)

       if(glistCount == 1) {loaddf[nrow(loaddf)+1,] <- NA} #Add a new row
       lastrow <- nrow(loaddf)
        x <- Systemdf[sysRowInt, SystemColIndex]
       loaddf[lastrow, loadColIndex] <- x
       y <- x
       glistCount =  glistCount + 1
      }

       rownames(loaddf)[lastrow]  <- sysRowName

      ###########     ADD VALUES TO THE GEOCASE ############

      ## Loop geocases
      glistCount = 1
      while (glistCount <= length(geoColList)) {
        #browser("geo cases 2")
        geoColName <- paste0("\\<",geoColList[glistCount][[1]],"\\>")

        loadColIndex <- grep(geoColName, colnames(loaddf), ignore.case = TRUE)
        SystemColIndex <- grep(geoColName, colnames(Systemdf), ignore.case = TRUE)

        # Check if geo col has a value for that rol
        if(is.na(Systemdf[sysRowIndex, SystemColIndex])){x <- 1}else{
            if(Systemdf[sysRowIndex, SystemColIndex] == "NA"){x <- 1} else {
              ## copy value over
            loaddf[lastrow, loadColIndex] <- Systemdf[sysRowIndex, SystemColIndex]
            }
        }
        glistCount <- glistCount + 1}
      #browser("geocases added")
      }
      ######  END ADD GEO_CASES

      x <- 1
      # IF the  row is a case,
      # Grep the row in the loadings DF by CASE NAME. From this get CaseEnum based on its row index.
      sysRowName <- paste("^", sysRowName, "$", sep= "")
      CaseEnum <- grep(sysRowName, rownames(loaddf), perl = TRUE, ignore.case = TRUE)
      #if (CaseEnum == -1) {browser("CaseEnum")}
        #browser("CaseEnum1")
      if(length(CaseEnum)< 1){
        CaseEnum <- -1
        browser("CaseEnum")
      }

      PeriodIndexSystemdf <- 0
      PeriodIndexSystemdf <- grep("Periods", colnames(Systemdf), ignore.case = TRUE)
      TimeStartIndexSystemdf <- grep("time_start", colnames(Systemdf), ignore.case = TRUE)

      PeriodIndexLoaddf <- grep("Period", colnames(loaddf), ignore.case = TRUE)
      TimeStart <- as.integer(Systemdf[sysRowIndex, TimeStartIndexSystemdf])
      SystemdfTimeStop <- as.integer(Systemdf$end_time[sysRowIndex])
      #browser("periods")
      SysP <- length(PeriodIndexSystemdf)
      if(SysP == 0) {NumberofPeriodsloaddf <-  as.integer(loaddf[CaseEnum, PeriodIndexLoaddf])
        if(is.na(NumberofPeriodsloaddf)) {NumberofPeriodsloaddf <- (SystemdfTimeStop - TimeStart)
        } else if (NumberofPeriodsloaddf < (SystemdfTimeStop - TimeStart)){
            NumberofPeriodsloaddf <- (SystemdfTimeStop - TimeStart)}
      } else {
        NumberofPeriodsloaddf <-  as.integer(Systemdf[sysRowInt, PeriodIndexSystemdf])
      }

      #NumberofPeriodsloaddf <-  as.integer(loaddf[CaseEnum, PeriodIndexLoaddf])
      Systemdf[sysRowInt, PeriodIndexSystemdf] <- NumberofPeriodsloaddf

      TimeStop <- TimeStart + NumberofPeriodsloaddf
      TimeStep <- TimeStart
      #TimeStep <- 1

      while (TimeStep <= TimeStop ) { #- TimeStart removed as TimeStep not fixed to 1

        #Call CaseHandeler,
        #browser(text = "time step")
        #debug(NICE.Main3.CaseHandler)
        #if (TimeStep > 1) {dfSysTanks <- CaseOut} #rbind(df1, df2)

        warning(paste("Proceeding with Timestep", TimeStep))
        if(exists("CaseEnum") == FALSE) {
          CaseEnum <- -1
          #browser("NO CASE")
        }

        CaseOut <- NICE.Main3.CaseHandler(CaseEnum, TimeStart, TimeStep, dfSysTanks, CaseOutPut, loaddf, Absdf, sysRowInt, Systemdf)
        #browser("CaseOut")
        dfSysTanks <- CaseOut
        testRun <- "CaseOut"
        print("!!!!!!!!!!!!!!!!!!!!!!!!!!!!Case Out:!!!!!!!!!!!!!!!!!!!!!")
        print(CaseOut)                                                 # SYSTEM TABLE P5

        #browser(text = "time step done")

        #Remainder <- -1
        FirstPass <- 0

        #CaseOutPut [CaseEnum, 5] <- CaseEnum

        FirstPass <- 1
        TimeStep = TimeStep + 1
        #XPL Within one CASE: the XPL cannot be independent, the device always starts from the state of the previous period.
        #To reset device state use a new CASE.

      }

      #Out put from the NBSDevice is MIXED into the tank in THE APPROPRIATE TIME UNIT

      #Update all tanks
      ## Update iTank
      ## Update overflow tank
      ## Update discharge tank



    } else if  (grepl("^TANK", sysRowName, ignore.case = TRUE)) {

      # IF Output to is another tank
      #Get the NBS Device
      #browser(text = "Get NBS Device for Tank")


      NBSDeviceNameIndex <- grep("output_to", colnames(Systemdf), ignore.case = TRUE)
      NBSDeviceName <- Systemdf[sysRowIndex, NBSDeviceNameIndex] #Get the Name of the NBS which should receive the effluent
      #NBSDevice = subset(Absdf, nbs_device_id == NBSDeviceName) #Subset the NBSDevdf to only the NBS Device tp be used.
      NBSDeviceIndex <- which(Absdf$nbs_device_id == NBSDeviceName)


      if (grepl("^TANK", NBSDeviceName, ignore.case = TRUE)) { # Just Mix the tanks
        warning(paste("Proceeding with Tank", NBSDeviceName))

        sourceTankName <- sysRowName
        targetTankName <- Systemdf[sysRowIndex, NBSDeviceNameIndex]
        print("!!!!!!!!!!!!!!!! targetTankName System 16 line 698 !!!!!!!!!!!!!!!!")
        print(targetTankName)
        #if(targetTankName == "Tank_Pair48_worst") {browser("target Tank")}
        # factor in link time between tanks

        linkTimeIndex <- grep("^link_time$", colnames(Systemdf), ignore.case = TRUE)
        timelag <- as.numeric(Absdf[NBSDeviceIndex, linkTimeIndex])
        #browser("tank mix")
        timelag <- 0 # !!!!!!!!!!!!!!!!!!!!! Hard Coded Temp Var for unit testing now replaced by link time
        TankMixOut <- Nice.Main3.TankMixer(sourceTankName, targetTankName, dfSysTanks, timelag)
        dfSysTanks <- TankMixOut
        # Loopd through tank 1 to provide loadings INTO tank 2




        #browser("Tank  Mixing Complete")


      } else if (grepl("^Report", NBSDeviceName, ignore.case = TRUE)) {
        #report only the contents of this tank
        #browser("report1")
        warning(paste("Proceeding with report for", NBSDeviceName))
        printRowIndex <- which(dfSysTanks$TankCol == sysRowName)
        print(dfSysTanks[printRowIndex,])
        print(dfSysTanks['loadArray'][printRowIndex,1])
      }


      else { #ASSUME OUITPUT TO AN NBS

        #Find the NBS Device ID from the DeviceName
        #browser("to NBS")
        warning(paste("Proceeding with NBS", NBSDeviceName))
        #if(NBSDeviceName == "Physical_Filtration_Coconut") {
          #browser("Proceeding with NBS")
        #}
        temp <- NBSDeviceName
        if(temp == "Case_Geo") {
          #browser("test")
        }

        SystemdfDeviceNameIndex <- which(grepl(NBSDeviceName, Systemdf$casename, ignore.case = TRUE, fixed = TRUE))[1]
        if(length(SystemdfDeviceNameIndex) > 1){SystemdfDeviceNameIndex <- SystemdfDeviceNameIndex[1]}
        NBSDeviceName <- Systemdf$nbs_device_id[SystemdfDeviceNameIndex]
        NBSDeviceIndex <- which(Absdf$nbs_device_id == NBSDeviceName)
        if(length(NBSDeviceIndex) > 1){NBSDeviceIndex <- NBSDeviceIndex[1]}


        #Else Assume its an NBS Unit


        ## PRocess a Tank into the NBS and and overflow tank ########################
        #browser("run Tank")
        #FIND THE TANK IN DF SYSTEM TANKS
        CaseTankColIndex <- grep("^TankCol$", colnames(dfSysTanks), ignore.case = TRUE)
        CaseTank = subset(dfSysTanks, TankCol == sysRowName)
        SysTankCaseIndex <- which(dfSysTanks$TankCol == sysRowName)
        if(length(SysTankCaseIndex) < 1){ browser("No Case Tank")}
        #Get the loadings
        CaseLoad <- CaseTank['loadArray'][1,1]

        ############################### PRINT TANK VARS FOR PL DEBUG
        #browser("Print Case Load Now")
        #print("!!!!!!!!!!!!!!!!!!!!!!!!!!!!sysRowName:!!!!!!!!!!!!!!!!!!!!!")
        #print(sysRowName)
        #print("!!!!!!!!!!!!!!!!!!!!!!!!!SysTankCaseIndex:!!!!!!!!!!!!!!!!!!!!")
        #print(SysTankCaseIndex)
        #print("!!!!!!!!!!!!!!!!!!!!!!!!!!!CaseLoad Array!!!!!!!!!!!!!!!!!!!!!!")
        #print(CaseLoad)
        ############################### END VARS FOR PL DEBUG

        # #Get the NBS Device
        # #browser(text = "Get NBS Device for Tank")
        # NBSDeviceNameIndex <- grep("output_to", colnames(Systemdf))
        # NBSDeviceName <- Systemdf[sysRowIndex, NBSDeviceNameIndex] #Get the Name of the NBS which should receive the effluent
        # ##NBSDevice = subset(Absdf, nbs_device_id == NBSDeviceName) #Subset the NBSDevdf to only the NBS Device tp be used.
        # NBSDeviceIndex <- which(Absdf$nbs_device_id == NBSDeviceName)

        NBSDeviceOutputTo <- Systemdf$overflow[SystemdfDeviceNameIndex ]  #RULE NBS MUST be the next row to the input Tank.
        NBSSystemdfIndex <- sysRowInt+1

        TimeStop <- TimeStart + NumberofPeriodsloaddf
        TimeStep <- 1

        while (TimeStep <= TimeStop){# - TimeStart) {

          # CALL Main TANK HANDLER
          #debug(NICE.Main3.CaseHandler)
          #if (TimeStep > 1) {dfSysTanks <- CaseOut} #rbind(df1, df2)
          #browser("TimeStep Loop")
          x <- 1
          #tankNameIndex <- which(Systemdf$casename == Systemdf$output_to[sysRowInt])
          #tankName2 <- Systemdf$output_to[tankNameIndex]

          tankName2 <- Systemdf$casename[SystemdfDeviceNameIndex]

          print("!!!!!!!!!!!!!!!!!!!!!!!!!!!NBS Device Index!!!!!!!!!!!!!!!!!!!!!!")
          print(NBSDeviceIndex)
          #if(NBSDeviceIndex == 76) {browser("LGW1")}
          if(is.list(NBSDeviceOutputTo)) {browser(" list")}
          NBSCalcOutList <- NICE.Main3.NBSImpactCalc(CaseLoad, TimeStart, TimeStep, NBSDeviceIndex, Absdf, Systemdf, dfSysTanks, CaseOutPut, NBSDeviceOutputTo,NBSSystemdfIndex,  SysTankCaseIndex, tankName2)
          #CaseOut <- NICE.Main3.CaseHandler(CaseEnum, TimeStart, TimeStep, dfSysTanks, CaseOutPut, loadsf, Absdf)
          if(TimeStep == 1){
            #browser("ts 1")
          }
          #browser('NBS Calculation Returned')
          #if(temp == "Physical_Filtration_Coconut") {
          #  browser("device name")
          #}
          dfSysOut <- NBSCalcOutList[[1]]
          dfSysTanks <- dfSysOut
          CaseOut <- NBSCalcOutList[[2]]

          #Preserve resultsfrom last time step
          if(is.list(CaseOut)){CaseLoad <- CaseOut[[1]]} else {CaseLoad <- CaseOut}



          #browser(text = "NBS time step done")

          #Apply any time delay in piping between devices
          #look ahead for devices and get their time units
          #Apply any aggregations to smallest of the next steps time units.

          FirstPass <- 1
          TimeStep = TimeStep + 1
          #if(TimeStep == 4){browser("TimeStep")}
        }

        NBSRetentionFldIndex <- grep("^retention_time$", colnames(Absdf), ignore.case = TRUE)

        NBSRetentionTime <- as.numeric(Absdf[NBSDeviceIndex, NBSRetentionFldIndex])
        #Move the water by the retention time
        #CaseOutCounter <- length(CaseOut[,1])  # USE TIME STEP to avoid last rows being over overwrited by empty rows
        CaseOutCounter <- TimeStep
        CaseOutCounter <- CaseOutCounter - NBSRetentionTime
        #Iterate backwards through CaseOut moving everything by retention time.
        while(CaseOutCounter > 0) {

          CaseOut[CaseOutCounter+NBSRetentionTime,] <- CaseOut[CaseOutCounter,]
          CaseOut[CaseOutCounter,] <- 0
          CaseOutCounter <- CaseOutCounter -1
          #ADD LINK TIME HERE
        }

        #browser("retention time new")

        #Get the name of the output tank.
        #browser('NBS Completed, Writing Output Tank ')
        Load1 <- 0
        Vol1 <- 0
        LoadEnum <- 1
        #browser("Update dfSystanks from NBS")
        #tankNameIndex <- which(Systemdf$casename == Systemdf$output_to[sysRowInt])
        #tankName <- Systemdf$output_to[tankNameIndex]

        #GET THE OUTPUT TANK FROM THE NEXT ROW
        tankName <- Systemdf$output_to[sysRowInt+1]
        print("!!!!!!!!!!!!!!!! System16 line 855 !!!!!!!!!!!!!!!!")
        print(tankName )

        tankReport <<- tankName
        dfSysTanksNBSOUT <- iTank(tankName, CaseOutPut, CaseEnum, MixSwitch, IOSwitch, dfSysTanks, Load1, Vol1, TimeStep, LoadEnum)
        dfSysTanks <- dfSysTanksNBSOUT
        #Get Row in dfSy
        dfSysTanksIndex <- which(dfSysTanks$TankCol == tankName)

        #################### Retention Phase #########################################

        CaseList <- list(CaseLoad)
        CaseList <- as.list(CaseList)
        dfSysTanks[dfSysTanksIndex,2][[1]] <- CaseList



        #Swap Loading Array in dfSystanks for CaseLoad

        #replace the array in the tank with CaseLoad
        #SysTankCaseIndex <- which(dfSysTanks$TankCol == sysRowName)
        #dfSysTanks['loadArray'][SysTankCaseIndex,1]

        #


      TestRun <- "NBSOut"
      } # SEND TO NBS


    } else {
      #go to next row
      #Else the it must be an NBS Unit, skip to next row.
      x <- 2

    }
    #browser("temp")
    NBSDeviceNameIndex <- grep("output_to", colnames(Systemdf), ignore.case = TRUE)
    NBSDeviceName <- Systemdf$output_to[sysRowIndex]

    #browser("Test1")
    TestTankdf <- as.data.frame(dfSysTanks['loadArray'][1 ,1])  ### TEST!!!!!


    #############################################################################
    ###################### Print Results to Console #############################
    #############################################################################

    #if (Systemdf[sysRowIndex,NBSDeviceNameIndex] == "ReportAll")
    #browser("ReportAll")
    warning(paste("ReportAll..."))
    if (grepl("^ReportAll", Systemdf[sysRowIndex,1], ignore.case = TRUE))
    {
      browser("temp")
      warning(paste("Proceeding with ReportAll"))
      messageStr <- "NICER Complete on System New: "
      messageStrAll <- paste(messageStr, usrSystemTbl)
      print(messageStrAll)
      for (sysRowIndexPrint in rownames(Systemdf)) {
        #browser("report3")
        sysRowPrintInt <- as.integer(sysRowIndexPrint)

        print(dfSysTanks$TankCol[sysRowPrintInt])
        print(dfSysTanks['loadArray'][sysRowPrintInt,1])




      }


      #######################################################################
      ###################### EXPORT REPORT ##################################
      #######################################################################

      msg <- messageStrAll

      browser("report")
      ReportNameStart <- "System_Discharge_"
      ReportNameAll <- paste0(ReportNameStart, usrSystemTbl)

      excelFileName <- ""
      tabName <- ReportNameAll
      if (grepl("Excel", Systemdf[sysRowIndex,NBSDeviceNameIndex], ignore.case = TRUE)){
        #browser("to Excel")
        msg <- iReporttoExcel(dfSysTanks, "Tank_Discharge", tabName, excelFileName, excelFilePath)
        warning(paste("Reported to Excel", NBSDeviceName))
      }
      browser("graphs")

      ##############################################################################
      ################ GRAPH RESULTS ###############################################
      ##############################################################################
      browser("Graph")
      x <- dfSysTanks[[2]]
      x <- dfSysTanks[[2]][1]
      x <- x[[1]]

      df <- as.data.frame(x)
      df <- as.data.frame(x[1:9,])
      df.output.per.time.step <- df
      view(df.output.per.time.step)
      iReporttoGraph(df, usrSystemTbl)

      ################ END GRAPH RESULTS ############################################




    #print(iSysRow)
    }

    #############################################################################
    ########################### FULL SYSTEM CSV (GIS) EXPORT ####################
    #############################################################################

    if (grepl("ExportToGIS", Systemdf[sysRowIndex,1], ignore.case = TRUE))
    {
      #browser("CSV")
      warning(paste("Proceeding with Export of Full System CSV for GIS"))
      messageStr <- "NICER Complete on System: "
      messageStrAll <- paste(messageStr, usrSystemTbl)
      print(messageStrAll)



      for (sysRowIndexPrint in rownames(Systemdf)) {
        browser("report3")

        if (as.integer(sysRowIndexPrint) < 2) {
          #Append
          #Create a new data frame for export

          tankName <- Systemdf$output_to[1]
          sourceTankIndex <- which(dfSysTanks$TankCol == tankName)
          sourceTank <- dfSysTanks['loadArray'][sourceTankIndex ,1]
          tank1CaseLoadM <- sourceTank[[1]]


          dfCSV <- as.data.frame(tank1CaseLoadM)
          dfCSV <- cbind(TankID = tankName, dfCSV)

        }
        else {

          #browser("CSV")
          tankName <- Systemdf$output_to[(as.integer(sysRowIndexPrint))]

          if (grepl("Tank", tankName, ignore.case = TRUE)){

            sourceTankIndex <- which(dfSysTanks$TankCol == tankName)
            sourceTank <- dfSysTanks['loadArray'][sourceTankIndex ,1]
            tank1CaseLoadM <- sourceTank[[1]]

            dftemp <- as.data.frame(tank1CaseLoadM)
            dftemp <- cbind(TankID = tankName, dftemp)

            dfCSV <- rbind(dfCSV, dftemp)


            }




        }

      }


      library(data.table)

      #Assume Default Output location unless specified here
      #csvFileName <- "NICER.csv"
      csvFileName <- ""
      #tempPath <- readline("Enter CSV File Path including ".csv" (or type 'd' for default:")
      tempPath <- "d"

      warning(paste("Proceeding with export to", csvFilePath, csvFileName, tabName))
      #browser("CSV Export")
      if(tempPath == "d"){} else {excelFilePath <- tempPath}

      fullPathName <- paste0(csvFilePath, csvFileName)
      fwrite(dfCSV, fullPathName)

      #print(iSysRow)
    }

    ########################### END FULL SYSTEM CSV EXPORT ######################
if(sysRowIndex == length(Systemdf[,1])){
  browser("End")
}

  SysRowIndex <- 0



  ###############################################################################
  ##### CodeSection3  END For  each Row in the System Table  ####################
  ###############################################################################


  }


  sysTabIndex <- sysTabIndex + 1
  usrSystemTbl <- usrSystemTblList[sysTabIndex]
  }
################################### Loop systems End ############################

return(msg)



######################  Functions #################################################

#System16.R.SystemRun()  # For calling function from source Excel #

  #END of functions

}#triggered by source on save. Runs NICER.

System16.R.SystemRun()  # For calling function from RStudio #


