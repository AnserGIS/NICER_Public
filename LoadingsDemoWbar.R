############################################################################
############################################################################
### LoadingsDemoWbar.R builds NBS System tables programatically          ###
###                                                                      ###
### EXAMPLE CODE!!Uses RStudio Environment  variables an  hard coded     ###
### variables! (i.e. as if commands entered via console)                 ###
############################################################################
############################################################################
iNewSystem <- function(){



  #Create a new system bycopying Systemdf

  new_system <<- Systemdf[0, ]

  #create a new Case row
  #browser("new system")
  new_row <- data.frame(
    casename      = "Case0Background",
    nbs_device_id = "",
    time_start    = "1",
    end_time      = "2",
    link_time     = 0,
    output_to     = "Tank_Discharge",
    overflow     = "",
    stringsAsFactors = FALSE
  )
  #browser("new system")
  # Append the Case row to the new system
  new_system <<- rbind(new_system, new_row)
  return(new_system)

} #Creates a blank system template

############### SET BASIC LOADING PATTERN FOR DIFFERENT TYPES OF HOUSE ###########

iHousehold_Single_7Day <- function(nExamples) {

###################### Create a baseload case with flowrate for single person household #####
  # Assume new_case is a one-row data frame with a column 'casename'
  case_name_to_add <- "Case_Domestic_UK_Single"

  # Check if the row already exists in loaddf
  if (!case_name_to_add %in% loaddf$casename) {
    #!!!!!!!!!!!!!!!!!! ONLY DO THIS IF THE CASE DOES NOT EXIST !!!!!!!!!!!!!!!!!!

      #browser("add case")
      #Copy the Case for the baseload
      new_case <- loaddf["Case_Domestic_UK", , drop = FALSE]

      #Append a new row with this case
      loaddf <<- rbind(loaddf, "Case_Domestic_UK_Single" = new_case)

      #Add the new FlowRate for the type of household
      loaddf["Case_Domestic_UK_Single", "flowrate"] <- (52 / 12)

      #Set the id
      max_id <- max(loaddf$id, na.rm = TRUE)
      max_id <- max_id + 1
      loaddf["Case_Domestic_UK_Single", "id"] <- max_id

      #Set the Case name
      loaddf["Case_Domestic_UK_Single", "BookEndRef"] <- "Case_Domestic_UK_Single"



      ## !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
  } else {
    message("Row already exists, not appending.")
  }

#

################## This function creates a tank with 7 time points (days) ##########
################## Create 7 Days with a base load ################################
  #browser("n examples")
  n <- 1L

    #browser("n examples")
    while (n <= nExamples) {

      #create a new Case row
      caseNameIn <- paste0("Case_Domestic_UK")
      if(nExamples == 1){caseNameOut <- paste0("Tank_", caseNameIn,"_Single", WBAR)} else {
        caseNameOut <- paste0("Tank_", caseNameIn,"_Single",n, WBAR)
      }

      new_row <- data.frame(
        casename      = caseNameIn,
        nbs_device_id = "",
        time_start    = 1,
        end_time      = 8,
        link_time     = 0,
        output_to     = caseNameOut,
        overflow     = "",
        stringsAsFactors = FALSE
      )

      # Append the Case row to the new system
      new_system <<- rbind(new_system, new_row)
      if(is.numeric(n)){n <- n+1}

      #Add Showers
      MaxDays <- 8
      MinDays <- 1
      MaxShowersTaken <- 5
      iHousehold_AddShower(MaxDays,MinDays,MaxShowersTaken,caseNameOut)

      # Add Laundry
      MaxDays <- 8
      MinDays <- 1
      MaxLaundryDays <- 2
      iHousehold_AddLaundry(MaxDays,MinDays,MaxLaundryDays,caseNameOut)
    } # End nExamples

}

iHousehold_family_7Day <- function(nExamples) {

  ###################### Create a baseload case with flowrate for single person household #####
  # Assume new_case is a one-row data frame with a column 'casename'
  case_name_to_add <- "Case_Domestic_UK_family4"

  # Check if the row already exists in loaddf
  if (!case_name_to_add %in% loaddf$casename) {
    # Append new_case to loaddf
    #!!!!!!!!!!!!!!!!!! ONLY DO THIS IF THE CASE DOES NOT EXIST !!!!!!!!!!!!!!!!!!!!

    #Copy the Case for the baseload
    new_case <- loaddf["Case_Domestic_UK", , drop = FALSE]

    #Temporarily Append a new row with this case
    loaddf <<- rbind(loaddf, "Case_Domestic_UK_family4" = new_case)
    #browser("family 4 add load df")
    #Add the new FlowRate for the type of household
    loaddf["Case_Domestic_UK_family4", "flowrate"] <<- (306 / 12)
    #Set the id
    max_id <- max(loaddf$id, na.rm = TRUE)
    max_id <- max_id + 1
    loaddf["Case_Domestic_UK_family4", "id"] <<- max_id

    #Set the Case name
    loaddf["Case_Domestic_UK_Single", "BookEndRef"] <<- "Case_Domestic_UK_family4"



    ## !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

  } else {
    message("Row already exists, not appending.")
  }


  ################## This function creates a set of seven different tanks ##########
  ################## Create 7 Days with a base load ################################
  #browser("n examples")
  n <- 1L

  while (n <= nExamples) {

    #create a new Case row
    caseNameIn <- paste0("Case_Domestic_UK_family4")
    if(nExamples == 1){caseNameOut <- paste0("Tank_", caseNameIn, WBAR)} else {
      caseNameOut <- paste0("Tank_", caseNameIn, n, WBAR)
    }

  #create a new Case row
  new_row <- data.frame(
    casename      = caseNameIn,
    nbs_device_id = "",
    time_start    = 1,
    end_time      = 8,
    link_time     = 0,
    output_to     = caseNameOut,
    overflow     = "",
    stringsAsFactors = FALSE
  )

  # Append the Case row to the new system
  new_system <<- rbind(new_system, new_row)
  if(is.numeric(n)){n <- n+1}
  #Add Showers
  MaxDays <- 8
  MinDays <- 1
  MaxShowersTaken <- 7
  iHousehold_AddShower(MaxDays,MinDays,MaxShowersTaken,caseNameOut)
  # Add Laundry
  MaxDays <- 8
  MinDays <- 1
  MaxLaundryDays <- 4
  iHousehold_AddLaundry(MaxDays,MinDays,MaxLaundryDays,caseNameOut)
  }#End n Examples
}

iHousehold_shared4_7Day <- function(nExamples) {

  ###################### Create a baseload case with flowrate for single person household #####
  # Assume new_case is a one-row data frame with a column 'casename'
  case_name_to_add <- "Case_Domestic_UK_Shared4"

  # Check if the row already exists in loaddf
  if (!case_name_to_add %in% loaddf$casename) {
    # Append new_case to loaddf
    #!!!!!!!!!!!!!!!!!! ONLY DO THIS IF THE CASE DOES NOT EXIST !!!!!!!!!!!!!!!!!!!!

    #Copy the Case for the baseload
    new_case <- loaddf["Case_Domestic_UK", , drop = FALSE]

    #Append a new row with this case
    loaddf <<- rbind(loaddf, "Case_Domestic_UK_Shared4" = new_case)

    #Add the new FlowRate for the type of household
    loaddf["Case_Domestic_UK_Shared4", "flowrate"] <<-
      (400 / 12)
    #Set the id
    max_id <- max(loaddf$id, na.rm = TRUE)
    max_id <- max_id + 1
    loaddf["Case_Domestic_UK_Shared4", "id"] <<- max_id

    #Set the Case name
    loaddf["Case_Domestic_UK_Shared4", "BookEndRef"] <<- "Case_Domestic_UK_Shared4"


  } else {
    message("Row already exists, not appending.")
  }


  ################## This function creates a set of seven different tanks ##########
  ################## Create 7 Days with a base load ################################

  #browser("n examples")
  n <- 1L
  #browser("n examples shared 4")

  while (n <= nExamples){

    #create a new Case row
    caseNameIn <- paste0("Case_Domestic_UK_Shared4")
    if(nExamples == 1){caseNameOut <- paste0("Tank_", caseNameIn, WBAR)} else {
      caseNameOut <- paste0("Tank_", caseNameIn, n, WBAR)
    }

    #create a new Case row
    new_row <- data.frame(
      casename      = caseNameIn,
      nbs_device_id = "",
      time_start    = 1,
      end_time      = 8,
      link_time     = 0,
      output_to     = caseNameOut,
      overflow     = "",
      stringsAsFactors = FALSE
    )

  # Append the Case row to the new system
  new_system <<- rbind(new_system, new_row)
  if(is.numeric(n)){n <- n+1}
  #Add Showers
  MaxDays <- 8
  MinDays <- 1
  MaxShowersTaken <- 7
  iHousehold_AddShower(MaxDays,MinDays,MaxShowersTaken,caseNameOut)
  # Add Laundry
  MaxDays <- 8
  MinDays <- 1
  MaxLaundryDays <- 7
  iHousehold_AddLaundry(MaxDays,MinDays,MaxLaundryDays,caseNameOut)
  } #end nExamples
}

#################### ADDITIONAL LOADINGS ########################################

iHousehold_AddShower <- function(MaxDays,MinDays,MaxShowersTaken,caseNameOut) {

  ################## This adds showever N times during the week ##########
  ################ Adjust per type of household ##########################
  #MaxDays <- 8
  #MinDays <- 1
  #ShowerDay <- "X"
  #ShowersTaken <- 0
  #MaxShowersTaken <- 7

  # Create a vector of unique random draw from week days
  #browser()

  #set.seed(123)  # optional, for reproducibility
  vec <- sample(MinDays:MaxDays, MaxShowersTaken, replace = FALSE)
  vec

  #loop over the vector and add a showever to each selected day
  for (v in vec) {

    #create a new Case row

    new_row <- data.frame(
      casename      = "Case_BathOrShower_Vol_Denmark",
      nbs_device_id = "",
      time_start    = v,
      end_time      = v,
      link_time     = 0,
      output_to     = caseNameOut,
      overflow     = "",
      stringsAsFactors = FALSE
    )

    # Append the Case row to the new system
    new_system <<- rbind(new_system, new_row)
  }
  #browser()
}

iHousehold_AddLaundry <- function(MaxDays,MinDays,MaxLaundryDays,caseNameOut) {

  ################## This adds laundry day N times during the week ##########
  ################ Adjust per type of household #############################
  #MaxDays <- 8
  #MinDays <- 1
  ShowerDay <- "X"
  ShowersTaken <- 0
  #MaxLaundryDays <- 7

  # Create a vector of unique random draw from week days

  #set.seed(123)  # optional, for reproducibility
  vec <- sample(MinDays:MaxDays, MaxLaundryDays, replace = FALSE)
  vec

  #loop over the vector and add a showever to each selected day
  for (v in vec) {

    #create a new Case row

    new_row <- data.frame(
      casename      = "Case_Laundry_Vol_Denmark",
      nbs_device_id = "",
      time_start    = v,
      end_time      = v,
      link_time     = 0,
      output_to     = caseNameOut,
      overflow     = "",
      stringsAsFactors = FALSE
    )

    # Append the Case row to the new system
    new_system <<- rbind(new_system, new_row)
  }

}

#################### INCLUDE NBS ###############################################

iAddNBS <- function(rowInput,nbsName,caseNameOut, NBSID, overflowTank){

  #browser("AddNBS")

#Direct the tank into the selected NBS
new_row <- data.frame(
  casename      = rowInput,
  nbs_device_id = "",
  time_start    = "",
  end_time      = "",
  link_time     = 0,
  output_to     = nbsName,  #THIS SHOULD BE THE NBS NAME
  overflow     = "",            # NO OVERFLOW HERE
  stringsAsFactors = FALSE
)


# Append the Case row to the new system
new_system <<- rbind(new_system, new_row)

#Now Add a row to Run the NBS
x <- paste0(sample(letters, 3, replace = TRUE), collapse = "")
caseNameRand <- paste0(caseNameOut, nbsName, x)
caseNameOut <- paste0(caseNameRand, WBAR)
new_row <- data.frame(
  #casename      =  "LommaGW1",
  casename      =  caseNameRand, #THIS SHOULD BE THE NBS NAME
  nbs_device_id = NBSID,
  time_start    = "",
  end_time      = "",
  link_time     = 0,
  output_to     = caseNameOut,  #Effluent Tank Name WITH SUFFIX FOR NBS PERFORMANCE
  overflow     = overflowTank,
  stringsAsFactors = FALSE
)

# Append the Case row to the new system
new_system <<- rbind(new_system, new_row)


}

############################# REPORTING AND DATA MANAGEMENT #######################

iAddReporting <- function(MaxDays,MinDays,caseNameIn,caseNameOut){

  #Put the last Tank in to Tank Discharge
  caseNameIn <- paste0("Tank_LommaGW1", WBAR)
  caseNameOut <- paste0("Tank_Discharge")
    new_row <- data.frame(
    casename      = caseNameIn,
    nbs_device_id = "",
    time_start    = "",
    end_time      = "",
    link_time     = 0,
    output_to     = caseNameOut,
    overflow     = "Tank_Discharge",
    stringsAsFactors = FALSE
  )

  # Report to Console
  new_system <<- rbind(new_system, new_row)
  caseNameIn <- "ReportAll"
  caseNameOut <- paste0("")
  new_row <- data.frame(
    casename      = caseNameIn,
    nbs_device_id = "LGW1",
    time_start    = "",
    end_time      = "",
    link_time     = 0,
    output_to     = caseNameOut,
    overflow     = "Tank_Discharge",
    stringsAsFactors = FALSE
  )

  # Append the Case row to the new system
  new_system <<- rbind(new_system, new_row)


}

iAddReportingforSystem1_2 <- function(MaxDays,MinDays,caseNameIn,caseNameOut){
 #browser("report 2")
  # Report to Console
  caseNameIn <- "Tank_Discharge"
  caseNameOut <- "ReportAll"
  new_row <- data.frame(
    casename      = caseNameIn,
    nbs_device_id = "",
    time_start    = "",
    end_time      = "",
    link_time     = 0,
    output_to     = caseNameOut,
    overflow     = "",
    stringsAsFactors = FALSE
  )

  # Append the Case row to the new system
  new_system <<- rbind(new_system, new_row)

  # Report to Console
  caseNameIn <- "ReportAll"
  caseNameOut <- "Graphs"
  new_row <- data.frame(
    casename      = caseNameIn,
    nbs_device_id = "",
    time_start    = "",
    end_time      = "",
    link_time     = 0,
    output_to     = caseNameOut,
    overflow     = "",
    stringsAsFactors = FALSE
  )

  # Append the Case row to the new system
  new_system <<- rbind(new_system, new_row)


}

iUpploadTabletoDb <- function(tableName, dataFrame) {
  DBI::dbWriteTable(con,tableName,dataFrame, row.names=FALSE, overwrite=TRUE)
}



###################################### NBS SYSTEM BUILDING CODE #################

#Create a set of compound cases, store in newSystemStart dataframe
iBuildSystem0WBAR <- function(){
  ######################### DESCRIPTION #######################################
  ################# Creates 100 houses for three different types of household
  ## Type of house hold affects the basedload and the pattern of showers
  ## and laundry runs.
  ## WBAR sets Worst Best Average or Random for all elements, so each additional
  ## element has a random component if this selected.
  ## Each type of house is identical to the others in its type class
  ## No NBS are included, it assesses total loadings from the system.
  #############################################################################
  #############################################################################

  #set if worst, best, avrg or rand case
  WBAR <<- "_worst"
  #browser("demo1")
  #Create a blank system
  iNewSystem()
  nExamples <<- 1  #The number of variants of a specific household type to create

  #Create Household Tanks
  iHousehold_Single_7Day(nExamples)
  iHousehold_family_7Day(nExamples)
  iHousehold_shared4_7Day(nExamples)


  #Calc number of each type of household
  #browser("test")
  N <- 100 # number of people
  Single <- 50 # number of single people
  Shared <- 25 # number of people in shared house of 4
  Family <- 25 # number of people in family of 4

  FamilyP <- round(Family / 4)
  SharedP <- round(Shared / 4)

  tHouse <- sum(Single, FamilyP, SharedP)

  #binary switch for output tank
  outTank <- 1

  #Create vector of random vals without replacement
  vec <- sample(0:tHouse, tHouse, replace = FALSE)
  vec


  for (i in vec){

    #Check if more than one example per type available and select
    if(nExamples > 1){
      nExampleSelected <- sample(1:nExamples,1)
    } else {nExampleSelected <- ""}

    #Create a new case,type determined by the number of each type of household
    if (i < Single) {
      caseIn <- paste0("Tank_Case_Domestic_UK_Single",nExampleSelected, WBAR)
    } else if (i < (Single + FamilyP)) {
      caseIn <- paste0("Tank_Case_Domestic_UK_family4",nExampleSelected, WBAR)
    } else {
      caseIn <- paste0("Tank_Case_Domestic_UK_Shared4",nExampleSelected, WBAR)
      #browser("Shared")
    }

    #browser("Add a new Case")
    caseNameOut <- paste0(caseIn, i, WBAR)
    new_row <- data.frame(
      casename      = caseIn,
      nbs_device_id = "",
      time_start    = "1",
      end_time      = "8",
      link_time     = 0,
      #output_to     = caseNameOut,
      output_to     = "Tank_Discharge",
      overflow     = "",
      stringsAsFactors = FALSE
    )
    # Append the Case row to the new system
    new_system <<- rbind(new_system, new_row)
  }

  #report to Console
  iAddReportingforSystem1_2()
  tableName <- "demo_system0"
  iUpploadTabletoDb(tableName, new_system)
  view(new_system)


} #END System0 Creates a system without NBS
#Create a set of compound cases, store in newSystemStart dataframe
iBuildSystem0_Start_WBAR <- function(){
  ######################### DESCRIPTION #######################################
  ## Adds Cases only
  #############################################################################
  #############################################################################

  #set if worst, best, avrg or rand case
  WBAR <<- "_worst"
  #browser("demo1")
  #Create a blank system
  iNewSystem()
  newSystemStart <- new_system
  nExamples <<- 1  #The number of variants of a specific household type to create

  #Create Household Tanks
  iHousehold_Single_7Day(nExamples)
  iHousehold_family_7Day(nExamples)
  iHousehold_shared4_7Day(nExamples)


  #Calc number of each type of household
  #browser("test")
  N <- 100
  Single <- 50 # number of single households
  Shared <- 25 # number of shared households of 4
  Family <- 25 # number of families of 4

  FamilyP <- round(Family / 4)
  SharedP <- round(Shared / 4)

  tHouse <- sum(Single, FamilyP, SharedP)

  #binary switch for output tank
  outTank <- 1

  #Create vector of random vals without replacement
  vec <- sample(0:tHouse, tHouse, replace = FALSE)
  vec

  newSystemStart <- new_system
  for (i in vec){
  #browser("i")
    #Check if more than one example per type available and select
    if(nExamples > 1){
      nExampleSelected <- sample(1:nExamples,1)
    } else {nExampleSelected <- ""}

    #Create a new case,type determined by the number of each type of household
    if (i < Single) {
      caseIn <- paste0("Tank_Case_Domestic_UK_Single",nExampleSelected, WBAR)
    } else if (i < (Single + FamilyP)) {
      caseIn <- paste0("Tank_Case_Domestic_UK_family4",nExampleSelected, WBAR)
    } else {
      caseIn <- paste0("Tank_Case_Domestic_UK_Shared4",nExampleSelected, WBAR)
      #browser("Shared")
    }

    #browser("Add a new Case")
    caseNameOut <<- paste0(caseIn, i, WBAR)
    new_row <- data.frame(
      casename      = caseIn,
      nbs_device_id = "",
      time_start    = "1",
      end_time      = "8",
      link_time     = 0,
      output_to     = caseNameOut,
      overflow     = "",
      stringsAsFactors = FALSE
    )
    # Append the Case row to the new system
    newSystemStart <- rbind(newSystemStart, new_row)
  }
  newSystemStart <<- newSystemStart

} # System0Start Creates a system without NBS or reporting

#Add reporting without NBS treatment
iBuildSystem0_End_WBAR<- function(){
  new_system <<- newSystemStart
  #browser("")
  #Send Direct to Tank Discharge
  df <- new_system
  df_subset <- df[grepl("Tank_Case_Domestic", df$output_to), ]
  uniqueTanks <- unique(df_subset$output_to)
  for(t in uniqueTanks){
    if(t != "Tank_Discharge") {
        caseIn <- t
        new_row <- data.frame(
          casename      = caseIn,
          nbs_device_id = "",
          time_start    = "",#v,
          end_time      = "",#v,
          link_time     = 0,
          output_to     = "Tank_Discharge",
          overflow     = "",
          stringsAsFactors = FALSE
        )
        # Append the Case row to the new system
        new_system <<- rbind(new_system, new_row)

    }
  }

  #report to Console
  #new_system <<- newSystemStart
  iAddReportingforSystem1_2()
  tableName <- "demo_system0"
  iUpploadTabletoDb(tableName, new_system)
  view(new_system)
} # Adds reporting

#Add altnernative treatment Networks
ibuildSystem01_End_WBAR <- function(){
  ######################### DESCRIPTION #######################################
  ## Adds an NBS per house
  #############################################################################
  #############################################################################
  new_system <<- newSystemStart

  df <- new_system
  df_subset <- df[grepl("Tank_Case_Domestic", df$output_to), ]
  uniqueTanks <- unique(df_subset$output_to)
  for(t in uniqueTanks){
    if(t != "Tank_Discharge") {
      caseNameIn <- t
      nbsName <- paste0("LommaGW1")
      caseNameOut <- paste0(caseNameIn)
      overflowTank <- "Tank_Discharge"
      iAddNBS(rowInput = t, nbsName,caseNameOut , NBSID = "LGW1", overflowTank)
      #browser("end1")
    }
  }

  ####################### Put all results from LGW1 into Discharge Tank

  grepStr <- paste0(WBAR,"LommaGW1")

  df_subset3 <<- new_system[grepl(grepStr, new_system$output_to), ]
  x <- nrow(df_subset3)
  for (v in 1:x){
    #browser("4th to LommaGW1")
    caseIn <- df_subset3[v,6]
    new_row <- data.frame(
      casename      = caseIn,
      nbs_device_id = "",
      time_start    = "",
      end_time      = "",
      link_time     = 0,
      output_to     = "Tank_Discharge",
      overflow     = "",
      stringsAsFactors = FALSE
    )
    # Append the Case row to the new system
    new_system <<- rbind(new_system, new_row)
  }

  #report to Console
  iAddReportingforSystem1_2()
  tableName <- "demo_system01"
  iUpploadTabletoDb(tableName, new_system)
  view(new_system)

}      #System0End Adds NBS per house and reporting
iBuildSystem02aWBAR_End_WBAR <- function(){

  ######################### DESCRIPTION #######################################
  ## Pairs of houses feed into 1 NBS, overflow is direct to discharge.
  ## Sets of Pairs of 1st level NBS feed into 2nd level NBS, overflow is direct to discharge.
  #############################################################################
  #############################################################################

  new_system <<- newSystemStart
  ##################### Build Pairs to share an NBS #############################

  df <- new_system
  df_subset <- df[grepl("Tank_Case_Domestic", df$output_to), ]
  uniqueTanks <- unique(df_subset$output_to)

  #browser("Append Case")
  #Now, for each unique tank, put it into a PAIRED Tank
  x <- 1
  for(t in uniqueTanks){
    if(t != "Tank_Discharge") {

      #if i is odd then its time for a new output tank.
      #set the output to previous tank if i is even.
      if(x %% 2 == 0) {
        caseNameOut <- paste0("Tank_Pair", x, WBAR)
      } else {
        caseNameOut <- paste0("Tank_Pair", x-1, WBAR)
      }
      x <- x + 1
      caseIn <- t
      new_row <- data.frame(
        casename      = caseIn,
        nbs_device_id = "",
        time_start    = "1",
        end_time      = "8",
        link_time     = 0,
        output_to     = caseNameOut,
        overflow     = "",
        stringsAsFactors = FALSE
      )

      # Append the Case row to the new system
      new_system <<- rbind(new_system, new_row)
      #Next t
    }
  }

## Put each tank pair into an NBS
  df <- new_system
  df_subset <- df[grepl("Pair", df$output_to), ]
  uniqueTanks <- unique(df_subset$output_to)
  for(t in uniqueTanks){
    if(t != "Tank_Discharge") {
      caseNameIn <- t
      nbsName <- paste0("LommaGW1")
      caseNameOut <- paste0(caseNameIn)
      overflowTank <- "Tank_Discharge"
      iAddNBS(rowInput = t, nbsName,caseNameOut , NBSID = "LGW1", overflowTank)
    }
  }



  #Now filter to only rows with LommaGW1 as casename.
  #Create a vector with every tank from Output
  ##################### Build Pairs to share an NBS #############################
  grepString <- paste0(WBAR, nbsName) #eg worstLommaGW1
  df_subset2 <<- new_system[grepl(grepString , new_system$output_to), ]

  #put each new tank into a new Green Wall

  #browser("4th")
  x <- nrow(df_subset2)
  caseNameOut <- paste0(df_subset2$output_to[1], "4th",WBAR)
  for (v in 1:x){


    #browser("4th to LommaGW1")
    caseIn <- df_subset2$output_to[v]
    new_row <- data.frame(
      casename      = caseIn,
      nbs_device_id = "",
      time_start    = "1",#v,
      end_time      = "8",#v,
      link_time     = 0,
      output_to     = caseNameOut,
      overflow     = "",
      stringsAsFactors = FALSE
    )
    # Append the Case row to the new system
    new_system <<- rbind(new_system, new_row)

    #set new output tank for every 4th tank.
    if(v %% 2 == 0) {
      rowInput <- df_subset$output_to[v]
      iAddNBS(rowInput = caseNameOut,nbsName,caseNameOut, NBSID = "LGW1", overflowTank)
      #browser("group to 5")
      caseNameOut <- paste0(df_subset2$output_to[v+1], "4th",WBAR)
    }

    #Next v
  }
  #browser("remainder")
  #Create one final NBS for any remaining Cases not in set of 4
  if(v %% 2 == 0) {
    dummy <- 1
  }else {
    #caseNameOut <- paste0(df_subset2$output_to[v], "4th",WBAR)
    rowInput <- df_subset$output_to[v]
    iAddNBS(rowInput = caseNameOut,nbsName,caseNameOut, NBSID = "LGW1", overflowTank)

  }

  #Put final effluent into discharge tank
  grepStr <- paste0("4th",WBAR,nbsName) #e.g. 4th_worstLommaGW1

  df_subset3 <<- new_system[grepl(grepStr, new_system$output_to), ]
  x <- nrow(df_subset3)
  for (v in 1:x){
    #browser("4th to LommaGW1")
    caseIn <- df_subset3[v,6]
    new_row <- data.frame(
      casename      = caseIn,
      nbs_device_id = "",
      time_start    = "",#v,
      end_time      = "",#v,
      link_time     = 0,
      output_to     = "Tank_Discharge",
      overflow     = "",
      stringsAsFactors = FALSE
    )
    # Append the Case row to the new system
    new_system <<- rbind(new_system, new_row)
  }

  #report to Console
  iAddReportingforSystem1_2()
  tableName <- "demo_system02a"
  iUpploadTabletoDb(tableName, new_system)
  view(new_system)
} #System0End Adds Paired NBS as per 2a and reporting
iBuildSystem02bWBAR_End_WBAR <- function(){
  ######################### DESCRIPTION #######################################
  ## Pairs of houses feed into 1 NBS, oveflow is direct into 2nd NBS.
  ## Sets of four NBS feed into 2nd NBS, overlow is direct to discharge.
  #############################################################################
  #############################################################################
  new_system <<- newSystemStart
  ##################### Build Pairs to share an NBS ###########################

  df <- new_system
  df_subset <- df[grepl("Tank_Case_Domestic", df$output_to), ]
  uniqueTanks <- unique(df_subset$output_to)

  #browser("Append Case")
  #Now, for each unique tank, put it into a PAIRED Tank
  x <- 1
  for(t in uniqueTanks){
    if(t != "Tank_Discharge") {

      #if i is odd then its time for a new output tank.
      #set the output to previous tank if i is even.
      if(x %% 2 == 0) {
        caseNameOut <- paste0("Tank_Pair", x, WBAR)
      } else {
        caseNameOut <- paste0("Tank_Pair", x-1, WBAR)
      }
      x <- x + 1
      caseIn <- t
      new_row <- data.frame(
        casename      = caseIn,
        nbs_device_id = "",
        time_start    = "1",
        end_time      = "8",
        link_time     = 0,
        output_to     = caseNameOut,
        overflow     = "",
        stringsAsFactors = FALSE
      )

      # Append the Case row to the new system
      new_system <<- rbind(new_system, new_row)
      #Next t
    }
  }

  #browser("Append Case")
  #For each unique paired tank, put it into an NBS and name an overflow tank
  df <- new_system
  df_subset <- df[grepl("Pair", df$output_to), ]
  uniqueTanks <- unique(df_subset$output_to)
  for(t in uniqueTanks){
    if(t != "Tank_Discharge") {

      #add the overflow back
      caseNameIn <- t
      #if(t == "Tank_Pair54_worst"){browser("stop")}
      caseNameOut <- paste0(t)

      # put the effluent into the NBS

      caseNameIn <- t
      nbsName<- paste0("LommaGW1")
      overflowTank <- paste0(caseNameIn, "_of")
      iAddNBS(rowInput = caseNameOut,nbsName,caseNameIn, NBSID = "LGW1", overflowTank)
    }
  }
  ###############################################################################
  #         THIS CODE LINKS THE OVERFLOW FROM THE FIRST NBS TO THE COMMON SECOND NBS
  #         BY DIRECTING IT INTO THE SAME TANK AS THE TREATED WATER FROM EACH NBS
  #         SO IF YOU WANTED TO GET OUTPUT ON THE EFFECTIVENESS OF THE FIRST ROW OF NBS
  #         THAT WOULD NEED TO BE DONE BEFORE THIS PROCESS
  ################################################################################

  # get the rows to change.
  nbsRows <- which(new_system$nbs_device_id == "LGW1")
  #browser("overflow")
  df_subset2 <<- new_system[grepl("LGW1" , new_system$nbs_device_id), ]
  # mix overflow with the effluent of the NBS.  IMPORTANT: overflow will be at the orginal time step
  # effluent may be delayed by the retention time. So overflow may meet treated effluent from an earlier time step.

  for (rowIn in 1:(length(nbsRows))){

    #browser("4th to LommaGW1")
    caseIn <- df_subset2$overflow[rowIn]
    new_row <- data.frame(
      casename      = caseIn,
      nbs_device_id = "",
      time_start    = "1",
      end_time      = "8",
      link_time     = 0,
      output_to     = df_subset2$output_to[rowIn],
      overflow     = "",
      stringsAsFactors = FALSE
    )
    #browser("overflow into effluent")
    # Append the Case row to the new system
    new_system <<- rbind(new_system, new_row)
  }

  ########################### END link overflow to next NBS ######################
  ################################################################################

  #Now filter to only rows with LommaGW1 as casename.

  #Create a vector with every tank from Output
  ##################### Build pairs to share an NBS #############################
  grepString <- paste0("_worstLommaGW1") #eg worst4th_worstLommaGW6
  df_subset2 <- new_system[match(unique(new_system$output_to[grepl(grepString, new_system$output_to)]),
                                 new_system$output_to), ]

  #put each new tank into a new Green Wall

  browser("4th")
  x <- nrow(df_subset2)
  caseNameOut <- paste0(df_subset2$output_to[1], "4th",WBAR)
  for (v in 1:x){
    #browser("4th to LommaGW1")
    caseIn <- df_subset2$output_to[v]
    new_row <- data.frame(
      casename      = caseIn,
      nbs_device_id = "",
      time_start    = "1",
      end_time      = "8",
      link_time     = 0,
      output_to     = caseNameOut,
      overflow     = "",
      stringsAsFactors = FALSE
    )
    # Append the Case row to the new system
    new_system <<- rbind(new_system, new_row)
    #browser("4th")
    #set new output tank for every 4th tank.
    if(v %% 2 == 0) {
      #rowInput <- df_subset$output_to[v]
      iAddNBS(rowInput = caseNameOut,nbsName ="LommaGW6",caseNameOut, NBSID = "LGW6", overflowTank = "Tank_Discharge")
      #browser("group to 5", next 5)
      caseNameOut <- paste0(df_subset2$output_to[v+1], "4th",WBAR)

    }

    #Next v
  }


  #browser("remainder")
  #Create one final NBS for any remaining Cases not in set of 2
  if(v %% 4 == 0) {
    dummy <- 1
  }else {

    rowInput <- df_subset$output_to[v]
    iAddNBS(rowInput = caseNameOut,nbsName = "LommaGW6" ,caseNameOut, NBSID = "LGW6", overflowTank = "Tank_Discharge")

  }

  #Put final effluent into discharge tank
  grepStr <- paste0("_worstLommaGW6") #e.g. _worstLommaGW6
  #df_subset3 <<- new_system[grepl("worst4th_worst_LGW1_worst", new_system$output_to), ]
  df_subset3 <<- new_system[grepl(grepStr, new_system$output_to), ]
  x <- nrow(df_subset3)
  for (v in 1:x){
    #browser("4th to LommaGW1")
    caseIn <- df_subset3[v,6]
    new_row <- data.frame(
      casename      = caseIn,
      nbs_device_id = "",
      time_start    = "",#v,
      end_time      = "",#v,
      link_time     = 0,
      output_to     = "Tank_Discharge",
      overflow     = "",
      stringsAsFactors = FALSE
    )
    # Append the Case row to the new system
    new_system <<- rbind(new_system, new_row)
  }


  #report to Console
  iAddReportingforSystem1_2()
  tableName <- "demo_system20b"
  iUpploadTabletoDb(tableName, new_system)
  view(new_system)
} #System0End Adds Paired NBS as per 2b reporting

iBuildSystem02bWBAR_End_1DAY_WBAR <- function(){
  ######################### DESCRIPTION #######################################
  ## Pairs of houses feed into 1 NBS, oveflow is direct into 2nd NBS.
  ## Sets of four NBS feed into 2nd NBS, overlow is direct to discharge.
  #############################################################################
  #############################################################################
  new_system <<- newSystemStart
  ##################### Build Pairs to share an NBS ###########################

  df <- new_system
  df_subset <- df[grepl("Tank_Case_Domestic", df$output_to), ]
  uniqueTanks <- unique(df_subset$output_to)

  #browser("Append Case")
  #Now, for each unique tank, put it into a PAIRED Tank
  x <- 1
  for(t in uniqueTanks){
    if(t != "Tank_Discharge") {

      #if i is odd then its time for a new output tank.
      #set the output to previous tank if i is even.
      if(x %% 2 == 0) {
        caseNameOut <- paste0("Tank_Pair", x, WBAR)
      } else {
        caseNameOut <- paste0("Tank_Pair", x-1, WBAR)
      }
      x <- x + 1
      caseIn <- t
      new_row <- data.frame(
        casename      = caseIn,
        nbs_device_id = "",
        time_start    = "1",#v,
        end_time      = "8",#v,
        link_time     = 0,
        output_to     = caseNameOut,
        overflow     = "",
        stringsAsFactors = FALSE
      )

      # Append the Case row to the new system
      new_system <<- rbind(new_system, new_row)
      #Next t
    }
  }

  #browser("Append Case")
  #For each unique paired tank, put it into an NBS and name an overflow tank
  df <- new_system
  df_subset <- df[grepl("Pair", df$output_to), ]
  uniqueTanks <- unique(df_subset$output_to)
  for(t in uniqueTanks){
    if(t != "Tank_Discharge") {

      #add the overflow back
      caseNameIn <- t

      caseNameOut <- paste0(t)

      # Append the Case row to the new system

      # put the effluent into the NBS

      caseNameIn <- t
      nbsName<- paste0("LommaGW1")
      overflowTank <- paste0(caseNameIn, "_of")
      iAddNBS(rowInput = caseNameOut,nbsName,caseNameIn, NBSID = "LGW1", overflowTank)
    }
  }
  ###############################################################################
  #         THIS CODE LINKS THE OVERFLOW FROM THE FIRST NBS TO THE COMMON SECOND NBS
  #         BY DIRECTING IT INTO THE SAME TANK AS THE TREATED WATER FROM EACH NBS
  #         SO IF YOU WANTED TO GET OUTPUT ON THE EFFECTIVENESS OF THE FIRST ROW OF NBS
  #         THAT WOULD NEED TO BE DONE BEFORE THIS PROCESS
  ################################################################################

  # get the rows to change.
  nbsRows <- which(new_system$nbs_device_id == "LGW1")
  #browser("overflow")
  df_subset2 <<- new_system[grepl("LGW1" , new_system$nbs_device_id), ]
  # mix overflow with the effluent of the NBS.  IMPORTANT: overflow will be at the orginal time step
  # effluent may be delayed by the retention time. So overflow may meet treated effluent from an earlier time step.

  for (rowIn in 1:(length(nbsRows))){

    #browser("4th to LommaGW1")
    caseIn <- df_subset2$overflow[rowIn]
    new_row <- data.frame(
      casename      = caseIn,
      nbs_device_id = "",
      time_start    = "1",#v,
      end_time      = "8",#v,
      link_time     = 0,
      output_to     = df_subset2$output_to[rowIn],
      overflow     = "",
      stringsAsFactors = FALSE
    )
    #browser("overflow into effluent")
    # Append the Case row to the new system
    new_system <<- rbind(new_system, new_row)
  }

  ########################### END link overflow to next NBS ######################
  ################################################################################


  #Now filter to only rows with LommaGW1 as casename.
  #Create a vector with every tank from Output
  ##################### Build pairs to share an NBS #############################
  grepString <- paste0("_worstLommaGW1") #eg worst4th_worstLommaGW6
  df_subset2 <- new_system[match(unique(new_system$output_to[grepl(grepString, new_system$output_to)]),
                                 new_system$output_to), ]

  #put each new tank into a new Green Wall

  browser("4th")
  x <- nrow(df_subset2)
  caseNameOut <- paste0(df_subset2$output_to[1], "4th",WBAR)
  for (v in 1:x){
    #browser("4th to LommaGW1")
    caseIn <- df_subset2$output_to[v]
    new_row <- data.frame(
      casename      = caseIn,
      nbs_device_id = "",
      time_start    = "1",
      end_time      = "8",
      link_time     = 0,
      output_to     = caseNameOut,
      overflow     = "",
      stringsAsFactors = FALSE
    )
    # Append the Case row to the new system
    new_system <<- rbind(new_system, new_row)
    #browser("4th")
    #set new output tank for every 4th tank.
    if(v %% 2 == 0) {

      iAddNBS(rowInput = caseNameOut,nbsName ="LommaGW6",caseNameOut, NBSID = "LGW6", overflowTank = "Tank_Discharge")

      caseNameOut <- paste0(df_subset2$output_to[v+1], "4th",WBAR)

    }

    #Next v
  }


  #browser("remainder")
  #Create one final NBS for any remaining Cases not in set of 2
  if(v %% 4 == 0) {
    dummy <- 1
  }else {
    #caseNameOut <- paste0(df_subset2$output_to[v], "4th",WBAR)
    rowInput <- df_subset$output_to[v]
    iAddNBS(rowInput = caseNameOut,nbsName = "LommaGW6" ,caseNameOut, NBSID = "LGW6", overflowTank = "Tank_Discharge")

  }

  #Put final effluent into discharge tank
  grepStr <- paste0("_worstLommaGW6") #e.g. _worstLommaGW6

  df_subset3 <<- new_system[grepl(grepStr, new_system$output_to), ]
  x <- nrow(df_subset3)
  for (v in 1:x){
    #browser("4th to LommaGW1")
    caseIn <- df_subset3[v,6]
    new_row <- data.frame(
      casename      = caseIn,
      nbs_device_id = "",
      time_start    = "",
      end_time      = "",
      link_time     = 0,
      output_to     = "Tank_Discharge",
      overflow     = "",
      stringsAsFactors = FALSE
    )
    # Append the Case row to the new system
    new_system <<- rbind(new_system, new_row)
  }


  #report to Console
  iAddReportingforSystem1_2()
  tableName <- "demo_system20b"
  iUpploadTabletoDb(tableName, new_system)
  view(new_system)
} #System0End Adds Paired NBS as per

#################################################################################
#################### END Build Systems in parts #################################
#################################################################################

#################################################################################
############## Build Complete NBS Systems (new set of households each time) #####
#################################################################################

#Altnernative Complete Systems (new Cases and pairings for each generated system)
ibuildSystem1WBAR <- function(){
  ######################### DESCRIPTION #######################################
  ################# Creates 100 houses for three different types of household
  ## Type of house hold affects the basedload and the pattern of showers
  ## and laundry runs.
  ## WBAR sets Worst Best Average or Random for all elements, so each additional
  ## element has a random component if this selected.
  ## Each type of house is identical to the others in its type class
  ## Each NBS is the same type, but performance per house may vary if _Rand set.
  #############################################################################
  #############################################################################

  #set if worst, best, avrg or rand case
  WBAR <<- "_worst"
  #browser("demo1")
  #Create a blank system
  iNewSystem()
  nExamples <<- 1  #The number of variants of a specific household type to create

  #Create Household Tanks
  iHousehold_Single_7Day(nExamples)
  iHousehold_family_7Day(nExamples)
  iHousehold_shared4_7Day(nExamples)


  #Calc number of each type of household
  #browser("test")
  N <- 100
  Single <- 50 # number of single households
  Shared <- 25 # number of shared households of 4
  Family <- 25 # number of families of 4

  FamilyP <- round(Family / 4)
  SharedP <- round(Shared / 4)

  tHouse <- sum(Single, FamilyP, SharedP)

  #binary switch for output tank
  outTank <- 1

  #Create vector of random vals without replacement
  vec <- sample(0:tHouse, tHouse, replace = FALSE)
  vec


  for (i in vec){

    #Check if more than one example per type available and select
    if(nExamples > 1){
      nExampleSelected <- sample(1:nExamples,1)
    } else {nExampleSelected <- ""}

    #Create a new case,type determined by the number of each type of household
    if (i < Single) {
      caseIn <- paste0("Tank_Case_Domestic_UK_Single",nExampleSelected, WBAR)
    } else if (i < (Single + FamilyP)) {
      caseIn <- paste0("Tank_Case_Domestic_UK_family4",nExampleSelected, WBAR)
    } else {
      caseIn <- paste0("Tank_Case_Domestic_UK_Shared4",nExampleSelected, WBAR)
      #browser("Shared")
    }

      #browser("Add a new Case")
      caseNameOut <- paste0(caseIn, i, WBAR)
      new_row <- data.frame(
        casename      = caseIn,
        nbs_device_id = "",
        time_start    = "1",
        end_time      = "8",
        link_time     = 0,
        output_to     = caseNameOut,
        overflow     = "",
        stringsAsFactors = FALSE
      )
      # Append the Case row to the new system
      new_system <<- rbind(new_system, new_row)


      ###################### ADD AN NBS #######################
      NBSName <- "LommaGW1"
      #browser("of tank")
      overflowTank <- "Tank_Discharge"
      iAddNBS(rowInput = caseNameOut,NBSName,caseNameOut, NBSID = "LGW1", overflowTank)

      #Next v
  }

  ####################### Put all results from LGW1 into Discharge Tank
  #browser()

  #Put final effluent into discharge tank

  grepStr <- paste0(WBAR,"LommaGW1")

  df_subset3 <<- new_system[grepl(grepStr, new_system$output_to), ]
  x <- nrow(df_subset3)
  for (v in 1:x){
    #browser("4th to LommaGW1")
    caseIn <- df_subset3[v,6]
    new_row <- data.frame(
      casename      = caseIn,
      nbs_device_id = "",
      time_start    = "",#v,
      end_time      = "",#v,
      link_time     = 0,
      output_to     = "Tank_Discharge",
      overflow     = "",
      stringsAsFactors = FALSE
    )
    # Append the Case row to the new system
    new_system <<- rbind(new_system, new_row)
  }

  #report to Console
  iAddReportingforSystem1_2()
  tableName <- "demo_system1"
  iUpploadTabletoDb(tableName, new_system)
  view(new_system)

} #SIMPLE 1:1 house:NBS.
iBuildSystem2aWBAR <- function(){

  ######################### DESCRIPTION #######################################
  ################# Creates 100 houses for three different types of household
  ## Type of house hold affects the basedload and the pattern of showers
  ## and laundry runs.
  ## WBAR sets Worst Best Average or Random for all elements, so each additional
  ## element has a random compondent if this selected.
  ## Each type of house is identical to the others in its type class
  ## Each NBS is the same type, but performance per house may vary if _Rand set.
  ##
  ## Pairs of houses feed into 1 NBS, oveflow is direct to discharge.
  ## Pairs of NBS feed into 2nd NBS, overlow is direct to discharge.
  #############################################################################
  #############################################################################

  #set if worst, best, avrg or rand case
  WBAR <<- "_worst"
  #browser("demo2")

  #Create a blank system
  iNewSystem()
  #Create a blank system
  iNewSystem()
  nExamples <<- 2  #The number of variants of a specific household type to create

  #Create Household Tanks
  iHousehold_Single_7Day(nExamples)
  iHousehold_family_7Day(nExamples)
  iHousehold_shared4_7Day(nExamples)


  #Calc number of each type of household
  #browser("test")
  N <- 100
  Single <- 50 # number of single households
  Shared <- 25 # number of shared households of 4
  Family <- 25 # number of families of 4

  FamilyP <- round(Family / 4)
  SharedP <- round(Shared / 4)

  tHouse <- sum(Single, FamilyP, SharedP)

  #binary switch for output tank
  outTank <- 1

  #Create vector of random vals without replacement
  vec <- sample(0:tHouse, tHouse, replace = FALSE)
  vec

  ##################### Build Pairs to share an NBS #############################
  vecRow <- 1
  while (vecRow < (length(vec))){
    i <- vec[vecRow]
    #browser("i")
    #choose a case
    #if value is less than X create a case for a single household
    #if value is less than X2 create a case for a family household
    #if value is less than x3 create a case for a shared household

    #Select a variant at random
    n <- 1L
    if(nExamples > 1) {n <- sample(1:nExamples,1)} else {n <- ""}

    if (i < Single) {caseIn <- paste0("Tank_Case_Domestic_UK_Single",n, WBAR)}
    else if (i < (Single + FamilyP)) {caseIn <- paste0("Tank_Case_Domestic_UK_family4",n, WBAR)}
    else {caseIn <- paste0("Tank_Case_Domestic_UK_Shared4",n, WBAR)}

    #if i is odd then its time for a new output tank.
    #set the output to previous tank if i is even.
    if(vecRow %% 2 == 0) {
      caseNameOut <- paste0("Tank_Pair", vecRow, WBAR)
      v <- i
    } else {
      caseNameOut <- paste0("Tank_Pair", vecRow-1, WBAR)
      v <- i -1
    }
    new_row <- data.frame(
      casename      = caseIn,
      nbs_device_id = "",
      time_start    = "1",#v,
      end_time      = "8",#v,
      link_time     = 0,
      output_to     = caseNameOut,
      overflow     = "",
      stringsAsFactors = FALSE
    )

    # Append the Case row to the new system
    new_system <<- rbind(new_system, new_row)
    #Next i
    vecRow <- vecRow + 1
   }

#browser("Append Case")
#Now, for each unique tank, put it into an NBS
df <- new_system
df_subset <- df[grepl("Pair", df$output_to), ]
uniqueTanks <- unique(df_subset$output_to)
  for(t in uniqueTanks){
    if(t != "Tank_Discharge") {
      caseNameIn <- t
      nbsName <- paste0("LommaGW1")
      caseNameOut <- paste0(caseNameIn)
      overflowTank <- "Tank_Discharge"
      iAddNBS(rowInput = t, nbsName,caseNameOut , NBSID = "LGW1", overflowTank)
    }
  }


  #Now filter to only rows with LommaGW1 as casename.
  #Create a vector with every tank from Output
  ##################### Build 5s to share an NB #############################
  grepString <- paste0(WBAR, nbsName) #eg worstLommaGW1
  df_subset2 <<- new_system[grepl(grepString , new_system$output_to), ]

  #subnewSys <<- new_system[new_system$output_to == "LommaGW1", ]
  #subSysUnique <<- subnewSys[!duplicated(subnewSys$output_to), ]

  #put each into a new tank 5 at a time.
  #put each new tank into a new Green Wall

  #browser("4th")
  x <- nrow(df_subset2)
  caseNameOut <- paste0(df_subset2$output_to[1], "4th",WBAR)
  for (v in 1:x){


    #browser("4th to LommaGW1")
    caseIn <- df_subset2$output_to[v]
    new_row <- data.frame(
      casename      = caseIn,
      nbs_device_id = "",
      time_start    = "1",#v,
      end_time      = "8",#v,
      link_time     = 0,
      output_to     = caseNameOut,
      overflow     = "",
      stringsAsFactors = FALSE
    )
    # Append the Case row to the new system
    new_system <<- rbind(new_system, new_row)
    #
    #set new output tank for every 4th tank.
    if(v %% 2 == 0) {
      rowInput <- df_subset$output_to[v]
      iAddNBS(rowInput = caseNameOut,nbsName,caseNameOut, NBSID = "LGW1", overflowTank)
      #browser("group to 5")
      caseNameOut <- paste0(df_subset2$output_to[v+1], "4th",WBAR)
    }

    #Next v
  }
  #browser("remainder")
  #Create one final NBS for any remaining Cases not in set of 4
  if(v %% 2 == 0) {
    dummy <- 1
  }else {
    #caseNameOut <- paste0(df_subset2$output_to[v], "4th",WBAR)
    rowInput <- df_subset$output_to[v]
    iAddNBS(rowInput = caseNameOut,nbsName,caseNameOut, NBSID = "LGW1", overflowTank)

  }

  #Get all the tanks with "4th" in their name
  #subnewSys <<- new_system[new_system$casename == "4th", ]
  #x <- nrow(subnewSys)
  #for (v in 1:x){

  #}
  #browser("subset 3")
  #Put final effluent into discharge tank
  grepStr <- paste0("4th",WBAR,nbsName) #e.g. 4th_worstLommaGW1
  #df_subset3 <<- new_system[grepl("worst4th_worst_LGW1_worst", new_system$output_to), ]
  df_subset3 <<- new_system[grepl(grepStr, new_system$output_to), ]
  x <- nrow(df_subset3)
  for (v in 1:x){
    #browser("4th to LommaGW1")
    caseIn <- df_subset3[v,6]
    new_row <- data.frame(
      casename      = caseIn,
      nbs_device_id = "",
      time_start    = "",#v,
      end_time      = "",#v,
      link_time     = 0,
      output_to     = "Tank_Discharge",
      overflow     = "",
      stringsAsFactors = FALSE
    )
    # Append the Case row to the new system
    new_system <<- rbind(new_system, new_row)
  }
  #report to Console
  iAddReportingforSystem1_2()
  tableName <- "demo_system2a"
  iUpploadTabletoDb(tableName, new_system)
} #Paired houses and pair NBS, overflow unmanaged
iBuildSystem2bWBAR <- function(){
  ######################### DESCRIPTION #######################################
  ################# Creates 100 houses for three different types of household
  ## Type of house hold affects the basedload and the pattern of showers
  ## and laundry runs.
  ## WBAR sets Worst Best Average or Random for all elements, so each additional
  ## element has a random compondent if this selected.
  ## Each type of house is identical to the others in its type class
  ## Each NBS is the same type, but performance per house may vary if _Rand set.
  ##
  ## Pairs of houses feed into 1 NBS, oveflow is direct into 2nd NBS.
  ## Sets of four NBS feed into 2nd NBS, overlow is direct to discharge.
  #############################################################################
  #############################################################################
  #set if worst, best, avrg or rand case
  WBAR <<- "_worst"
  #browser("demo2")
  #Create a blank system
  iNewSystem()

  #Create a blank system
  iNewSystem()
  nExamples <<- 2  #The number of variants of a specific household type to create

  #Create Household Tanks
  iHousehold_Single_7Day(nExamples)
  iHousehold_family_7Day(nExamples)
  iHousehold_shared4_7Day(nExamples)


  #Calc number of each type of household
  #browser("test")
  N <- 100
  Single <- 50 # number of single households
  Shared <- 25 # number of shared households of 4
  Family <- 25 # number of families of 4

  FamilyP <- round(Family / 4)
  SharedP <- round(Shared / 4)

  tHouse <- sum(Single, FamilyP, SharedP)

  #binary switch for output tank
  outTank <- 1

  #Create vector of random vals without replacement
  vec <- sample(0:tHouse, tHouse, replace = FALSE)
  vec

  ##################### Build Pairs to share an NBS #############################
  vecRow <- 1
  while (vecRow < (length(vec))){
    i <- vec[vecRow]
    #browser("i")
    #choose a case
    #if value is less than X create a case for a single household
    #if value is less than X2 create a case for a family household
    #if value is less than x3 create a case for a shared household

    #Select a variant at random
    n <- 1L
    if(nExamples > 1) {n <- sample(1:nExamples,1)} else {n <- ""}

    if (i < Single) {caseIn <- paste0("Tank_Case_Domestic_UK_Single",n, WBAR)}
    else if (i < (Single + FamilyP)) {caseIn <- paste0("Tank_Case_Domestic_UK_family4",n, WBAR)}
    else {caseIn <- paste0("Tank_Case_Domestic_UK_Shared4",n, WBAR)}

    #if i is odd then its time for a new output tank.
    #set the output to previous tank if i is even.
    if(vecRow %% 2 == 0) {
      caseNameOut <- paste0("Tank_Pair", vecRow, WBAR)
      v <- i
    } else {
      caseNameOut <- paste0("Tank_Pair", vecRow-1, WBAR)
      v <- i -1
    }
    new_row <- data.frame(
      casename      = caseIn,
      nbs_device_id = "",
      time_start    = "1",#v,
      end_time      = "8",#v,
      link_time     = 0,
      output_to     = caseNameOut,
      overflow     = "",
      stringsAsFactors = FALSE
    )

    # Append the Case row to the new system
    new_system <<- rbind(new_system, new_row)
    #Next i
    vecRow <- vecRow + 1
  }


  #For each unique paired tank, put it into an NBS and name an overflow tank
  df <- new_system
  df_subset <- df[grepl("Pair", df$output_to), ]
  uniqueTanks <- unique(df_subset$output_to)
  for(t in uniqueTanks){
    if(t != "Tank_Discharge") {

      #add the overflow back
      caseNameIn <- t
      #if(t == "Tank_Pair54_worst"){browser("stop")}
      caseNameOut <- paste0(t)

      # Append the Case row to the new system

      # put the effluent into the NBS
      #browser("2b to NBS")
      caseNameIn <- t
      nbsName<- paste0("LommaGW1")
      overflowTank <- paste0(caseNameIn, "_of")
      iAddNBS(rowInput = caseNameOut,nbsName,caseNameIn, NBSID = "LGW1", overflowTank)
    }
  }


  ##################################### END Paired Tanks to NBS 1 ###################

###############################################################################
#         THIS CODE LINKS THE OVERFLOW FROM THE FIRST NBS TO THE COMMON SECOND NBS
#         BY DIRECTING IT INTO THE SAME TANK AS THE TREATED WATER FROM EACH NBS
#         SO IF YOU WANTED TO GET OUTPUT ON THE EFFECTIVENESS OF THE FIRST ROW OF NBS
#         THAT WOULD NEED TO BE DONE BEFORE THIS PROCESS
#
################################################################################

  # get the rows to change.
  nbsRows <- which(new_system$nbs_device_id == "LGW1")
  #browser("overflow")
  df_subset2 <<- new_system[grepl("LGW1" , new_system$nbs_device_id), ]
  # mix overflow with the effluent of the NBS.  IMPORTANT: overflow will be at the orginal time step
  # effluent may be delayed by the retention time. So overflow may meet treated effluent from an earlier time step.

  for (rowIn in 1:(length(nbsRows))){

    #browser("4th to LommaGW1")
    caseIn <- df_subset2$overflow[rowIn]
    new_row <- data.frame(
      casename      = caseIn,
      nbs_device_id = "",
      time_start    = "1",#v,
      end_time      = "8",#v,
      link_time     = 0,
      output_to     = df_subset2$output_to[rowIn],
      overflow     = "",
      stringsAsFactors = FALSE
    )

    # Append the Case row to the new system
    new_system <<- rbind(new_system, new_row)
  }

########################### END link overflow to next NBS ######################
################################################################################

  #Now filter to only rows with LommaGW1 as casename.
  #Create a vector with every tank from Output
  ##################### Build pairs to share an NBS #############################
  grepString <- paste0("_worstLommaGW1") #eg worst4th_worstLommaGW6
  df_subset2 <- new_system[match(unique(new_system$output_to[grepl(grepString, new_system$output_to)]),
                                 new_system$output_to), ]

  #put each into a new tank 2 at a time.
  #put each new tank into a new Green Wall

  #browser("4th")
  x <- nrow(df_subset2)
  caseNameOut <- paste0(df_subset2$output_to[1], "4th",WBAR)
  for (v in 1:x){


    #browser("4th to LommaGW1")
    caseIn <- df_subset2$output_to[v]
    new_row <- data.frame(
      casename      = caseIn,
      nbs_device_id = "",
      time_start    = "1",#v,
      end_time      = "8",#v,
      link_time     = 0,
      output_to     = caseNameOut,
      overflow     = "",
      stringsAsFactors = FALSE
    )
    # Append the Case row to the new system
    new_system <<- rbind(new_system, new_row)
    #browser("4th")
    #set new output tank for every 2nd tank.
    if(v %% 2 == 0) {
      #rowInput <- df_subset$output_to[v]
      iAddNBS(rowInput = caseNameOut,nbsName ="LommaGW6",caseNameOut, NBSID = "LGW6", overflowTank = "Tank_Discharge")
      #browser("group to 5", next 5)
      caseNameOut <- paste0(df_subset2$output_to[v+1], "4th",WBAR)

    }

    #Next v
  }


  #browser("remainder")

  if(v %% 2 == 0) {
    dummy <- 1
  }else {
    #caseNameOut <- paste0(df_subset2$output_to[v], "4th",WBAR)
    rowInput <- df_subset$output_to[v]
    iAddNBS(rowInput = caseNameOut,nbsName = "LommaGW6" ,caseNameOut, NBSID = "LGW6", overflowTank = "Tank_Discharge")

  }


  #Put final effluent into discharge tank
  grepStr <- paste0("_worstLommaGW6") #e.g. _worstLommaGW6
  #df_subset3 <<- new_system[grepl("worst4th_worst_LGW1_worst", new_system$output_to), ]
  df_subset3 <<- new_system[grepl(grepStr, new_system$output_to), ]
  x <- nrow(df_subset3)
  for (v in 1:x){
    #browser("4th to LommaGW1")
    caseIn <- df_subset3[v,6]
    new_row <- data.frame(
      casename      = caseIn,
      nbs_device_id = "",
      time_start    = "",#v,
      end_time      = "",#v,
      link_time     = 0,
      output_to     = "Tank_Discharge",
      overflow     = "",
      stringsAsFactors = FALSE
    )
    # Append the Case row to the new system
    new_system <<- rbind(new_system, new_row)
  }


  #report to Console
  iAddReportingforSystem1_2()
  tableName <- "demo_system2b"
  iUpploadTabletoDb(tableName, new_system)
  view(new_system)
} #Paired houses and pair NBS, overflow managed


