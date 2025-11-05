############################################################################
############################################################################
###                                                                      ###
### LoadingsDemo1.R: Builds a System table with 500 inputs, paird to NBS ###
###                  Each group of 5 pairs has a further NBS step        ###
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

}

iHousehold_Single_7Day <- function() {

###################### Create a baseload case with flowrate for single person household #####
  # Assume new_case is a one-row data frame with a column 'casename'
  case_name_to_add <- "Case_Domestic_UK_Single"

  # Check if the row already exists in loaddf
  if (!case_name_to_add %in% loaddf$casename) {
    #!!!!!!!!!!!!!!!!!! ONLY DO THIS IF THE CASE DOES NOT EXIST !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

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

################## This function creates a set of seven different tanks ##########
################## Create 7 Days with a base load ################################

  #create a new Case row
  caseNameIn <- paste0("Case_Domestic_UK")
  caseNameOut <- paste0("Tank_", caseNameIn,"_Single", WBAR)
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
}

iHousehold_family_7Day <- function() {

  ###################### Create a baseload case with flowrate for single person household #####
  # Assume new_case is a one-row data frame with a column 'casename'
  case_name_to_add <- "Case_Domestic_UK_family4"

  # Check if the row already exists in loaddf
  if (!case_name_to_add %in% loaddf$casename) {
    # Append new_case to loaddf
    #!!!!!!!!!!!!!!!!!! ONLY DO THIS IF THE CASE DOES NOT EXIST !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

    #Copy the Case for the baseload
    new_case <- loaddf["Case_Domestic_UK", , drop = FALSE]

    #Temporarily Append a new row with this case
    loaddf <<- rbind(loaddf, "Case_Domestic_UK_family4" = new_case)

    #Add the new FlowRate for the type of household
    loaddf["Case_Domestic_UK_family4", "flowrate"] <<- (306 / 12)
    #Set the id
    max_id <- max(loaddf$id, na.rm = TRUE)
    max_id <- max_id + 1
    loaddf["Case_Domestic_UK_family4", "id"] <<- max_id

    #Set the Case name
    loaddf["Case_Domestic_UK_Single", "BookEndRef"] <<- "Case_Domestic_UK_family4"



    ## !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

  } else {
    message("Row already exists, not appending.")
  }


  ################## This function creates a set of seven different tanks ##########
  ################## Create 7 Days with a base load ################################
  #create a new Case row
  caseNameIn <- paste0("Case_Domestic_UK_family4")
  caseNameOut <- paste0("Tank_", caseNameIn, WBAR)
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

}

iHousehold_shared4_7Day <- function() {

  ###################### Create a baseload case with flowrate for single person household #####
  # Assume new_case is a one-row data frame with a column 'casename'
  case_name_to_add <- "Case_Domestic_UK_Shared4"

  # Check if the row already exists in loaddf
  if (!case_name_to_add %in% loaddf$casename) {
    # Append new_case to loaddf
    #!!!!!!!!!!!!!!!!!! ONLY DO THIS IF THE CASE DOES NOT EXIST !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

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



    ## !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

  } else {
    message("Row already exists, not appending.")
  }


  ################## This function creates a set of seven different tanks ##########
  ################## Create 7 Days with a base load ################################
  #create a new Case row
  caseNameIn <- paste0("Case_Domestic_UK_Shared4")
  caseNameOut <- paste0("Tank_", caseNameIn, WBAR)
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

}

iHousehold_AddShower <- function(MaxDays,MinDays,MaxShowersTaken,caseNameOut) {

  ################## This adds showever N times during the week ##########
  ################ Adjust per type of household ##########################
  MaxDays <- 8
  MinDays <- 1
  ShowerDay <- "X"
  ShowersTaken <- 0
  MaxShowersTaken <- 7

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

}

iHousehold_AddLaundry <- function(MaxDays,MinDays,MaxLaundryDays,caseNameOut) {

  ################## This adds laundry day N times during the week ##########
  ################ Adjust per type of household #############################
  MaxDays <- 8
  MinDays <- 1
  ShowerDay <- "X"
  ShowersTaken <- 0
  MaxLaundryDays <- 7

  # Create a vector of unique random draw from week days

  #set.seed(123)  # optional, for reproducibility
  vec <- sample(MinDays:MaxDays, MaxLaundryDays, replace = FALSE)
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

}

iAddNBS <- function(tankPair,caseNameIn,caseNameOut){

#caseNameIn <- "Case_Domestic_UK_Single1_worst"
new_row <- data.frame(
  casename      = caseNameIn,
  nbs_device_id = "",
  time_start    = "",
  end_time      = "",
  link_time     = 0,
  output_to     = "LommaGW1",
  overflow     = "",
  stringsAsFactors = FALSE
)

# Append the Case row to the new system
new_system <<- rbind(new_system, new_row)

#Now Add a row to Run the NBS
x <- paste0(sample(letters, 3, replace = TRUE), collapse = "")
caseNameRand <- paste0("LommaGW1", x)
caseNameOut <- paste0(caseNameIn, "_LGW1", WBAR)
new_row <- data.frame(
  #casename      =  "LommaGW1",
  casename      =  caseNameRand,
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




ibuildSystem1WBAR <- function(){
  #set if worst, best, avrg or rand case
  WBAR <<- "_worst"
  #browser("demo2")
  #Create a blank system
  iNewSystem()

  #Create Household Tanks
  iHousehold_Single_7Day()
  iHousehold_family_7Day()
  iHousehold_shared4_7Day()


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

    #if i is odd then its time for a new output tank.

    if (i < Single) {
      caseIn <- paste0("Tank_Case_Domestic_UK_Single", WBAR)
    } else if (i < (Single + Family)) {
      caseIn <- paste0("Tank_Case_Domestic_UK_family4", WBAR)
    } else {
      caseIn <- paste0("Tank_Case_Domestic_UK_Shared4", WBAR)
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
      iAddNBS(tankPair = caseNameOut,caseNameOut,caseNameOut)

      #Next v
  }

  #report to Console
  iAddReportingforSystem1_2()
  tableName <- "demo_system1"
  iUpploadTabletoDb(tableName, new_system)

}

iBuildSystem2aWBAR <- function(){

  #set if worst, best, avrg or rand case
  WBAR <<- "_worst"
  #browser("demo2")
  #Create a blank system
  iNewSystem()

  #Create Household Tanks
  iHousehold_Single_7Day()
  iHousehold_family_7Day()
  iHousehold_shared4_7Day()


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

  ##################### Build Pairs to share an NBS #############################
  for (i in vec){
    #choose a case
    #if value is less than X create a case for a single household
    #if value is less than X2 create a case for a family household
    #if value is less than x3 create a case for a shared household

    #if i is odd then its time for a new output tank.

    if (i < Single) {caseIn <- paste0("Tank_Case_Domestic_UK_Single", WBAR)}
    else if (i < (Single + Family)) {caseIn <- paste0("Tank_Case_Domestic_UK_family4", WBAR)}
    else {caseIn <- paste0("Tank_Case_Domestic_UK_Shared4", WBAR)}



    #set the output to previous tank if i is even.
    if(i %% 2 == 0) {
      caseNameOut <- paste0("Tank_Pair", i, WBAR)
      v <- i
    } else {
      caseNameOut <- paste0("Tank_Pair", i-1, WBAR)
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
  }

  #browser("Append Case")
  #Now, for each unique tank, put it into an NBS
  df <- new_system
  df_subset <- df[grepl("Pair", df$output_to), ]
  uniqueTanks <- unique(df_subset$output_to)
  for(t in uniqueTanks){
    if(t != "Tank_Discharge") {
      caseNameIn <- t
      caseNameOut <- paste0("LommaGW1")
      iAddNBS(tankPair = t,caseNameIn,caseNameOut)
    }
  }


  #Now filter to only rows with LommaGW1 as casename.
  #Create a vector with every tank from Output
  ##################### Build 5s to share an NBS #############################
  df_subset2 <<- new_system[grepl("LGW1", new_system$output_to), ]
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
    if(v %% 5 == 0) {
      tankPair <- df_subset$output_to[v]
      iAddNBS(tankPair = caseNameOut,caseNameOut,caseNameOut)
      #browser("group to 5")
      caseNameOut <- paste0(df_subset2$output_to[v+1], "4th",WBAR)
    }

    #Next v
  }
  #browser("remainder")
  #Create one final NBS for any remaining Cases not in set of 5
  if(v %% 4 == 0) {
    dummy <- 1
  }else {
    #caseNameOut <- paste0(df_subset2$output_to[v], "4th",WBAR)
    tankPair <- df_subset$output_to[v]
    iAddNBS(tankPair = caseNameOut,caseNameOut,caseNameOut)

  }

  #Get all the tanks with "4th" in their name
  #subnewSys <<- new_system[new_system$casename == "4th", ]
  #x <- nrow(subnewSys)
  #for (v in 1:x){

  #}

  #Put final effluent into discharge tank
  grepStr <- paste0(WBAR,"4th",WBAR,"_LGW1", WBAR)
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
  tableName <- "demo_system2"
  iUpploadTabletoDb(tableName, new_system)
}

iBuildSystem2bWBAR <- function(){

  #set if worst, best, avrg or rand case
  WBAR <<- "_worst"
  #browser("demo2")
  #Create a blank system
  iNewSystem()

  #Create Household Tanks
  iHousehold_Single_7Day()
  iHousehold_family_7Day()
  iHousehold_shared4_7Day()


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

  ##################### Build Pairs to share an NBS #############################
  for (i in vec){
    #choose a case
    #if value is less than X create a case for a single household
    #if value is less than X2 create a case for a family household
    #if value is less than x3 create a case for a shared household

    #if i is odd then its time for a new output tank.

    if (i < Single) {caseIn <- paste0("Tank_Case_Domestic_UK_Single", WBAR)}
    else if (i < (Single + Family)) {caseIn <- paste0("Tank_Case_Domestic_UK_family4", WBAR)}
    else {caseIn <- paste0("Tank_Case_Domestic_UK_Shared4", WBAR)}



    #set the output to previous tank if i is even.
    if(i %% 2 == 0) {
      caseNameOut <- paste0("Tank_Pair", i, WBAR)
      v <- i
    } else {
      caseNameOut <- paste0("Tank_Pair", i-1, WBAR)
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
  }

  #browser("Append Case")
  #Now, for each unique tank, put it into an NBS
  df <- new_system
  df_subset <- df[grepl("Pair", df$output_to), ]
  uniqueTanks <- unique(df_subset$output_to)
  for(t in uniqueTanks){
    if(t != "Tank_Discharge") {
      caseNameIn <- t
      caseNameOut <- paste0("LommaGW1")
      iAddNBS(tankPair = t,caseNameIn,caseNameOut)
    }
  }

###############################################################################
#         THIS CODE LINKS THE OVERFLOW FROM THE FIRST NBS TO THE COMMON SECOND NBS
#         BY DIRECTING IT INTO THE SAME TANK AS THE TREATED WATER FROM EACH NBS
#         SO IF YOU WANTED TO GET OUTPUT ON THE EFFECTIVENESS OF THE FIRST ROW OF NBS
#         THAT WOULD NEED TO BE DONE BEFORE THIS PROCESS
#
#         NOTE THAT THIS COULD HAVE BEEN DONE BY iAddNBS INSTEAD
################################################################################

  # get the rows to change.
  rows <- which(new_system$nbs_device_id == "LGW1")
  #browser("overflow")
  for (rnum in rows){
    new_system$overflow[rnum] <<- new_system$output_to[rnum]
  }

########################### END link overflow to next NBS ######################
################################################################################

  #Now filter to only rows with LommaGW1 as casename.
  #Create a vector with every tank from Output
  ##################### Build 5s to share an NBS #############################
  df_subset2 <<- new_system[grepl("LGW1", new_system$output_to), ]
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
    if(v %% 5 == 0) {
      tankPair <- df_subset$output_to[v]
      iAddNBS(tankPair = caseNameOut,caseNameOut,caseNameOut)
      #browser("group to 5")
      caseNameOut <- paste0(df_subset2$output_to[v+1], "4th",WBAR)
    }

    #Next v
  }
  #browser("remainder")
  #Create one final NBS for any remaining Cases not in set of 5
  if(v %% 4 == 0) {
    dummy <- 1
  }else {
    #caseNameOut <- paste0(df_subset2$output_to[v], "4th",WBAR)
    tankPair <- df_subset$output_to[v]
    iAddNBS(tankPair = caseNameOut,caseNameOut,caseNameOut)

  }

  #Get all the tanks with "4th" in their name
  #subnewSys <<- new_system[new_system$casename == "4th", ]
  #x <- nrow(subnewSys)
  #for (v in 1:x){

  #}

  #Put final effluent into discharge tank
  grepStr <- paste0(WBAR,"4th",WBAR,"_LGW1", WBAR)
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

##########################################################################
################ Route Overflow Through Second NBS #######################

## Before completing the system we did not know the names of the NBS output tanks ##
## from the first row of NBS into which we need to add the overflow in order for it to
## be treated in the second NBS. Now we do it is to simply replace the relevant overflow
## entries for each NBS output tank.



  #report to Console
  iAddReportingforSystem1_2()
  tableName <- "demo_system2b"
  iUpploadTabletoDb(tableName, new_system)
}
