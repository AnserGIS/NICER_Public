
iNewSystem <- function(){

  #Create a new system bycopying Systemdf

  new_system <- Systemdf[0, ]

  #create a new Case row

  new_row <- data.frame(
    casename      = "Case0Background",
    nbs_device_id = "NA",
    time_start    = "1",
    end_time      = "2",
    link_time     = 0,
    output_to     = "Tank_Discharge",
    stringsAsFactors = FALSE
  )

  # Append the Case row to the new system
  new_system <- rbind(new_system, new_row)
  return(new_system)

}

iHousehold_Single_7Day <- function() {

###################### Create a baseload case with flowrate for single person household #####
  # Assume new_case is a one-row data frame with a column 'casename'
  case_name_to_add <- "Case_Domestic_UK_Single"

  # Check if the row already exists in loaddf
  if (!case_name_to_add %in% loaddf$casename) {
    #!!!!!!!!!!!!!!!!!! ONLY DO THIS IF THE CASE DOES NOT EXIST !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!


      #Copy the Case for the baseload
      new_case <- loaddf["Case_Domestic_UK", , drop = FALSE]

      #Append a new row with this case
      loaddf <- rbind(loaddf, "Case_Domestic_UK_Single" = new_case)

      #Add the new FlowRate for the type of household
      loaddf["Case_Domestic_UK_Single", "flowrate"] <- 52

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
  caseNameIn <- paste0("Case_Domestic_UK_Single", 1)
  caseNameOut <- paste0(caseNameIn, "_worst")
  new_row <- data.frame(
    casename      = caseNameIn,
    nbs_device_id = "NA",
    time_start    = 1,
    end_time      = 8,
    link_time     = 0,
    output_to     = caseNameIn,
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
  MaxLaundryDone <- 2
  iHousehold_AddLaundry(MaxDays,MinDays,MaxLaundryDone,caseNameOut)
}

iHousehold_family_7Day <- function() {

  ###################### Create a baseload case with flowrate for single person household #####
  # Assume new_case is a one-row data frame with a column 'casename'
  case_name_to_add <- "Case_Domestic_UK_Single"

  # Check if the row already exists in loaddf
  if (!case_name_to_add %in% loaddf$casename) {
    # Append new_case to loaddf
    #!!!!!!!!!!!!!!!!!! ONLY DO THIS IF THE CASE DOES NOT EXIST !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

    #Copy the Case for the baseload
    new_case <- loaddf["Case_Domestic_UK", , drop = FALSE]

    #Append a new row with this case
    loaddf <- rbind(loaddf, "Case_Domestic_UK_family4" = new_case)

    #Add the new FlowRate for the type of household
    loaddf["Case_Domestic_UK_family4", "flowrate"] <- 306
    #Set the id
    max_id <- max(loaddf$id, na.rm = TRUE)
    max_id <- max_id + 1
    loaddf["Case_Domestic_UK_family4", "id"] <- max_id

    #Set the Case name
    loaddf["Case_Domestic_UK_Single", "BookEndRef"] <- "Case_Domestic_UK_family4"



    ## !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

  } else {
    message("Row already exists, not appending.")
  }


  ################## This function creates a set of seven different tanks ##########
  ################## Create 7 Days with a base load ################################
  #create a new Case row
  caseNameIn <- paste0("Case_Domestic_UK_family4", 1)
  caseNameOut <- paste0(caseNameIn, "_worst")
  new_row <- data.frame(
    casename      = caseNameIn,
    nbs_device_id = "NA",
    time_start    = 1,
    end_time      = 8,
    link_time     = 0,
    output_to     = caseNameIn,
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
  MaxLaundryDone <- 4
  iHousehold_AddLaundry(MaxDays,MinDays,MaxLaundryDone,caseNameOut)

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
    loaddf <- rbind(loaddf, "Case_Domestic_UK_Shared4" = new_case)

    #Add the new FlowRate for the type of household
    loaddf["Case_Domestic_UK_Shared4", "flowrate"] <- 400
    #Set the id
    max_id <- max(loaddf$id, na.rm = TRUE)
    max_id <- max_id + 1
    loaddf["Case_Domestic_UK_Shared4", "id"] <- max_id

    #Set the Case name
    loaddf["Case_Domestic_UK_Shared4", "BookEndRef"] <- "Case_Domestic_UK_Shared4"



    ## !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

  } else {
    message("Row already exists, not appending.")
  }


  ################## This function creates a set of seven different tanks ##########
  ################## Create 7 Days with a base load ################################
  #create a new Case row
  caseNameIn <- paste0("Case_Domestic_UK_Shared4", 1)
  caseNameOut <- paste0(caseNameIn, "_worst")
  new_row <- data.frame(
    casename      = caseNameIn,
    nbs_device_id = "NA",
    time_start    = 1,
    end_time      = 8,
    link_time     = 0,
    output_to     = caseNameIn,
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
  MaxLaundryDone <- 7
  iHousehold_AddLaundry(MaxDays,MinDays,MaxLaundryDone,caseNameOut)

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

  #set.seed(123)  # optional, for reproducibility
  vec <- sample(MinDays:MaxDays, MaxShowersTaken, replace = FALSE)
  vec

  #loop over the vector and add a showever to each selected day
  for (v in vec) {

    #create a new Case row

    new_row <- data.frame(
      casename      = "Case_BathOrShower_Vol_Denmark",
      nbs_device_id = "NA",
      time_start    = v,
      end_time      = v,
      link_time     = 0,
      output_to     = caseNameOut,
      stringsAsFactors = FALSE
    )

    # Append the Case row to the new system
    new_system <<- rbind(new_system, new_row)
  }

}

iAddNBS <- function(MaxDays,MinDays,caseNameIn,caseNameOut){

caseNameIn <- "Case_Domestic_UK_Single1_worst"
caseNameOut <- paste0(caseNameIn, "_worst")
caseNameIn <- caseNameOut
caseNameOut <- paste0("Tank_", caseNameOut, "LommaGW1_worst")
new_row <- data.frame(
  casename      = caseNameIn,
  nbs_device_id = "LGW1",
  time_start    = "",
  end_time      = "",
  link_time     = 0,
  output_to     = caseNameIn,
  stringsAsFactors = FALSE
)

# Append the Case row to the new system
new_system <<- rbind(new_system, new_row)

}

iAddReporting <- function(MaxDays,MinDays,caseNameIn,caseNameOut){

  #Put the last Tank in to Tank Discharge
  caseNameIn <- "Case_Domestic_UK_Single1_worst"
  caseNameOut <- paste0("Tank_Discharge")
    new_row <- data.frame(
    casename      = caseNameIn,
    nbs_device_id = "LGW1",
    time_start    = "",
    end_time      = "",
    link_time     = 0,
    output_to     = caseNameOut,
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
    stringsAsFactors = FALSE
  )

  # Append the Case row to the new system
  new_system <<- rbind(new_system, new_row)


}

