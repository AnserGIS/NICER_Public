###########################################################################
###########################################################################
###                                                                     ###
### ICE.Main3.R: Recieves the Case/Tank/NBS from System and applies it  ###
###                                                                     ###
###########################################################################
###########################################################################


#This  code will recieve the Case/Tank/NBS from the system and either mix the tanks together
#or extract some of the pollutants accroding to which type of NBS selected..

NICE.Main3.CaseHandler <- function(CaseEnum, TimeStart, TimeStep, dfSysTanks, CaseOutPut, loadsf, Absdf, sysRowInt) {

  #Reset  #Parameters


  #browser(text = "MainCase")
  loadTracker <- loaddf
  FlowIn <- FlowRateIn
  FlowOut <- FlowCapacity
  #TimeStep <- 0
  Saturation <- 0
  Saturation <- 0
  TimeStepMax <- 3
  Remainder <- -1
  Overflow <- -1
  #returnflow <- FALSE
  Mixer <- 0
  XPL <- 0

  #XPL is whatever the base x axis is on a segmented model,
  #which has the break points. In this code it is assumed to be ProcessedLiters
  XPLStart <- 0
  XPLEnd <- 0



  ################################### TANK SET UP ################################
  #browser(text= 'tank set up')
  #Set Up Tank ready for outflow

  if(CaseIndependence == TRUE){#resets tank name so new tank will be created
    #browser(text = "tankName")
    #Because Cases may be leaf nodes on the System tree they can be independent of
    #any prior processing (or even a whole new tree)
    tankName <- NULL} else {
    }


  if(IOSwitch == 0){  #legacy !!!!!!!!!REMOVE!!!!!!!!!!!


    #Vol 1 from Loadings

    aTankVol <- 0

    #Find the relevant tank by name from

    dfSysTanks <- dfSysTanks
    dfSysTanksIndex <- nrow(dfSysTanks)
    #lastTankColIndex <- grep("^TankCol$", colnames(dfSysTanks))
    #lastTankSubIndex <- grep("^subTankCol$", colnames(dfSysTanks))

    #dfSysTanksIndex <- nrow(dfSysTanks)
    CaseSysTankNameIndex <- grep("Output.to", colnames(Systemdf))
    CaseSysTankName <- Systemdf[sysRowInt, CaseSysTankNameIndex ] #Get the name of the tank which should receive the effluent


    #lastTankName <- dfSysTanks[dfSysTanksIndex, lastTankColIndex]
    #lastTankSub  <- dfSysTanks[dfSysTanksIndex, lastTankSubIndex]
    lastTank = subset(dfSysTanks, TankCol == CaseSysTankName)
    lastTankRowIndex <- which(dfSysTanks$TankCol == CaseSysTankName)

    aTankTotVolIndex <- grep("^TotalVolume$", colnames(lastTank))

    aTankVol <- lastTank[1, aTankTotVolIndex]

    #Check available volume in lastTank
    AddFromaTank <- 0

    FlowRateIndex <- grep("^FlowRate$", colnames(loadTracker))
    #browser("Case Independence")


    # Loop over the loadings in loadtracker and mix with the tank water
    LoadEnumMax <- ncol(loadTracker)
    LoadEnum <- 1
    #browser("Start Case Load Loop")
    while (LoadEnum <= (FlowRateIndex -1)) {

      Load1 <- (loadTracker [CaseEnum, LoadEnum])
      Vol1 <- loadTracker[CaseEnum, FlowRateIndex]

      if (length(lastTankRowIndex) > 0) {
        Load2 <- lastTank[[1,2]][[TimeStep, LoadEnum]]
        if(LoadEnum == 1){
          VolIndex <- length(lastTank[[1,2]][1,])
          Vol2 <-lastTank[[1,2]][[TimeStep, VolIndex]]
        } else {
          Vol2 <- 0
        }


        mixedLoadList <- iMix(Vol1, Load1, Vol2, Load2)
        mixedLoading <- mixedLoadList[[1]]
        mixedVol <- mixedLoadList[[2]]


        loadTracker[CaseEnum, LoadEnum] <- mixedLoading
        loadTracker[CaseEnum, FlowRateIndex] <- mixedVol

        dfSysTanks[[lastTankRowIndex,2]][TimeStep, LoadEnum] <- mixedLoading
        templist <-  colnames(dfSysTanks[[1,2]])
        aTankVolIndex <- grep("^TotalVolume$", colnames(dfSysTanks))
        aTankmyDFTotVolIndex <- grep("^TotalVolume$", templist)


        # If this is the first loading AND the first water arriving in the tank for that time step, then either set the total volume to this Cases flow rate (for an independent Case) or add to the existing total volume
        #the flow rate from the new case..
        #browser("Case Update System Tanks if load Enum 1")
        if(LoadEnum == 1) #Manage the volum to be added per TIME STEP (NOT PER CASE OR PER LOADING)
        {
          CaseOutTankIndex <- which(dfSysTanks$TankCol == CaseSysTankName)
          if(is.na(dfSysTanks[[CaseOutTankIndex,2]][TimeStep,  aTankmyDFTotVolIndex])) {#This is the first loop for the tank at that time step
            #Continue with the from previous case
            dfSysTanks[[CaseOutTankIndex,2]][TimeStep,  aTankmyDFTotVolIndex] <- mixedVol

          } else {# add to the volume already there
            dfSysTanks[[CaseOutTankIndex,2]][TimeStep,  aTankmyDFTotVolIndex] <- mixedVol  #Turns out no need to add as iMix does this.
          }

        }


        #  Update to Total Tank Volume HERE but only if loadEnum = 1
        if(LoadEnum == 1){
          dfSysTanks[CaseEnum, aTankVolIndex] <- mixedVol #old added to new in iMix
        }

        print(dfSysTanks[[CaseOutTankIndex,2]][TimeStep, LoadEnum])


      } else {
        #browser("Case Update System Tanks if load Enum <> 1")
        #Add tank
        #debug(iTank)
        #browser("I tank 1 start")
        dfSysTanks <- iTank(CaseSysTankName, CaseOutPut, CaseEnum, MixSwitch, IOSwitch, dfSysTanks, Load1, Vol1, TimeStep, LoadEnum)
        #browser("I tank 1 end")
        CaseOutTankIndex <- which(dfSysTanks$TankCol == CaseSysTankName)

        loadTracker[CaseEnum, LoadEnum] <- Load1
        loadTracker[CaseEnum, FlowRateIndex] <- Vol1

        dfSysTanks[[CaseOutTankIndex,2]][TimeStep, LoadEnum] <- Load1
        templist <-  colnames(dfSysTanks[[1,2]])
        aTankVolIndex <- grep("^TotalVolume$", colnames(dfSysTanks))
        aTankmyDFTotVolIndex <- grep("^TotalVolume$", templist)


        # If this is the first loading AND the first water arriving in the tank for that time step, then either set the total volume to this Cases flow rate (for an independent Case) or add to the existing total volume
        #the flow rate from the new case..
        if(LoadEnum == 1) #Manage the volum to be added per TIME STEP (NOT PER CASE OR PER LOADING)
        {
          CaseOutTankIndex <- which(dfSysTanks$TankCol == CaseSysTankName)
          if(is.na(dfSysTanks[[CaseOutTankIndex,2]][TimeStep,  aTankmyDFTotVolIndex])) {#This is the first loop for the tank at that time step
            #Continue with the from previous case
            dfSysTanks[[CaseOutTankIndex,2]][TimeStep,  aTankmyDFTotVolIndex] <- Vol1

          } else {# add to the volume already there
            dfSysTanks[[CaseOutTankIndex,2]][TimeStep,  aTankmyDFTotVolIndex] <- dfSysTanks[[CaseOutTankIndex,2]][TimeStep-1,  aTankmyDFTotVolIndex] + Vol1
          }

        }


        #  ADD to Total Tank Volume HERE but only if loadEnum = 1
        if(LoadEnum == 1){
          dfSysTanks[CaseEnum, aTankVolIndex] <- dfSysTanks[TimeStep, aTankVolIndex] + Vol1
        }

        print(dfSysTanks[[1,2]][TimeStep, LoadEnum])
      }



      LoadEnum <- LoadEnum + 1
    }

  }
  #browser("LoadLoopEnd")
  ############ NBS Device Setup ##################################################

  if (DeviceIndependence == TRUE){XLPStart <- 0} else {XLPStart <- XLPEnd}

  #Find ther NBS absraction infor for the NBSDevice for this CASE
  loadNBSDevIndex <- grep("NBSDeviceID", colnames(Systemdf))
  NBSDeviceID <- Systemdf[sysRowInt,loadNBSDevIndex]
  NBSDeviceIndex <- grep(NBSDeviceID, rownames(Absdf))


  #Get the flow capacity for the NBSDe
  NBSDeviceCapacityIndex <- grep("CAPACITY", colnames(Absdf))
  FlowCapacity <- as.numeric(Absdf[NBSDeviceIndex, NBSDeviceCapacityIndex])

  #Get the NBSDeviceType
  NBSDeviceTypeIndex <- grep("DeviceType", colnames(Absdf))
  NBSDevType <- Absdf[NBSDeviceIndex, NBSDeviceTypeIndex]


  Remainder <- -1
  FirstPass <- 0


  ##################### END OF NICE.MAIN.CASELOOP  ######################################
  return(dfSysTanks)
  #browser("LoadLoopEnd")

}

NICE.Main.TimeSteploop <- function(CaseEnum, TimeStart, TimeStep) {

  # #browser(text= 'Timestep')
  #
  #
  # if (Remainder > -1)
  # {FlowIn <- (Remainder + FlowRateIn)} else {
  #   FlowIn <- FlowRateIn}
  #
  #
  #
  # if (FlowIn > FlowCapacity) {
  #   Overflow <- (FlowIn - FlowCapacity)
  #   FlowIn <- FlowCapacity
  #
  #   # direct the overflow to the the overFlowTank
  #   LoadEnumMax <- ncol(loadTracker)
  #   LoadEnum <- 1
  #
  #   FlowRateIndex <- grep("FlowRate", colnames(loaddf))
  #
  #
  #   while (LoadEnum <= (FlowRateIndex -1)) {
  #     #Addthe
  #     overFlowTank[CaseEnum, LoadEnum] <- loadTracker[CaseEnum, LoadEnum]
  #     LoadEnum <- (LoadEnum + 1)}
  #   #Then sum the volume per time step, no need to iMIX as the loadings are the same within Cases
  #   overFlowTotVolIndex <- grep("^TotalVolume$", colnames(overFlowTank))
  #   overFlowTank[CaseEnum, overFlowTotVolIndex] <- (overFlowTank[CaseEnum, overFlowTotVolIndex] + FlowIn)
  # }
  #
  # XPLEnd <- XPLStart + FlowIn #For use in Segmented or as condition
  #
  #
  #
  # #Calculate Change in Loadings
  #
  # LoadEnumMax <- ncol(loadTracker)
  # LoadEnum <- 1
  #
  # FlowRateIndex <- grep("FlowRate", colnames(loaddf))
  #
  # # CALL Loadloop pass, CaseEnum, TimeStart, TimeStep
  # #############################################################




}

NICE.Main3.NBSImpactCalc <- function(CaseLoad, TimeStart, TimeStep, NBSDeviceIndex, Absdf, Systemdf, dfSysTanks, CaseOutPut, NBSDeviceOutputTo, NBSSystemdfIndex) {


  ####################################################################################
  #################### LOADING LOOP ##################################################
  ####################################################################################
  LoadEnum <- 1
  #browser('Start of NBSImpactCalc')

  if(is.list(CaseLoad)){CaseLoadM <- CaseLoad[[1]]} else {CaseLoadM <- CaseLoad}
  #browser("FlowRate Grepper")
  FlowRateIndex <- grep("^FlowRate$", colnames(CaseLoadM))
  Absdf1 <- Absdf
  Absdf <- Absdf1
  Systedf1 <- Systemdf
  CaseOutPut1 <- CaseOutPut
  NBSDeviceOutputTo1 <- NBSDeviceOutputTo

  #Temporary Hard Code for ReCycles
  Cycle <- 1 #Take this from System Table  TODO

  #GET THE NBSDev
  AbsdfDevTypeIndex <- grep("^DeviceType$", colnames(Absdf))
  NBSDevType <- Absdf[NBSDeviceIndex, AbsdfDevTypeIndex]

  #Handle Overflow
  #OverflowIndex <- grep("^Overflow$", colnames(CaseLoadM))
  #OverflowTankName <- Systemdf[NBSDeviceIndex, OverflowIndex]

  #Get the capacity of the NBS
  #browser("NBS Capacity")
  AbsdfCapacityIndex <- grep("^CAPACITY$", colnames(Absdf))
  NBSCapacity <- Absdf[NBSDeviceIndex, AbsdfCapacityIndex]
  NBSCapacity <- as.numeric(NBSCapacity)
  if(length(NBSCapacity)==0) {NBSCapacity <- 1000000000}
  if(is.null(NBSCapacity)) {NBSCapacity <- 1000000000}
  if(is.na(NBSCapacity)){ NBSCapacity <- 1000000000}  #Make Capcacity default to "infinite"
  #browser("overflow")
  ####################################### OVER FLOW START ###############################
  #################################################################################

  #Iterate through CaseLoadM to transfer overflow to overflow tank###################

  tankName <- NBSDeviceOutputTo
  if(tankName == "HF1"){
    browser("tankName")
  }
  #debug(iTank)
  Load1 <- 0
  Vol1 <- 0

  CaseLoadMTotVolIndex <- grep("^TotalVolume$", colnames(CaseLoadM))


  CaseLoadMIndex1 <- 1
  CaseLoadMIndex2 <- 1

  TimeStepHold <- TimeStep

  CaseLoadMIndex1 <- TimeStep


  while (CaseLoadMIndex1 <= length(CaseLoadM[,1])) {  #Loop Each Time Step P#
    #browser('CaseLoadM Loop1')
    TimeStep <- CaseLoadMIndex1  #Temp time stem just to loop through for overflow

    CaseLoadMTotalVolume <- CaseLoadM[CaseLoadMIndex1, CaseLoadMTotVolIndex]
    if(is.na(CaseLoadMTotalVolume)) { } else {


      ##########################################################################
      ##########################################################################


      overflowvol <- CaseLoadMTotalVolume - NBSCapacity
      CaseLoadM[CaseLoadMIndex1, CaseLoadMTotVolIndex] <- NBSCapacity # !!!! VIP VIP VIP !!! Reduce the loading to Capacity

      if(overflowvol < 0) overflowvol <- 0

      if(overflowvol > 0){  # skip overflow step if no overflow found.    NB : Overflow tank could be empty!!!!!  VIP

        CaseLoadMIndex2 <- 1
        while (CaseLoadMIndex2 <= length(CaseLoadM[1,])){ #Loop Each Load
          #browser('CaseLoadM Loop2')
          if(is.na(CaseLoadM[CaseLoadMIndex1, CaseLoadMIndex2])){ NoLoad <- 1} else {
            LoadEnum <- as.integer(CaseLoadMIndex2)


            if(CaseLoadMIndex2 == CaseLoadMTotVolIndex){  #update the volume
              #Move over flow from CaseLoad to Overflow tank
              #if the tank contains water for that time step iTank will mix them.
              # Load1 <- 0
              # Vol1 <- overflowvol
              # browser("i tank 2")
              #
              #
              # dfSysTanksPlusoverflow <- iTank(tankName, CaseOutPut, CaseEnum, MixSwitch, IOSwitch, dfSysTanks, Load1, Vol1, TimeStep, LoadEnum)
              # dfSysTanks <- dfSysTanksPlusoverflow

              Test <- 1 # DO NOTHING



            }else{ #Copy loadings over AS CONCENTRATIONS i.e. not proportional to volume
              #if the tank contains values for that time stop iTank will mix them.

              Load1 <- CaseLoadM[CaseLoadMIndex1, CaseLoadMIndex2]
              Vol1 <- overflowvol

              dfSysTanksPlusoverflow <- iTank(tankName, CaseOutPut, CaseEnum, MixSwitch, IOSwitch, dfSysTanks, Load1, Vol1, TimeStep, LoadEnum)

              #Test if a new tank waqs added

              dfSysTanksLength <- length(dfSysTanks[,1])
              dfSysTanksPlusoverflowlength <- length(dfSysTanksPlusoverflow[,1])
              if(is.null(dfSysTanksLength)){
                #Both are null so make the asame as a new row
                dfSysTanksLength <- 0
                dfSysTanksPlusoverflowlength <- 1
              }


              dfSysTanks <- dfSysTanksPlusoverflow

              if (dfSysTanksLength < dfSysTanksPlusoverflowlength) {
                # If this is the first loading AND the first water arriving in the tank for that time step, then either set the total volume to this Cases flow rate (for an independent Case) or add to the existing total volume
                #the flow rate from the new case..
                if(LoadEnum == 1) { #Manage the volum to be added per TIME STEP (NOT PER CASE OR PER LOADING)
                  #browser("start Load Loop for overflow tank")
                  dfSysTanksIndex <- which(dfSysTanks$TankCol == tankName)
                  templist <-  colnames(dfSysTanks[[1,2]])
                  aTankVolIndex <- grep("^TotalVolume$", colnames(dfSysTanks))
                  aTankmyDFTotVolIndex <- grep("^TotalVolume$", templist)

                  Vol2  <- dfSysTanks[[dfSysTanksIndex,2]][CaseLoadMIndex1, aTankmyDFTotVolIndex]
                  dfSysTanks <- dfSysTanksPlusoverflow
                  Load2 <- dfSysTanks[[dfSysTanksIndex,2]][CaseLoadMIndex1, LoadEnum]


                  mixedLoadList <- iMix(Vol1, Load1, Vol2, Load2)
                  mixedLoad <- as.numeric(mixedLoadList[[1]])
                  mixedVol <- as.numeric(mixedLoadList[[2]])



                  # Update SysTank
                  dfSysTanks[[dfSysTanksIndex,2]][CaseLoadMIndex1, LoadEnum] <- mixedLoad


                  if(is.na(dfSysTanks[[dfSysTanksIndex,2]][CaseLoadMIndex1,  aTankmyDFTotVolIndex])) {#This is the first loop for the tank at that time step
                    #Continue with the from previous case
                    dfSysTanks[[dfSysTanksIndex,2]][CaseLoadMIndex1,  aTankmyDFTotVolIndex] <- Vol1

                  } else {# add to the volume already there
                    dfSysTanks[[dfSysTanksIndex,2]][CaseLoadMIndex1,  aTankmyDFTotVolIndex] <- dfSysTanks[[1,2]][CaseLoadMIndex1,  aTankmyDFTotVolIndex] + Vol1
                  }
                }

              }




            }


          } #End If is.na loadEnum
          CaseLoadMIndex2 <- CaseLoadMIndex2 +1 }
      }# No Overflow

      ###########################################################################
      ##########################################################################

    }

    CaseLoadMIndex1 <- CaseLoadMIndex1 + 1}
  #Caclulate the amount of overflow and the amount treated (least than or equal to capacity)

  #Returm tp global TimeStep
  TimeStep <- TimeStepHold


  ############################ OVER FLOW END ###################################
  ##############################################################################


  ##############################################################################
  ##################### NBS START ##############################################
  ##############################################################################


  ###################### Accumulation Phase ####################################


  #1) Check if NBS has a start time in the system table
  if(is.null(Systemdf$StartTime[NBSSystemdfIndex])){temp <- 1} else {


    if(is.na(Systemdf$StartTime[NBSSystemdfIndex])){ temp <- 1 } else
    {

      #2) If the start time is not immediate, accumulate the effluent until the start time
      #using iMix and set the prior timee step loadings to 0
      i <- 1
      if(Systemdf$StartTime[NBSSystemdfIndex] > 0) {

        while(i < NBSSystemdfIndex){  #For each  time step prior to the start time of the NBS

          #For each loading move accumulate to the next time step.
          j <- 1
          while (j <= (FlowRateIndex -1)) {

            CaseLoadM[i+1, j] <- CaseLoadM[i, j]  # Accumulate
            CaseLoadM[i+1, j] <- 0 #Empty the prior timestep

            CaseLoadM[i+1, CaseLoadMTotVolIndex] <- CaseLoadM[i, CaseLoadMTotVolIndex] #Accumulate Water
            CaseLoadM[i+1, CaseLoadMTotVolIndex] <- 0 # Empty prior timestep
            j <- j+1
          }

          i <- i +1}
      }

    } #end not NA
  } #end not null




  #################### Cleaning Phase ##########################################

  #browser('Start of LoadLoop for NBS Device')
  LoadEnum <- 1


  while (LoadEnum <= (FlowRateIndex -1)) {    #LOADING LOOP for NBSImpactCalc

    loadingName <- colnames(CaseLoadM)[LoadEnum]

    # Cycle and update CaseLoad until cycles complete, then pass CaseLoad On
    #browser("Check if Case Load Exists before applying to the NBS Device ")
    if(is.null(CaseLoadM[TimeStep, LoadEnum]))  {caseloadisnull <- 1} else
      if(is.na(CaseLoadM[TimeStep, LoadEnum])) {caseloadisna <- 1} else {
        if (CaseLoadM[TimeStep, LoadEnum] > 0) {
          Cycle <- 1  #!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! HARD CODED, Should come from System table
          #browser("Cycle Loop Start")
          while (Cycle > 0){  #How many times to cycle the effluent through the NBS PER TIME STEP
            #browser("Case Load Exists and Cycle > 0")

            ################## Types are case sensitive !!!!!!!!!!!!!!!! ###########
            ###################################################################################################### SWITCH HERE FOR OTHER DEVICE TEMPLATES
            if (NBSDevType == "simple.filter") {
              #browser("Simple Filt")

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

                loadExtract <- ((CaseLoadM[TimeStep, LoadEnum] / 100) * AbsValRand)

              } else if (grepl(":", Absdf[NBSDeviceIndex, LoadEnum] , fixed=TRUE)) {
                #Calculate a random value in the range.

                testString <- "80:90"
                AbsStr <- str_split(Absdf[NBSDeviceIndex, LoadEnum], ":", n = Inf, simplify = FALSE)
                AbsMin <- as.numeric(AbsStr[[1]][1])
                AbsMax <- as.numeric(AbsStr[[1]][2])

                AbsValRand <- runif(1, min=AbsMin, max=AbsMax)

                loadExtract <- ((CaseLoadM[TimeStep, LoadEnum] / 100) * AbsValRand)

              } else if(grepl("&", Absdf[NBSDeviceIndex, LoadEnum] , fixed=TRUE)) {
                # Assume the second term is the actual standard deviation
                testString <- "80&20.1"

                AbsStr <- str_split(Absdf[NBSDeviceIndex, LoadEnum], "&", n = Inf, simplify = FALSE)
                AbsMean <- as.numeric(AbsStr[[1]][1])
                AbsSD <- as.numeric(AbsStr[[1]][2])
                AbsValRand <- rnorm(1, AbsMean, AbsSD)

                loadExtract <- ((CaseLoadM[TimeStep, LoadEnum] / 100) * AbsValRand)

              } else {

                loadExtract <- ((CaseLoadM[TimeStep, LoadEnum] / 100) * as.numeric(Absdf[NBSDeviceIndex, LoadEnum])) } ####  Abstraction point with Reciculate

            }



            if (NBSDevType == "lm.filter") {

              #retrieve the model

              #https://stackoverflow.com/questions/1395115/storing-r-objects-in-a-relational-database

              zz<-textConnection('tempConnection', 'wb')
              TEXT <- ''
              TEXT <- Absdf[NBSDeviceIndex, LoadEnum] #TEXT <- Absdf[CaseEnum, LoadEnum]
              if(is.na(TEXT)){} else {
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

                #loop over each condition and get its value from the SYSTEM TABLE table.
                # THIS CANNOT BE SET PER CASE AS MUTLIPLE CASES MAY BE COMBINED.
                Conditional_index <- 0
                for (i in 2: length(Conditions)) {

                  ConditionName <- names(Conditions)[i]
                  Conditional_index <- grep(ConditionName, colnames(loaddf))
                  Conditions[i] <- Systemdf[CaseEnum, Conditional_index]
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

                loadExtract <- ((CaseLoadM[TimeStep, LoadEnum] / 100) * AbstractionPercent)
                #loadExtract <- ((loadTracker [CaseEnum, LoadEnum] / 100) * AbstractionPercent)

              }


            }

            if (NBSDevType == "glm.Filter") {


              #retrieve the model

              #https://stackoverflow.com/questions/1395115/storing-r-objects-in-a-relational-database

              zz<-textConnection('tempConnection', 'wb')
              TEXT <- ""
              TEXT <- Absdf[NBSDeviceIndex, LoadEnum]  # Absdf[CaseEnum, LoadEnum]
              if(TEXT != ""){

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

                  # ConditionName <- names(Conditions)[i]
                  # Conditional_index <- grep(ConditionName, colnames(loaddf))
                  # Conditions[i] <- loaddf[CaseEnum, Conditional_index] #NB Error once itruns out of matchable columns.
                  ConditionName <- names(Conditions)[i]
                  Conditional_index <- grep(ConditionName, colnames(loaddf))
                  Conditions[i] <- Systemdf[CaseEnum, Conditional_index]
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


            #browser("NBS Applied, about to record result")
            #loadTracker [CaseEnum, LoadEnum] <-  loadTracker [CaseEnum, LoadEnum] - loadExtract
            if(exists("loadExtract")){

              if(is.na(loadExtract)){loadExtract <- 0} # Set load Extract to zero if there is no effect of device on that loading
              if(loadExtract > CaseLoadM[TimeStep, LoadEnum] ) {loadExtract <- CaseLoadM[TimeStep, LoadEnum]} #Cannot have negative loading

              CaseLoadM[TimeStep, LoadEnum] <- CaseLoadM[TimeStep, LoadEnum] - loadExtract # '[red] @Purple Update the loadings  !!! VIP VIP VIP !!!



            } else {loadExtract <- 0}
            print(loadExtract)


            #loadExtract <- 0

            ########################################################################
            ##########  UPDATE TANK ARRAY HERE
            ########################################################################
            #CaseOutPut[[1,2]][TimeStep,LoadEnum] <- loadTracker [CaseEnum, LoadEnum]
            #x <- NULL
            #x <- length(CaseOutPut[[1,2]][1,])
            #CaseOutPut[[1,2]][TimeStep,x] < - TimeStart + TimeStep - 1


            Cycle <- Cycle - 1
          } # End Cycle Loop
          print(CaseLoadM)
          #browser("Cycle Done")
        } #End of Case Lood if
      }

    ################################################################################
    ##################### Bi PRODUCTS   ############################################
    ################################################################################


    # #Output BiProducts
    # if(BiPRatSwitch <- TRUE) {
    #   #Get the Columns in the BIPRatioTable with common Field Name element
    #   browser(text = "BiP")
    #   loadingsColNames <- colnames(loadTracker)
    #   loadingName <- loadingsColNames[LoadEnum]
    #   loadingBiPIndex <- grep(loadingName, colnames(BiPRatioTable))
    #
    #   #Multiple the loadExtract by the ratio in BiPRatioTable and add to BiPTable
    #   i <- 0
    #
    #   for (i in loadingBiPIndex){
    #     BiPTable[CaseEnum, i] <- BiPTable[CaseEnum,i] + (loadExtract * BiPRatioTable[CaseEnum, i])
    #   }
    #
    # }

    #} close for if reciculate 283

    LoadEnum <- LoadEnum + 1 }


  ##############################################################################
  ###################### NBS END ###############################################
  ##############################################################################

  #browser('NBS Load Loop Completed')

  NBSCalcOutList <- list(dfSysTanks, CaseLoadM)

  return(NBSCalcOutList)

}

Nice.Main3.TankMixer <- function(sourceTankName, targetTankName, dfSysTanks,timelag) {

  #for each time step in tank1, for lead lcading in tank 1, call iTank with tanke name <- tank 2
  #Apply lag

  sourceTankIndex <- which(dfSysTanks$TankCol == sourceTankName)
  targetTankIndex <- which(dfSysTanks$TankCol == targetTankName)

  # TANK 2 IS THE TARGET

  #
  # CaseTankColIndex <- grep("^TankCol$", colnames(dfSysTanks))
  # CaseTank = subset(dfSysTanks, TankCol == sysRowName)
  # SysTankCaseIndex <- which(dfSysTanks$TankCol == sysRowName)
  #
  # #Get the loadings
  # CaseLoad <- CaseTank['loadArray'][1,1]
  #

  #browser("Get source Tank")
  sourceTank <- dfSysTanks['loadArray'][sourceTankIndex ,1]


  tank1CaseLoadM <- sourceTank[[1]]
  #tank2CaseLoadM <- tank2[[1]]

  CaseLoadMTotVolIndex <- grep("^TotalVolume$", colnames(tank1CaseLoadM))

  CaseLoadMIndex1 <- 1
  CaseLoadMIndex2 <- 1

  while (CaseLoadMIndex1 <= length(tank1CaseLoadM[,1])) {  #Loop Each Time Step P#
    #browser('CaseLoadM Loop1')
    TimeStep <- CaseLoadMIndex1  #Temp time stem just to loop through for overflow

    CaseLoadMTotalVolume <- tank1CaseLoadM[CaseLoadMIndex1, CaseLoadMTotVolIndex]
    if(is.na(CaseLoadMTotalVolume)) { } else {

      CaseLoadMIndex2 <- 1
      while (CaseLoadMIndex2 <= length(tank1CaseLoadM[1,])){ #Loop Each Load
        #browser('tank1CaseLoadM Loop2')
        if(is.na(tank1CaseLoadM[CaseLoadMIndex1, CaseLoadMIndex2])){ NoLoad <- 1} else {
          LoadEnum <- as.integer(CaseLoadMIndex2)


          if(CaseLoadMIndex2 == CaseLoadMTotVolIndex){
            Test <- 1 # DO NOTHING

          }  else {
            # Mix the laodings via iTank

            Load1 <- tank1CaseLoadM[CaseLoadMIndex1, CaseLoadMIndex2]
            Vol1 <-  tank1CaseLoadM[CaseLoadMIndex1, CaseLoadMTotVolIndex]

            dfSysTanksPlusmixedTankOut <- iTank(targetTankName, CaseOutPut, CaseEnum, MixSwitch, IOSwitch, dfSysTanks, Load1, Vol1, TimeStep, LoadEnum)

            #Test if a new tank waqs added

            dfSysTanksLength <- length(dfSysTanks[,1])
            dfSysTanksPlusmixedTankOutlength <- length(dfSysTanksPlusmixedTankOut[,1])
            if(is.null(dfSysTanksLength)){
              #Both are null so make the asame as a new row
              dfSysTanksLength <- 0
              dfSysTanksPlusmixedTankOutlength <- 1
            }


            dfSysTanks <- dfSysTanksPlusmixedTankOut

            #if (dfSysTanksLength < dfSysTanksPlusmixedTankOutlength) {
            # If this is the first loading AND the first water arriving in the tank for that time step, then either set the total volume to this Cases flow rate (for an independent Case) or add to the existing total volume
            # #the flow rate from the new case..
            # if(LoadEnum == 1) { #Manage the volum to be added per TIME STEP (NOT PER CASE OR PER LOADING)
            #   #browser("start Load Loop for overflow tank")
            #
            #   # browser("Vol2 Temp Check")
            #   # dfSysTanksRowIndex <- which(dfSysTanks$TankCol == targetTankName)
            #   # templist <-  colnames(dfSysTanks[[1,2]])
            #   # aTankVolIndex <- grep("^TotalVolume$", colnames(dfSysTanks))
            #   # aTankmyDFTotVolIndex <- grep("^TotalVolume$", templist)
            #
            #   # Vol2  <- dfSysTanks[[dfSysTanksRowIndex,2]][CaseLoadMIndex1, aTankmyDFTotVolIndex]
            #   # #dfSysTanks <- mixedTankOut
            #   # Load2 <- dfSysTanks[[dfSysTanksRowIndex,2]][CaseLoadMIndex1, LoadEnum]
            #   #
            #   #
            #   # mixedLoadList <- iMix(Vol1, Load1, Vol2, Load2)
            #   # mixedLoad <- as.numeric(mixedLoadList[[1]])
            #   # mixedVol <- as.numeric(mixedLoadList[[2]])
            #   #
            #   #
            #   #
            #   # # Update SysTank
            #   # dfSysTanks[[dfSysTanksIndex,2]][CaseLoadMIndex1, LoadEnum] <- mixedLoad
            #
            #   browser("vol update check")
            #   if(is.na(dfSysTanks[[targetTankIndex,2]][CaseLoadMIndex1,  CaseLoadMTotVolIndex])) {#This is the first loop for the tank at that time step
            #     #Continue with the from previous case
            #     dfSysTanks[[targetTankIndex,2]][CaseLoadMIndex1,  CaseLoadMTotVolIndex] <- Vol1
            #
            #   } else {# add to the volume already there
            #     dfSysTanks[[targetTankIndex,2]][CaseLoadMIndex1,  CaseLoadMTotVolIndex] <- dfSysTanks[[1,2]][sourceTankIndex,  CaseLoadMTotVolIndex] + Vol1
            #   }
            # }

            #}




          }


        } #End If is.na loadEnum
        CaseLoadMIndex2 <- CaseLoadMIndex2 +1 }


      ###########################################################################
      ##########################################################################

    }
    #browser("CaseLoadIndex1 Loop Time Steps")
    CaseLoadMIndex1 <- CaseLoadMIndex1 + 1}
  #browser("End of TankMixer")
  return(dfSysTanks)

}

iTank <- function(tankName, CaseOutPut, CaseEnum, MixSwitch, IOSwitch, dfSysTanks, Load1, Vol1, TimeStep, LoadEnum) {
  #browser(text = "iTank")
  #Look for an existing tank and subtank


  dfSysTanks <- dfSysTanks
  aTank = subset(dfSysTanks, TankCol == tankName)


  TankColIndex <- grep("TankCol", colnames(dfSysTanks))
  Load1b <- Load1
  Vol1b <- Vol1
  TimeStepB <- TimeStep
  LoadEnumB <- LoadEnum

  # Vol1  The new loading volume
  # Load  1 the new loading
  # Vol2 The total volume of water in the tank
  # Load2 the current amount of pollutant in the tank


  if (is.na(aTank[1,TankColIndex])) { #add the caseoutput as a new tank)
    #dfSysTanks[1, 6] <- "test"
    dfSysTanks <- rbind(dfSysTanks, CaseOutPut[1,])
    sysTankRLen <- nrow(dfSysTanks)

    dfSysTanks[sysTankRLen, TankColIndex] <- tankName
    #dfSysTanks[sysTankRLen, TankColIndex+1] <- subTank

  } else {# MIX the influent with existing contents of the target aTank



    #Index the right tank
    dfSysTanksIndex <- which(dfSysTanks$TankCol == tankName)
    #sysTankRLen <- nrow(dfSysTanks)
    #iMix <- function(Vol1, Load1, Vol2, Load2)



    Vol1 <- Vol1# loadTracker[CaseEnum, FlowRateIndex]
    Load1 <- Load1

    dfSysTotVolIndex <- grep("^TotalVolume$", colnames(dfSysTanks[[1,2]])) #Get Colum Index #



    #get the volume of any existing water in the tank at that time step
    #NB!!!!! It does not matter if there is existing water at PREVIOUS time steps
    #WATER IN TANKS IS PER TIME STEP, WATER COLLECTED IN OVERFLOW TANKS IS MIXED ON RELEASE!!!!
    Load2 <- dfSysTanks[[dfSysTanksIndex,2]][TimeStep,  LoadEnum]
    Vol2 <-  dfSysTanks[[dfSysTanksIndex,2]][TimeStep,  dfSysTotVolIndex]

    #If either the loading or the volume alreadyt there is zero set both vol and load to zero
    if(is.na(Load2)) {Vol2 <- 0} else {if(Load2 == 0) {Vol2 <- 0}}


    if(is.na(Vol2)) {Vol2 <- 0}
    if(is.na(Load2)) {Load2 <- 0}


    mixedLoadings <- iMix(Vol1, Load1, Vol2, Load2)

    MixedLoad <- as.numeric(mixedLoadings[1])
    MixedVol <- as.numeric(mixedLoadings[2])

    # Update SysTank
    dfSysTanks[[dfSysTanksIndex,2]][TimeStep, LoadEnum] <- MixedLoad
    templist <-  colnames(dfSysTanks[[1,2]])
    aTankVolIndex <- grep("^TotalVolume$", colnames(dfSysTanks))
    aTankmyDFTotVolIndex <- grep("^TotalVolume$", templist)

    # If this is the first loading AND the first water arriving in the tank for that time step, then either set the total volume to this Cases flow rate (for an independent Case) or add to the existing total volume
    #the flow rate from the new case..
    if(LoadEnum == 1) #Manage the volum to be added per TIME STEP (NOT PER CASE OR PER LOADING)
    {
      if(is.na(dfSysTanks[[dfSysTanksIndex,2]][TimeStep,  aTankmyDFTotVolIndex])) {#This is the first loop for the tank at that time step
        #Continue with the from previous case
        dfSysTanks[[dfSysTanksIndex,2]][TimeStep,  aTankmyDFTotVolIndex] <- Vol1

      } else {
        # add to the volume already there
        dfSysTanks[[dfSysTanksIndex,2]][TimeStep,  aTankmyDFTotVolIndex] <- dfSysTanks[[dfSysTanksIndex,2]][TimeStep,  aTankmyDFTotVolIndex] + Vol1
      }

    }
  }


  return(dfSysTanks)
}

iMix <- function(Vol1, Load1, Vol2, Load2) {

  #Formula to caclulate absolute total volume "ml & liter X number of liters"


  #browser("iMix")


  if (is.na(Load1)) {Load1 <- 0}
  if (is.na(Load2)) {Load2 <- 0}
  if (is.na.data.frame(Vol1)) {Vol1 <- 0}
  if (is.na(Vol2)) {Vol2 <- 0}

  LoadingVol1 <- Load1*Vol1
  LoadingVol2 <- Load2*Vol2


  MixedLoading <- LoadingVol1 + LoadingVol2
  TotalVolume <- Vol1 + Vol2
  MixedLoading <- MixedLoading / TotalVolume  #to get new concentration

  MixedLoadingList <- list(MixedLoading, TotalVolume)

  return(MixedLoadingList)
}


#Get the case load for teach tank




#}
