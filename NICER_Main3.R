NICE.Main3.CaseHandler <- function(CaseEnum, TimeStart, TimeStep, dfSysTanks, CaseOutPut, loadsf, Absdf) {

  #Reset  #Parameters


  browser(text = "MainCase")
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
  browser(text= 'tank set up')
  #Set Up Tank ready for outflow

  if(CaseIndependence == TRUE){#resets tank name so new tank will be created
    #browser(text = "tankName")
    #Because Cases may be leaf nodes on the System tree they can be independent of
    #any prior processing (or even a whole new tree)
    tankName <- NULL} else {
    }

  #ADD AND MIX INFLUENT FROM aTanks Here

  if(IOSwitch == 0){


    #Vol 1 from Loadings

    aTankVol <- 0

    #Find the relevant tank by name from
    sysdf <- Systemdf
    dfSysTanks <- dfSysTanks
    dfSysTanksIndex <- nrow(dfSysTanks)
    #lastTankColIndex <- grep("^TankCol$", colnames(dfSysTanks))
    #lastTankSubIndex <- grep("^subTankCol$", colnames(dfSysTanks))

    #dfSysTanksIndex <- nrow(dfSysTanks)
    CaseSysTankNameIndex <- grep("Output.to", colnames(Systemdf))
    CaseSysTankName <- sysdf[CaseEnum, CaseSysTankNameIndex ] #Get the name of the tank which should receive the effluent


    #lastTankName <- dfSysTanks[dfSysTanksIndex, lastTankColIndex]
    #lastTankSub  <- dfSysTanks[dfSysTanksIndex, lastTankSubIndex]
    lastTank = subset(dfSysTanks, TankCol == CaseSysTankName)
    lastTankRowIndex <- which(dfSysTanks$TankCol == CaseSysTankName)

    aTankTotVolIndex <- grep("^TotalVolume$", colnames(lastTank))

    aTankVol <- lastTank[1, aTankTotVolIndex]

    #Check available volume in lastTank
    AddFromaTank <- 0
    FlowRateIndex <- grep("^FlowRate$", colnames(loadTracker))
    browser("Case Independence")
    # if (CaseIndependence == FALSE){
    #   if (aTankPourRate < (aTankVol / loadTracker[CaseEnum, FlowRateIndex])){#Check if enough water in tank
    #
    #
    #     AddFromaTank <- aTankPourRate
    #     dfSysTanks[lastTankRowIndex, aTankVolIndex] <- (aTankVol - (aTankPourRate * loadTracker[CaseEnum, FlowRateIndex])) #remove the poured water from the tank
    #
    #
    #   } else {
    #     AddFromaTank <- (aTankVol / loadTracker[CaseEnum, FlowRateIndex] )
    #     dfSysTanks[lastTankRowIndex, aTankVolIndex] <- 0
    #   }
    #
    # }

    #Now move to the tanks loading matrix.

    # Loop over the loadings in loadtracker and mix with the tank water
    LoadEnumMax <- ncol(loadTracker)
    LoadEnum <- 1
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

        dfSysTanks[[1,2]][TimeStep, LoadEnum] <- mixedLoading
        templist <-  colnames(dfSysTanks[[1,2]])
        aTankVolIndex <- grep("^TotalVolume$", colnames(dfSysTanks))
        aTankmyDFTotVolIndex <- grep("^TotalVolume$", templist)


        # If this is the first loading AND the first water arriving in the tank for that time step, then either set the total volume to this Cases flow rate (for an independent Case) or add to the existing total volume
        #the flow rate from the new case..
        if(LoadEnum == 1) #Manage the volum to be added per TIME STEP (NOT PER CASE OR PER LOADING)
        {
          if(is.na(dfSysTanks[[1,2]][TimeStep,  aTankmyDFTotVolIndex])) {#This is the first loop for the tank at that time step
            #Continue with the from previous case
            dfSysTanks[[1,2]][TimeStep,  aTankmyDFTotVolIndex] <- mixedVol

          } else {# add to the volume already there
            dfSysTanks[[1,2]][TimeStep,  aTankmyDFTotVolIndex] <- mixedVol
          }

        }


        #  Update to Total Tank Volume HERE but only if loadEnum = 1
        if(LoadEnum == 1){
          dfSysTanks[CaseEnum, aTankVolIndex] <- mixedVol
        }

        print(dfSysTanks[[1,2]][TimeStep, LoadEnum])


      } else {
        #Add tank
        debug(iTank)
        dfSysTanks <- iTank(CaseSysTankName, CaseOutPut, CaseEnum, MixSwitch, IOSwitch, dfSysTanks, Load1, Vol1, TimeStep, LoadEnum)
        browser()

        loadTracker[CaseEnum, LoadEnum] <- Load1
        loadTracker[CaseEnum, FlowRateIndex] <- Vol1

        dfSysTanks[[1,2]][TimeStep, LoadEnum] <- Load1
        templist <-  colnames(dfSysTanks[[1,2]])
        aTankVolIndex <- grep("^TotalVolume$", colnames(dfSysTanks))
        aTankmyDFTotVolIndex <- grep("^TotalVolume$", templist)


        # If this is the first loading AND the first water arriving in the tank for that time step, then either set the total volume to this Cases flow rate (for an independent Case) or add to the existing total volume
        #the flow rate from the new case..
        if(LoadEnum == 1) #Manage the volum to be added per TIME STEP (NOT PER CASE OR PER LOADING)
        {
          if(is.na(dfSysTanks[[1,2]][TimeStep,  aTankmyDFTotVolIndex])) {#This is the first loop for the tank at that time step
            #Continue with the from previous case
            dfSysTanks[[1,2]][TimeStep,  aTankmyDFTotVolIndex] <- Vol1

          } else {# add to the volume already there
            dfSysTanks[[1,2]][TimeStep,  aTankmyDFTotVolIndex] <- dfSysTanks[[1,2]][TimeStep-1,  aTankmyDFTotVolIndex] + Vol1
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
  browser("LoadLoopEnd")
  ############ NBS Device Setup ##################################################


  if (DeviceIndependence == TRUE){XLPStart <- 0} else {XLPStart <- XLPEnd}


  #Find ther NBS absraction infor for the NBSDevice for this CASE
  loadNBSDevIndex <- grep("NBSDeviceID", colnames(loaddf))
  NBSDeviceID <- loaddf[CaseEnum,loadNBSDevIndex]
  NBSDeviceIndex <- grep(NBSDeviceID, rownames(Absdf))


  #Get the flow capacity for the NBSDe
  NBSDeviceCapacityIndex <- grep("CAPACITY", colnames(Absdf))
  FlowCapacity <- as.numeric(Absdf[NBSDeviceIndex, NBSDeviceCapacityIndex])

  #Get the NBSDeviceType
  NBSDeviceTypeIndex <- grep("DeviceType", colnames(Absdf))
  NBSDevType <- Absdf[NBSDeviceIndex, NBSDeviceTypeIndex]



  ########## CALL Time Step Loop ##################################################


  Remainder <- -1
  FirstPass <- 0

  #Handle Overflow (recycle or into tank)


  # if (returnflow == FALSE)  { #put effluent into a tank
  #   Remainder <- Overflow
  #   Overflow <- 0
  #
  #   #browser(text = "new aTank")
  #   if (is.null(aTank)) { #Check if a tank is already assigned for the system
  #
  #     #storageTank HERE
  #     #CHECK IF TANK SELECTED AND CREATE IF NOT Create a name for a new tank
  #     if (is.null(tankName)) {
  #       timeS <- as.character(Sys.time())
  #
  #       tN1 <- gsub(":", "", timeS)
  #       tN2 <- gsub(" ", "_", tN1)
  #       tN3 <-gsub("-", "", tN2)
  #       tankName <- paste("Filt.Simple_",tN3)
  #       tankName <- gsub(" ", "", tankName)
  #       subTank <- 1
  #     }  else {
  #
  #       # Continue with current tank name
  #
  #       #aTankColIndex <- grep("^TankCol$", colnames(dfSysTanks))
  #       #tankName <- aTank[5]
  #       #subTank <- as.double(aTank[6])
  #       #browser()
  #       if (MixSwitch == FALSE){subTank <- subTank +1} #Creates a newsubtank
  #     }
  #   }
  #
  #   #browser(text = "Call iTank")
  #   #dfSysTanks <- iTank(tankName, subTank, CaseOutPut, CaseEnum, MixSwitch, IOSwitch, dfSysTanks)
  #
  # }

  #CaseOutPut [CaseEnum, 5] <- CaseEnum
  #CaseEnum <- CaseEnum + 1



  ##################### END OF NICE.MAIN.CASELOOP  ######################################
  return(dfSysTanks)
  browser("LoadLoopEnd")

}

NICE.Main.TimeSteploop <- function(CaseEnum, TimeStart, TimeStep) {

  browser(text= 'Timestep')


  if (Remainder > -1)
  {FlowIn <- (Remainder + FlowRateIn)} else {
    FlowIn <- FlowRateIn}



  if (FlowIn > FlowCapacity) {
    Overflow <- (FlowIn - FlowCapacity)
    FlowIn <- FlowCapacity

    # direct the overflow to the the overFlowTank
    LoadEnumMax <- ncol(loadTracker)
    LoadEnum <- 1

    FlowRateIndex <- grep("FlowRate", colnames(loaddf))


    while (LoadEnum <= (FlowRateIndex -1)) {
      #Addthe
      overFlowTank[CaseEnum, LoadEnum] <- loadTracker[CaseEnum, LoadEnum]
      LoadEnum <- (LoadEnum + 1)}
    #Then sum the volume per time step, no need to iMIX as the loadings are the same within Cases
    overFlowTotVolIndex <- grep("^TotalVolume$", colnames(overFlowTank))
    overFlowTank[CaseEnum, overFlowTotVolIndex] <- (overFlowTank[CaseEnum, overFlowTotVolIndex] + FlowIn)
  }

  XPLEnd <- XPLStart + FlowIn #For use in Segmented or as condition



  #Calculate Change in Loadings

  LoadEnumMax <- ncol(loadTracker)
  LoadEnum <- 1

  FlowRateIndex <- grep("FlowRate", colnames(loaddf))

  # CALL Loadloop pass, CaseEnum, TimeStart, TimeStep
  #############################################################




}

NICE.Main.loadloop <- function(CaseEnum, TimeStart, TimeStep) {


  ####################################################################################
  #################### LOADING LOOP ##################################################
  ####################################################################################

  while (LoadEnum <= (FlowRateIndex -1)) {    #LOADING LOOP

    loadingsColNames <- colnames(loaddf)
    loadingName <- loadingsColNames[LoadEnum]
    browser(text = "Load Loop")

    ########### LOAN ENUM TEMP HARD CODE ??????????????????????????????????????????????
    #LoadEnum <- 4

    ################# LOAD LOOP WITH RECICULATION ##################################

    if (recirculate != FALSE) {


      if (loadTracker [CaseEnum, LoadEnum] > 0) {
        ################## Types are case sensitive !!!!!!!!!!!!!!!! ###########
        ###################################################################################################### SWITCH HERE FOR OTHER DEVICE TEMPLATES
        if (NBSDevType == "simple.filter") {
          browser("Simple Filt")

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

            loadExtract <- ((loadTracker [CaseEnum, LoadEnum] / 100) * AbsValRand)

          } else if (grepl(":", Absdf[NBSDeviceIndex, LoadEnum] , fixed=TRUE)) {
            #Calculate a random value in the range.

            testString <- "80:90"
            AbsStr <- str_split(Absdf[NBSDeviceIndex, LoadEnum], ":", n = Inf, simplify = FALSE)
            AbsMin <- as.numeric(AbsStr[[1]][1])
            AbsMax <- as.numeric(AbsStr[[1]][2])

            AbsValRand <- runif(1, min=AbsMin, max=AbsMax)

            loadExtract <- ((loadTracker [CaseEnum, LoadEnum] / 100) * AbsValRand)

          } else if(grepl("&", Absdf[NBSDeviceIndex, LoadEnum] , fixed=TRUE)) {
            # Assume the second term is the actual standard deviation
            testString <- "80&20.1"

            AbsStr <- str_split(Absdf[NBSDeviceIndex, LoadEnum], "&", n = Inf, simplify = FALSE)
            AbsMean <- as.numeric(AbsStr[[1]][1])
            AbsSD <- as.numeric(AbsStr[[1]][2])
            AbsValRand <- rnorm(1, AbsMean, AbsSD)

            loadExtract <- ((loadTracker [CaseEnum, LoadEnum] / 100) * AbsValRand)

          } else {

            loadExtract <- ((loadTracker [CaseEnum, LoadEnum] / 100) * as.numeric(Absdf[NBSDeviceIndex, LoadEnum])) } ####  Abstraction point with Reciculate

        }



        if (NBSDevType == "lm.Filter") {

          #retrieve the model

          #https://stackoverflow.com/questions/1395115/storing-r-objects-in-a-relational-database

          zz<-textConnection('tempConnection', 'wb')
          TEXT <- Absdf[CaseEnum, LoadEnum]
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

          #loop over each condition and get its value from the loadings table.
          Conditional_index <- 0
          for (i in 2: length(Conditions)) {

            ConditionName <- names(Conditions)[i]
            Conditional_index <- grep(ConditionName, colnames(loaddf))
            Conditions[i] <- loaddf[CaseEnum, Conditional_index]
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

          loadExtract <- ((loadTracker [CaseEnum, LoadEnum] / 100) * AbstractionPercent)

        }

        if (NBSDevType == "glm.Filter") {


          #retrieve the model

          #https://stackoverflow.com/questions/1395115/storing-r-objects-in-a-relational-database

          zz<-textConnection('tempConnection', 'wb')
          TEXT <- Absdf[CaseEnum, LoadEnum]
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

            ConditionName <- names(Conditions)[i]
            Conditional_index <- grep(ConditionName, colnames(loaddf))
            Conditions[i] <- loaddf[CaseEnum, Conditional_index] #NB Error once itruns out of matchable columns.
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

        loadTracker [CaseEnum, LoadEnum] <-  loadTracker [CaseEnum, LoadEnum] - loadExtract

        ########################################################################
        ##########  UPDATE TANK ARRAY HERE
        ########################################################################
        CaseOutPut[[1,2]][TimeStep,LoadEnum] <- loadTracker [CaseEnum, LoadEnum]
        x <- NULL
        x <- length(CaseOutPut[[1,2]][1,])
        CaseOutPut[[1,2]][TimeStep,x] < - TimeStart + TimeStep - 1

      } else {
        loadTracker [CaseEnum, LoadEnum] <- 0
        loadExtract <-0
        CaseOutPut[[1,2]][TimeStep,LoadEnum] <- 0
        x <- NULL
        x <- length(CaseOutPut[[1,2]][1,])
        CaseOutPut[[1,2]][TimeStep,x] < - TimeStart + TimeStep - 1

        ########################################################################
        ##########  UPDATE TANK ARRAY HERE
        ########################################################################
      }

      ###########if (recirculate > 0) FirstPass <- 0  #resets first pass so that  CaseOutput fully updated if recirulation used and thus total volume does not accumulate
      ###

      #CaseOutPut [CaseEnum, LoadEnum]  <-  loadTracker [CaseEnum, LoadEnum]
      CaseOutPut[[1,2]][TimeStep,LoadEnum] <- loadTracker [CaseEnum, LoadEnum]
      x <- NULL
      x <- length(CaseOutPut[[1,2]][1,])
      CaseOutPut[[1,2]][TimeStep,x] < - TimeStart + TimeStep - 1



      #Find Field 'TotalVolume' in CaseOutPut
      TotVolIndex <- grep("^TotalVolume$", colnames(CaseOutPut))
      #FindField 'FlowRate' in LaodingTracker
      FlowRateIndex <- grep("^FlowRate$", colnames(loadTracker))
      CaseOutPut [CaseEnum, TotVolIndex]  <-  loadTracker [CaseEnum, FlowRateIndex]

      CaseOutPut[[1,2]][TimeStep,LoadEnum] <- loadTracker [CaseEnum, LoadEnum]
      x <- NULL
      x <- length(CaseOutPut[[1,2]][1,])
      CaseOutPut[[1,2]][TimeStep,x] < - TimeStart + TimeStep - 1


      #Output BiProducts
      if(BiPRatSwitch <- TRUE) {
        #Get the Columns in the BIPRatioTable with common Field Name element
        browser(text = "BiP")
        loadingsColNames <- colnames(loadTracker)
        loadingName <- loadingsColNames[LoadEnum]
        loadingBiPIndex <- grep(loadingName, colnames(BiPRatioTable))

        #Multiple the loadExtract by the ratio in BiPRatioTable and add to BiPTable
        i <- 0

        for (i in loadingBiPIndex){
          BiPTable[CaseEnum, i] <- BiPTable[CaseEnum,i] + (loadExtract * BiPRatioTable[CaseEnum, i])
        }

      }

    } else { #No reciculate i.e. load tracker not updated and volume accumulates per case
      ################# LOAD LOOP WITHOUT RESICULATION ############################################

      if (FirstPass == 0) {


        if (loadTracker [LoadEnum,1 ] > 0) {


          ######################################################################################################SWITCH HERE FOR OTHER DEVICE TEMPLATES

          if (NBSDevType == "Simple.Filter") {
            loadExtract <- ((loadTracker [CaseEnum, LoadEnum] / 100) * as.numeric(Absdf[NBSDeviceIndex, LoadEnum])) } #######  Abstraction point No Reciculate

          if (NBSDevType == "lm.Filter") {

            #retrieve the model

            #https://stackoverflow.com/questions/1395115/storing-r-objects-in-a-relational-database

            zz<-textConnection('tempConnection', 'wb')
            TEXT <- Absdf[CaseEnum, LoadEnum]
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

            #loop over each condition and get its value from the loadings table.
            Conditional_index <- 0
            for (i in 2: length(Conditions)) {

              ConditionName <- names(Conditions)[i]
              Conditional_index <- grep(ConditionName, colnames(loaddf))
              Conditions[i] <- loaddf[CaseEnum, Conditional_index]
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
            loadExtract <- ((loadTracker [CaseEnum, LoadEnum] / 100) * AbstractionsPercent)
          }

          if (NBSDevType == "glm.Filter") {


            #retrieve the model

            #https://stackoverflow.com/questions/1395115/storing-r-objects-in-a-relational-database

            zz<-textConnection('tempConnection', 'wb')
            TEXT <- Absdf[CaseEnum, LoadEnum]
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
            for (i in 2: length(Conditions)) {

              ConditionName <- names(Conditions)[i]
              Conditional_index <- grep(ConditionName, colnames(loaddf))
              Conditions[i] <- loaddf[CaseEnum, Conditional_index]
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

          if (NBSDevType == "Segmented.Filter") {

            OutModel <- 0
            loadExtract <- iSegmentedCaller(OutModel, CaseEnum, LoadEnum, loadingName, XPLStart, XPLEnd)
            Return(loadExtract) }


          #!!!!!!!!!! UNLIKE LM AND GLM, WHICH RETURN THE RAW RESULT OFTHE MODEL (A PERCENTAGE) WHICH IS THEN CONVERTED TO A TOTAL
          #!!!!!!!!!! iSegmented RETURNS THE TOTAL DIRECTLY AS IT MUST BE CALCULATED FROM MULTIPLE CALLS TO THE MODEL.

          loadTracker [CaseEnum, LoadEnum] <-  loadTracker [CaseEnum, LoadEnum] - loadExtract

        } else {loadTracker [CaseEnum, LoadEnum] <- 0}

        #Find Index for TotalVolume
        TotVolIndex <- grep("^TotalVolume$", colnames(CaseOutPut))
        #FindField 'FlowRate' in LaodingTracker
        FlowRateIndex <- grep("^FlowRate$", colnames(loadTracker))

        CaseOutPut [CaseEnum, LoadEnum]  <-  loadTracker [CaseEnum, LoadEnum]
        CaseOutPut [CaseEnum, TotVolIndex]  <-  loadTracker [CaseEnum, FlowRateIndex]

        ########################################################################
        ##########  UPDATE TANK ARRAY HERE
        ########################################################################

        #Output BiProducts
        if(BiPRatSwitch <- TRUE) {
          #Get the Columns in the BIPRatioTable with common Field Name element
          loadingsColNames <- colnames(loadTracker)
          loadingName <- loadingsColNames[LoadEnum]
          loadingBiPIndex <- grep(loadingName, colnames(BiPRatioTable))

          #Multiple the loadExtract by the ratio in BiPRatioTable and apply to BiPTable
          i <- 0
          for (i in loadingBiPIndex){
            BiPTable[CaseEnum, i] <- BiPTable[CaseEnum,i] + (loadExtract * BiPRatioTable[CaseEnum, i])
            browser()
          }

        }



      } else {

        #CaseOutPut [CaseEnum, 4]  <- CaseOutPut [CaseEnum, 4]  + loadings [CaseEnum, 4]  #Calculate loadExtract from loadings but do not update loadTracker

        x <- NULL
        x <- length(CaseOutPut[[1,2]][1,]) #ToGetPeriods
        CaseOutPut[[1,2]][TimeStep,x] < - TimeStart + TimeStep - 1

        x <- NULL
        x <- (length(CaseOutPut[[1,2]][1,])) -1 #ToGetTotalVolume in Rate*Period

        CaseOutPut[[1,2]][TimeStep,x] < - CaseOutPut[[1,2]][TimeStep - 1,x] + loadings[CaseEnum, FlowRateColIndex]  #!!!!!!!!!!!!!!!!!!!!!!!!!!!! HARD CODED NEED TO FIND


        #Output BiProducts
        loadExtract <- ((loadTracker [CaseEnum, LoadEnum] / 100) * as.numeric(Absdf[1, LoadEnum]))   #!!!!!!!!!!!!!!!!!!!!!!!!!   CHECK HARD CODED !!!!!!!!!!!!!!!!!!!!!!!!!!#


        ####### NOT loadTracker [CaseEnum, LoadEnum] <-  loadTracker [CaseEnum, LoadEnum] - loadExtract #######
        if(BiPRatSwitch <- TRUE) {
          #Get the Columns in the BIPRatioTable with common Field Name element
          loadingsColNames <- colnames(loadTracker)
          loadingName <- loadingsColNames[LoadEnum]
          loadingBiPIndex <- grep(loadingName, colnames(BiPRatioTable))

          #Multiple the loadExtract by the ratio in BiPRatioTable and apply to BiPTable
          i <- 0
          for (i in loadingBiPIndex){
            BiPTable[CaseEnum, i] <- BiPTable[CaseEnum,i] + (loadExtract * BiPRatioTable[CaseEnum, i])
          }

        }


      }

    }

    LoadEnum <- LoadEnum + 1 }

}

NICE.Main.Tankloop <- function(CaseEnum) {}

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
    dfSysTanks <- rbind(dfSysTanks, CaseOutPut[CaseEnum,])
    sysTankRLen <- nrow(dfSysTanks)

    dfSysTanks[sysTankRLen, TankColIndex] <- tankName
    #dfSysTanks[sysTankRLen, TankColIndex+1] <- subTank

  } else {# MIX the influent with existing contents of the target aTank




    sysTankRLen <- nrow(dfSysTanks)
    #iMix <- function(Vol1, Load1, Vol2, Load2)



    Vol1 <- Vol1# loadTracker[CaseEnum, FlowRateIndex]
    Load1 <- Load1

    dfSysTotVolIndex <- grep("^TotalVolume$", colnames(aTank)) #Get Colum Index #  LOOK HERE !!!!!!!!!!!!!!!!!!!!!!!!!!!
    Vol2 <- aTank[sysTankRLen, dfSysTotVolIndex]


    # Check if the TimeStep is the first or not.
    #If the first time step then Vol2 is Zero as nothing to mix with.
    #If the timestep is above zero but tank is empty, this will set both vol and load2 to zero
    #If the timstep is above zer and the tank is not empty, then call iMix with the Vol2 Load2 numbers from the prior time step.

    if(TimeStep > 1) {
      Vol2 <- aTank[[1,2]][TimeStep-1, LoadEnum]
      Load2 <- aTank[[1,2]][TimeStep-1, LoadEnum]
    } else {
      Vol2 <- 0
      Load2 <- 0}


    mixedLoad <- iMix(Vol1, Load1, Vol2, Load2)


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



