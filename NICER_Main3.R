###########################################################################
###########################################################################
###                                                                     ###
### NICE.Main3.R: Receives the Case/Tank/NBS from System and applies it ###
###                                                                     ###
###########################################################################
###########################################################################


#This  code will receive the Case/Tank/NBS from the system and either mix the tanks together
#or extract some of the pollutants according to which type of NBS selected.

NICE.Main3.CaseHandler <- function(CaseEnum, TimeStart, TimeStep, dfSysTanks, CaseOutPut, loaddf, Absdf, sysRowInt, Systemdf) {
#CaseOutPut[1,] <- function(CaseEnum, TimeStart, TimeStep, dfSysTanks, CaseOutPut, loaddf, Absdf, sysRowInt, Systemdf) {

  #Reset  #Parameters
  sysdf1 <- Systemdf
  Systemdf <- sysdf1

  #Repeated as not passed via plummer. Legacy?
  CaseIndependence <- FALSE
  DeviceIndependence <- TRUE
  subTankPerPeriod <- TRUE

  #Hard Coded Variables and Switches
  #browser("API Test")
  FlowRateIn <- 1000
  FlowCapacity <- 1000

  #browser(text = "MainCase")
  print("MainCase")
  loadTracker <- loaddf
  FlowIn <- FlowRateIn
  FlowOut <- FlowCapacity
  #TimeStep <- 0
  Saturation <- 0
  Saturation <- 0
  TimeStepMax <- 3
  Remainder <- -1
  Overflow <- -1
  Mixer <- 0
 x <- 1
  #XPL is whatever the base x axis is on a segmented model,
  #which has the break points. In this code it is assumed to be ProcessedLiters
  #returnflow <- FALSE

  XPL <<- 0
  XPLStart <<- 0
  XPLEnd <<- 0
  segConstantPercent <- TRUE  #!Used in segmented regressions only. HARD CODED MUST COME FROM NBS UNIT TABLE !!!!!!!!!!!!!!


  ################################### TANK SET UP ################################
  #browser(text= 'tank set up')
  #Set Up Tank ready for outflow
  CaseIndependence <- TRUE
  if(CaseIndependence == TRUE){#resets tank name so new tank will be created
    #browser(text = "tankName")
    #Because Cases may be leaf nodes on the System tree they can be independent of
    #any prior processing (or even a whole new tree)
    tankName <- NULL} else {
    }

  IOSwitch <- 0
  if(IOSwitch == 0){  #legacy!


    #Vol 1 from Loadings

    aTankVol <- 0

    #Find the relevant tank by name from

    dfSysTanks <- dfSysTanks
    dfSysTanksIndex <- nrow(dfSysTanks)
    #lastTankColIndex <- grep("^TankCol$", colnames(dfSysTanks))
    #lastTankSubIndex <- grep("^subTankCol$", colnames(dfSysTanks))

    #dfSysTanksIndex <- nrow(dfSysTanks)
    CaseSysTankNameIndex <- grep("output_to", colnames(Systemdf), ignore.case = TRUE)
    CaseSysTankName <- Systemdf[sysRowInt, CaseSysTankNameIndex ] #Get the name of the tank which should receive the effluent


    #lastTankName <- dfSysTanks[dfSysTanksIndex, lastTankColIndex] for unit testing
    #lastTankSub  <- dfSysTanks[dfSysTanksIndex, lastTankSubIndex] for unit testing
    lastTank = subset(dfSysTanks, TankCol == CaseSysTankName)
    lastTankRowIndex <- which(dfSysTanks$TankCol == CaseSysTankName)

    aTankTotVolIndex <- grep("^TotalVolume$", colnames(lastTank), ignore.case = TRUE)

    aTankVol <- lastTank[1, aTankTotVolIndex]

    #Check available volume in lastTank
    AddFromaTank <- 0

    FlowRateIndex <- grep("^flowrate$", colnames(loadTracker), ignore.case = TRUE)

    # Loop over the loadings in loadtracker and mix with the tank water
    LoadEnumMax <- ncol(loadTracker)
    LoadEnum <- 1
    #browser("Start Case Load Loop")
    newLoadingVolumeAdded <- 0
    while (LoadEnum <= (FlowRateIndex -1)) {
    #if(CaseEnum == 151) {
      #if(LoadEnum == 30){ browser("stop")}     BREAK FOR SPECIFIC LOADING
    #}
    	warning("load extractor phase")
      #browser("Start Case Load Loop inner")
      #if(LoadEnum == 20){
        #browser("soon TP")
      #}

      ## Loadings

      UTF8 <- iconv(loadTracker[CaseEnum, LoadEnum], "UTF-8", "ASCII", sub="A")
      testChar0 <- identical(UTF8, character(0))
      if(testChar0 == FALSE) {
        if(grepl("AAA",UTF8) == TRUE){
          skewTest <- str_detect(loadTracker[CaseEnum, LoadEnum], fixed("("))
          if(skewTest == FALSE){
          warning(paste0("WARNING - UTF8 Detected in loading:", loadTracker[CaseEnum, LoadEnum]))
          stop(paste0("WARNING - Error in loading:", loadTracker[CaseEnum, LoadEnum]))}
        }
      }

      #browser("temp")
      if (is.na(loadTracker[CaseEnum, LoadEnum])){x <- 1} else {
        if(loadTracker[CaseEnum, LoadEnum] == "NA"){x <- 1} else {
          noneNumericStr <- as.numeric(loadTracker[CaseEnum, LoadEnum])
          if(is.na(noneNumericStr) == TRUE){x <- 1} else {
            #browser("negative loading")
            if(as.numeric(loadTracker[CaseEnum, LoadEnum]) < 0){
            warning(paste0("WARNING - Negative loading", loadTracker[CaseEnum, LoadEnum]))
            stop(paste0("WARNING - Error in loading:", loadTracker[CaseEnum, LoadEnum]))
            }
          }
        }
      }

#################################################################################################################
##############################################  Extract Loading Start ###########################################
#################################################################################################################

      #if(LoadEnum == 4){browser("BOD")}
      if (grepl("_worst", CaseSysTankName, fixed=TRUE, ignore.case = TRUE)) {


        if (grepl("±", loadTracker [CaseEnum, LoadEnum] , fixed=TRUE, ignore.case = TRUE)) {
          #calculate a random number from normal distribution within the range, then randomly add or minus  this
          #browser("Normal Rand")
          #Parse the string into mean and max-min
          #if(LoadEnum == 4){browser("BOD")}
          #testString <- "87.2±3"
          LoadStr <- str_split(loadTracker [CaseEnum, LoadEnum], "±", n = Inf, simplify = FALSE)
          LoadMean <- as.numeric(str_trim(LoadStr[[1]][1]))
          LoadRange <- as.numeric(str_trim(LoadStr[[1]][2]))


          #Get the SD using the range rule  s = (Maximum – Minimum)/4
          #LoadSD = ((LoadMean+LoadRange)-(LoadMean - LoadRange))/4
          # Draw a value from the normal distribution
          #LoadValRand <- rnorm(1, LoadMean, LoadSD)
          LoadWorst <- LoadMean + LoadRange
          Load1 <- LoadWorst

        } else if (grepl(":", loadTracker [CaseEnum, LoadEnum] , fixed=TRUE, ignore.case = TRUE)) {
          #Calculate a random value in the range.
          #browser("Range Rand")
          #testString <- "80:90"
          LoadStr <- str_split(loadTracker [CaseEnum, LoadEnum], ":", n = Inf, simplify = FALSE)
          LoadMin <- as.numeric(str_trim(LoadStr[[1]][1]))
          LoadMax <- as.numeric(str_trim(LoadStr[[1]][2]))

          #LoadValRand <- runif(1, min=LoadMin, max=LoadMax)
          LoadWorst <- LoadMax
          Load1 <- LoadWorst

        } else if (grepl("(", loadTracker [CaseEnum, LoadEnum] , fixed=TRUE, ignore.case = TRUE)) {
          #Extract a value from a skew-normal distribution


          #testString <- "5.8–15.16 (10.45)"
          LoadStr <- strsplit(loadTracker [CaseEnum, LoadEnum], "[–()]", fixed = FALSE)[[1]]
          LoadMin <- as.numeric(str_trim(LoadStr[[1]][1]))
          LoadMax <- as.numeric(str_trim(LoadStr[[2]][1]))
          LoadMean <- as.numeric(str_trim(LoadStr[[3]][1]))

          LoadWorst <- LoadMax
          Load1 <- LoadWorst
          browser('test skewNormal')
        } else {Load1 <- as.numeric(loadTracker [CaseEnum, LoadEnum])}




      } else if (grepl("_avrg", CaseSysTankName, fixed=TRUE, ignore.case = TRUE)) {


        if (grepl("±", loadTracker [CaseEnum, LoadEnum] , fixed=TRUE, ignore.case = TRUE)) {
          #calculate a random number from normal distribution within the range, then randomly add or minus  this
          #browser("Normal Rand")
          #Parse the string into mean and max-min
          #testString <- "87.2±3"
          LoadStr <- str_split(loadTracker [CaseEnum, LoadEnum], "±", n = Inf, simplify = FALSE)
          LoadMean <- as.numeric(str_trim(LoadStr[[1]][1]))
          LoadRange <- as.numeric(str_trim(LoadStr[[1]][2]))


          #Get the SD using the range rule  s = (Maximum – Minimum)/4
          #LoadSD = ((LoadMean+LoadRange)-(LoadMean - LoadRange))/4
          # Draw a value from the normal distribution
          #LoadValRand <- rnorm(1, LoadMean, LoadSD)
          LoadAvrg <- LoadMean
          Load1 <- LoadAvrg

        } else if (grepl(":", loadTracker [CaseEnum, LoadEnum] , fixed=TRUE, ignore.case = TRUE)) {
          #Calculate a random value in the range.
          #browser("Range Rand")
          #testString <- "80:90"
          LoadStr <- str_split(loadTracker [CaseEnum, LoadEnum], ":", n = Inf, simplify = FALSE)
          LoadMin <- as.numeric(str_trim(LoadStr[[1]][1]))
          LoadMax <- as.numeric(str_trim(LoadStr[[1]][2]))

          #LoadValRand <- runif(1, min=LoadMin, max=LoadMax)
          LoadMedian <- (LoadMin + LoadMax) / 2
          Load1 <- LoadMedian

        } else if (grepl("(", loadTracker [CaseEnum, LoadEnum] , fixed=TRUE, ignore.case = TRUE)) {
          #Extract a value from a skew-normal distribution


          #testString <- "5.8–15.16 (10.45)"
          LoadStr <- strsplit(loadTracker [CaseEnum, LoadEnum], "[–()]", fixed = FALSE)[[1]]
          LoadMin <- as.numeric(str_trim(LoadStr[[1]][1]))
          LoadMax <- as.numeric(str_trim(LoadStr[[2]][1]))
          LoadMean <- as.numeric(str_trim(LoadStr[[3]][1]))

          Load1 <- LoadMean
          browser('test skewNormal')
        } else {Load1 <- as.numeric(loadTracker [CaseEnum, LoadEnum])}




       } else if (grepl("_best", CaseSysTankName, fixed=TRUE, ignore.case = TRUE)) {


         if (grepl("±", loadTracker [CaseEnum, LoadEnum] , fixed=TRUE, ignore.case = TRUE)) {
           #calculate a random number from normal distribution within the range, then randomly add or minus  this
           #browser("Normal Rand")
           #Parse the string into mean and max-min
           #testString <- "87.2±3"
           LoadStr <- str_split(loadTracker [CaseEnum, LoadEnum], "±", n = Inf, simplify = FALSE)
           LoadMean <- as.numeric(str_trim(LoadStr[[1]][1]))
           LoadRange <- as.numeric(str_trim(LoadStr[[1]][2]))


           #Get the SD using the range rule  s = (Maximum – Minimum)/4
           #LoadSD = ((LoadMean+LoadRange)-(LoadMean - LoadRange))/4
           # Draw a value from the normal distribution
           LoadBest <- LoadMean - LoadRange
           Load1 <- LoadBest

         } else if (grepl(":", loadTracker [CaseEnum, LoadEnum] , fixed=TRUE, ignore.case = TRUE)) {
           #Calculate a random value in the range.
           #browser("Range Rand")
           #testString <- "80:90"
           LoadStr <- str_split(loadTracker [CaseEnum, LoadEnum], ":", n = Inf, simplify = FALSE)
           LoadMin <- as.numeric(str_trim(LoadStr[[1]][1]))
           LoadMax <- as.numeric(str_trim(LoadStr[[1]][2]))

           #LoadValRand <- runif(1, min=LoadMin, max=LoadMax)
           LoadBest <- LoadMin
           Load1 <- LoadBest

         } else if (grepl("(", loadTracker [CaseEnum, LoadEnum] , fixed=TRUE, ignore.case = TRUE)) {
           #Extract a value from a skew-normal distribution


           #testString <- "5.8–15.16 (10.45)"
           LoadStr <- strsplit(loadTracker [CaseEnum, LoadEnum], "[–()]", fixed = FALSE)[[1]]
           LoadMin <- as.numeric(str_trim(LoadStr[[1]][1]))
           LoadMax <- as.numeric(str_trim(LoadStr[[2]][1]))
           LoadMean <- as.numeric(str_trim(LoadStr[[3]][1]))

           LoadBest <- LoadMin
           Load1 <- LoadBest
           browser('test skewNormal')
         } else
           {Load1 <- as.numeric(loadTracker [CaseEnum, LoadEnum])}


        } else if (grepl("_rand", CaseSysTankName, fixed=TRUE, ignore.case = TRUE)) {

           ############## Check and replace any random vars with values ###

            if (grepl("±", loadTracker [CaseEnum, LoadEnum] , fixed=TRUE, ignore.case = TRUE)) {
             #calculate a random number from normal distribution within the range, then randomly add or minus  this
             #browser("Normal Rand")
             #Parse the string into mean and max-min
             #testString <- "87.2±3"
             LoadStr <- str_split(loadTracker [CaseEnum, LoadEnum], "±", n = Inf, simplify = FALSE)
             LoadMean <- as.numeric(str_trim(LoadStr[[1]][1]))
             LoadRange <- as.numeric(str_trim(LoadStr[[1]][2]))


             #Get the SD using the range rule  s = (Maximum – Minimum)/4
             LoadSD = ((LoadMean+LoadRange)-(LoadMean - LoadRange))/4
             # Draw a value from the normal distribution
             LoadValRand <- rnorm(1, LoadMean, LoadSD)
             Load1 <- LoadValRand

             } else if (grepl(":", loadTracker [CaseEnum, LoadEnum] , fixed=TRUE, ignore.case = TRUE)) {
               #Calculate a random value in the range.
               #browser("Range Rand")
               #testString <- "80:90"
               LoadStr <- str_split(loadTracker [CaseEnum, LoadEnum], ":", n = Inf, simplify = FALSE)
               LoadMin <- as.numeric(str_trim(LoadStr[[1]][1]))
               LoadMax <- as.numeric(str_trim(LoadStr[[1]][2]))

               LoadValRand <- runif(1, min=LoadMin, max=LoadMax)
               Load1 <- LoadValRand

               } else if (grepl("(", loadTracker [CaseEnum, LoadEnum] , fixed=TRUE, ignore.case = TRUE)) {
                 #Extract a value from a skew-normal distribution


                 #testString <- "5.8–15.16 (10.45)"
                 LoadStr <- strsplit(loadTracker [CaseEnum, LoadEnum], "[–()]", fixed = FALSE)[[1]]
                 LoadMin <- as.numeric(str_trim(LoadStr[[1]][1]))
                 LoadMax <- as.numeric(str_trim(LoadStr[[2]][1]))
                 LoadMean <- as.numeric(str_trim(LoadStr[[3]][1]))

                 #Get a skewNormal Distribution
                 browser('test skewNormal')
                 set.seed(123)
                 skewNormalDist <- iSkewNormal(
                   n = 10000,
                   LoadMean,
                   LoadMax,
                   LoadMin  # interpreted as 2.5% quantile
                      # interpreted as 97.5% quantile
                 )

                 #pick a random value from skewNormalDist

                 LoadValRand <- sample(skewNormalDist,1)
                 Load1 <- LoadValRand
                 browser('test skewNormal')
               } else {Load1 <- as.numeric(loadTracker [CaseEnum, LoadEnum])
             }


          } else {Load1 <- as.numeric(loadTracker [CaseEnum, LoadEnum]) }


################################### Extract Loading End ####################################################

      Vol1 <- as.numeric(loadTracker[CaseEnum, FlowRateIndex])
      #if(LoadEnum == 4){"BOD stop"}
      if (length(lastTankRowIndex) > 0) {
        Load2 <- lastTank[[1,2]][[TimeStep, LoadEnum]]
        #if(LoadEnum == 1){
          VolIndex <- length(lastTank[[1,2]][1,])
          Vol2 <-lastTank[[1,2]][[TimeStep, VolIndex]]
        #} else {
        #  Vol2 <- 0
        #} ############## NB volume is always mixed, code below decides if it affects total


        mixedLoadList <- iMix(Vol1, Load1, Vol2, Load2)
        mixedLoading <- mixedLoadList[[1]]
        mixedVol <- mixedLoadList[[2]]

        # BOD is being mixed to 15.2 above HHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHHH
        loadTracker[CaseEnum, LoadEnum] <- mixedLoading
        if(LoadEnum == (FlowRateIndex -1)){
          loadTracker[CaseEnum, FlowRateIndex] <- mixedVol  #Only add volume if all loadings are completed
          newLoadingVolumeAdded <- 1
          }


        dfSysTanks[[lastTankRowIndex,2]][TimeStep, LoadEnum] <- mixedLoading
        templist <-  colnames(dfSysTanks[[1,2]])
        aTankVolIndex <- grep("^TotalVolume$", colnames(dfSysTanks), ignore.case = TRUE)
        aTankmyDFTotVolIndex <- grep("^TotalVolume$", templist, ignore.case = TRUE)


        # If this is the first loading AND the first water arriving in the tank for that time step, then either set the total volume to this Cases flow rate (for an independent Case) or add to the existing total volume
        #the flow rate from the new case.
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
        loadTest <<- Load1
        CaseOutTankIndexTest <<-CaseOutTankIndex
        dfSysTanks[[CaseOutTankIndex,2]][TimeStep, LoadEnum] <- Load1
        templist <-  colnames(dfSysTanks[[1,2]])
        aTankVolIndex <- grep("^TotalVolume$", colnames(dfSysTanks))
        aTankmyDFTotVolIndex <- grep("^TotalVolume$", templist, ignore.case = TRUE)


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
  #browser("Dev Type")
  #Find ther NBS absraction infor for the NBSDevice for this CASE
  loadNBSDevIndex <- grep("nbs_device_id", colnames(Systemdf), ignore.case = TRUE)
  NBSDeviceID <- Systemdf[sysRowInt,loadNBSDevIndex]
  NBSDeviceIndex <- grep(NBSDeviceID, rownames(Absdf), ignore.case = TRUE)


  #Get the flow capacity for the NBSDe
  NBSDeviceCapacityIndex <- grep("capacity", colnames(Absdf), ignore.case = TRUE)
  FlowCapacity <- as.numeric(Absdf[NBSDeviceIndex, NBSDeviceCapacityIndex])

  #Get the NBSDeviceType
  NBSDeviceTypeIndex <- grep("^device_type$", colnames(Absdf), ignore.case = TRUE)
  NBSDevType <- Absdf[NBSDeviceIndex, NBSDeviceTypeIndex]


  Remainder <- -1
  FirstPass <- 0


  ##################### END OF NICE.MAIN.CASELOOP  ######################################
  #browser("LoadLoopEnd")#
  return(dfSysTanks)


}



NICE.Main3.NBSImpactCalc <- function(CaseLoad, TimeStart, TimeStep, NBSDeviceIndex, Absdf, Systemdf, dfSysTanks, CaseOutPut, NBSDeviceOutputTo, NBSSystemdfIndex,  SysTankCaseIndex, tankName2) {


  ####################################################################################
  #################### Set Up ##################################################
  ####################################################################################
  LoadEnum <- 1
  #browser('Start of NBSImpactCalc')

  if(is.list(CaseLoad)){CaseLoadM <- CaseLoad[[1]]} else {CaseLoadM <- CaseLoad}

  #if(grepl("Coconut", tankName2)){     USE TO BREAK BY NBS NAME
    #browser("coconut")
  #}


  ##Check capacity of NBS



  #browser("FlowRate Grepper")

  FlowRateIndex <- grep("^flowrate$", colnames(CaseLoadM), ignore.case = TRUE)
  Absdf1 <- Absdf
  Absdf <- Absdf1
  Systemdf1 <- Systemdf
  Systemdf <- Systemdf1 # Prevent R looking at any global variable that might have been set by running in R Studio

  CaseOutPut1 <- CaseOutPut
  NBSDeviceOutputTo1 <- NBSDeviceOutputTo
  tankName3 <- tankName2

  #Temporary Hard Code for ReCycles
  Cycle <- 1 #Take this from System Table???

  #GET THE NBSDev
  AbsdfDevTypeIndex <- grep("^device_type$", colnames(Absdf), ignore.case = TRUE)
  NBSDevType <- Absdf[NBSDeviceIndex, AbsdfDevTypeIndex]

  #Handle Overflow
  #OverflowIndex <- grep("^Overflow$", colnames(CaseLoadM))
  #OverflowTankName <- Systemdf[NBSDeviceIndex, OverflowIndex]

  #Get the capacity of the NBS
  #browser("NBS Capacity")
  AbsdfCapacityIndex <- grep("^CAPACITY$", colnames(Absdf), ignore.case = TRUE)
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
  #if(tankName == "HF1"){
  #  browser("tankName")
  #}
  #debug(iTank)
 if(tankName == "Tank_Pair6_worst_LGW1_worst") {
   x <- 1
   browser("tn")
   }

  Load1 <- 0
  Vol1 <- 0

  CaseLoadMTotVolIndex <- grep("^TotalVolume$", colnames(CaseLoadM), ignore.case = TRUE)


  CaseLoadMIndex1 <- 1
  CaseLoadMIndex2 <- 1

  TimeStepHold <- TimeStep

  CaseLoadMIndex1 <- TimeStep

  #browser('CaseLoadM Loop1')
  while (CaseLoadMIndex1 <= length(CaseLoadM[,1])) {  #Loop Each Time Step P#
    #browser('CaseLoadM Loop1')
    TimeStep <- CaseLoadMIndex1  #Temp time stem just to loop through for overflow

    CaseLoadMTotalVolume <- CaseLoadM[CaseLoadMIndex1, CaseLoadMTotVolIndex]
    if(is.na(CaseLoadMTotalVolume)) { } else {


      ##########################################################################
      ##########################################################################

      #browser("Capacity Check")
      overflowvol <- CaseLoadMTotalVolume - NBSCapacity
      if(overflowvol > 0) {
        CaseLoadM[CaseLoadMIndex1, CaseLoadMTotVolIndex] <- NBSCapacity # !!!!  Reduce the loading to Capacity
      }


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
              if(exists("CaseEnum") == FALSE) {
                CaseEnum <- -1
                #browser("NO CASE")
                warning("No Overflow Tank Specified")
              }
              #browser("overflow")
              dfSysTanksPlusoverflow <- iTank(tankName, CaseOutPut, CaseEnum, MixSwitch, IOSwitch, dfSysTanks, Load1, Vol1, TimeStep, LoadEnum)

              #Test if a new tank waqs added

              dfSysTanksLength <- length(dfSysTanks[,1])
              dfSysTanksPlusoverflowlength <- length(dfSysTanksPlusoverflow[,1])
              if(is.null(dfSysTanksLength)){
                #Both are null so make the same as a new row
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
                  aTankVolIndex <- grep("^TotalVolume$", colnames(dfSysTanks), ignore.case = TRUE)
                  aTankmyDFTotVolIndex <- grep("^TotalVolume$", templist, ignore.case = TRUE)

                  Vol2  <- dfSysTanks[[dfSysTanksIndex,2]][CaseLoadMIndex1, aTankmyDFTotVolIndex]
                  dfSysTanks <- dfSysTanksPlusoverflow
                  Load2 <- dfSysTanks[[dfSysTanksIndex,2]][CaseLoadMIndex1, LoadEnum]


                  mixedLoadList <- iMix(Vol1, Load1, Vol2, Load2)
                  mixedLoad <- as.numeric(mixedLoadList[[1]])
                  mixedVol <- as.numeric(mixedLoadList[[2]])



                  # Update SysTank
                  if(mixedLoad == 15.14){browser('stop')}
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
          #browser("CaseLoad1 Loop Overflow")
          CaseLoadMIndex2 <- CaseLoadMIndex2 +1 }
      }# No Overflow

      ###########################################################################
      ##########################################################################

    }

    CaseLoadMIndex1 <- CaseLoadMIndex1 + 1}
  #Caclulate the amount of overflow and the amount treated (less than or equal to capacity)

  #Returm tp global TimeStep
  TimeStep <- TimeStepHold


  ############################ OVER FLOW END ###################################
  ##############################################################################


  ##############################################################################
  ##################### NBS START ##############################################
  ##############################################################################

  #Get the Name of the Tank the NBS Outputs To

  dfSysColLen <- length(dfSysTanks[SysTankCaseIndex,])
  OutPutTankName <- dfSysTanks[SysTankCaseIndex,][dfSysColLen]

  ###################### Accumulation Phase ####################################


  #1) Check if NBS has a start time in the system table
  if(is.null(Systemdf$StartTime[NBSSystemdfIndex])){temp <- 1} else {


    if(is.na(Systemdf$StartTime[NBSSystemdfIndex])){ temp <- 1 } else
    {

      #2) If the start time is not immediate, accumulate the effluent until the start time
      #using iMix and set the prior time step loadings to 0
      i <- 1
      if(Systemdf$StartTime[NBSSystemdfIndex] > 0) {

        while(i < NBSSystemdfIndex){  #For each  time step prior to the start time of the NBS

          #For each loading move accumulate to the next time step.
          j <- 1
          #browser("Accumulation")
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

  # #--------------------------- XPL ----------------------------------------------
  # #  For use with Segmented Models
  # CaseLoadMVol <- CaseLoadM[CaseLoadMIndex1, CaseLoadMTotVolIndex]
  # XPLEnd <<- XPLStart + CaseLoadMVol
  # #------------------------------------------------------------------------------
  filterApplied <- 0
  if(length(FlowRateIndex) < 1) {browser()}

  while (LoadEnum <= (FlowRateIndex -1)) {    #LOADING LOOP for NBSImpactCalc
    warning(paste0("cleaning phase load", LoadEnum))
    #browser("cleaning phase 1")
    loadingName <- colnames(CaseLoadM)[LoadEnum]
    loadNameStr <- paste0("^",loadingName,"$")
    #if(loadingName == "bod"){browser("loadName")}
    Absdf_LoadEnum <- grep(loadNameStr,colnames(Absdf), ignore.case = TRUE)

    print("!!!!!!!!!!!!!!!! get load Enum from Absdf !!!!!!!!!!!!!!!!")
    print(Absdf_LoadEnum)

    #browser("Cycle Loop Start")
    if(loadingName == "geoCol1"){
      #if(TimeStep == 4) {
      #browser("geoCol1")
      #}
    }
    #warning(loadingNameStr)
    #warning(Absdf_LoadEnum)
    #warning(FlowRateIndex)



    #^TotalVolume$

    # Cycle and update CaseLoad until cycles complete, then pass CaseLoad On
    #browser("Check if Case Load Exists before applying to the NBS Device ")
    #if(TimeStep == 3){browser("stop time 3")}
    if(is.null(CaseLoadM[TimeStep, LoadEnum]))  {caseloadisnull <- 1} else
      if(is.na(CaseLoadM[TimeStep, LoadEnum])) {caseloadisna <- 1} else {
        if (CaseLoadM[TimeStep, LoadEnum] > 0) {
          Cycle <- 1  #!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! HARD CODED, Should come from System table
          #browser("Cycle Loop Start")
          if(loadingName == "geoCol1"){
            #if(TimeStep == 4) {
              #browser("loading name found")
            #}
          }
          skipLoading <- 0
          if(length(Absdf_LoadEnum) < 1) {
            #browser("contaminant missing from NBS Unit set")
            warning(paste0("NBS Unit has no parameter for  this contaminant", loadNameStr))

            # Enter untreated and skip
            loadExtract <- 0
            skipLoading <- 1
          }
          while (Cycle > 0){  #How many times to cycle the effluent through the NBS PER TIME STEP
            #browser("Case Load Exists and Cycle > 0")

            ################## Types are case sensitive !!!!!!!!!!!!!!!! ###########
            ###################################################################################################### SWITCH HERE FOR OTHER DEVICE TEMPLATES

            ############################# TEST FOR MALFORMED NBS Parameters ######################

            #DETECT UTF 8 and WARN
            #browser("UTF8")
            UTF8 <- iconv(Absdf[NBSDeviceIndex, Absdf_LoadEnum], "UTF-8", "ASCII", sub="A")
            testChar0 <- identical(UTF8, character(0))
            if(testChar0 == FALSE) {
              if(grepl("AAA",UTF8) == TRUE){
                warning(paste0("WARNING - UTF8 Detected in NBS Unit Parameter:", loadingName))
                stop(paste0("WARNING - Error in NBS Unit:", loadingName))
              }
            }




            ################## END TEST FOR MALFORMED NBS Params #########################

            if(skipLoading < 1){
              #browser("select filter")
              #if(Absdf_LoadEnum == 2){browser("loadstop")}
            if (NBSDevType == "simple.filter") {
              #browser("Simple Filt")

              #if(TimeStep == 11) {
                #browser("t = 11")
              #}

              #Check Select if the laod is a simple, range or error margin.
              if (Absdf_LoadEnum == 1){browser = "Absdf"}
              if (grepl("±", Absdf[NBSDeviceIndex, Absdf_LoadEnum] , fixed=TRUE, ignore.case = TRUE)) {
                #Calculate a number at random from a normal distribution within the range

                #Parse the string into mean and max-min
                #testString <- "87.2±3"
                AbsStr <- str_split(Absdf[NBSDeviceIndex, Absdf_LoadEnum], "±", n = Inf, simplify = FALSE)
                AbsMean <- as.numeric(AbsStr[[1]][1])
                AbsRange <- as.numeric(AbsStr[[1]][2])



                #browser("worst check")
                #################################### CHECK FOR WORST AVRG BEST Options, DEFAULT is AVRG ###################
                if (grepl("_worst", OutPutTankName, fixed=TRUE, ignore.case = TRUE)) {
                  AbsRate <- AbsMean - AbsRange
                } else if (grepl("_rand", OutPutTankName, fixed=TRUE, ignore.case = TRUE)) {
                  #Get the SD using the range rule  s = (Maximum – Minimum)/4
                  AbsSD = ((AbsMean+AbsRange)-(AbsMean - AbsRange))/4
                  # Draw a value from the normal distribution
                  AbsValRand <- rnorm(1, AbsMean, AbsSD)
                  AbsRate <- AbsValRand
                  } else if (grepl("_best", OutPutTankName, fixed=TRUE, ignore.case = TRUE)) {
                    AbsRate <- AbsMean + AbsRange
                    } else { AbsRate <- AbsMean} ####### DEFAULT TO AVERAGE



                loadExtract <- ((CaseLoadM[TimeStep, LoadEnum] / 100) * AbsRate)

              } else if (grepl(":", Absdf[NBSDeviceIndex, Absdf_LoadEnum] , fixed=TRUE, ignore.case = TRUE)) {
                #Calculate a random value in the range.
                #browser("NBS :")
                #testString <- "80:90"
                AbsStr <- str_split(Absdf[NBSDeviceIndex, Absdf_LoadEnum], ":", n = Inf, simplify = FALSE)
                AbsMin <- as.numeric(str_trim(AbsStr[[1]][1]))
                AbsMax <- as.numeric(str_trim(AbsStr[[1]][2]))




                #################################### CHECK FOR WORST AVRG BEST Options, DEFAULT is AVRG ###################
                if (grepl("_worst", OutPutTankName, fixed=TRUE, ignore.case = TRUE)) {
                  AbsRate <- AbsMin
                } else if (grepl("_rand", OutPutTankName, fixed=TRUE, ignore.case = TRUE)) {

                  # Draw a value from the range
                  AbsValRand <- runif(1, min=AbsMin, max=AbsMax)
                  AbsRate <- AbsValRand
                } else if (grepl("_best", OutPutTankName, fixed=TRUE, ignore.case = TRUE)) {
                  AbsRate <- AbsMax
                } else { AbsRate <- ((AbsMin - AbsMax) / 2)} ####### DEFAULT TO AVERAGE

                loadExtract <- ((CaseLoadM[TimeStep, LoadEnum] / 100) * AbsRate)

              } else if(grepl("&", Absdf[NBSDeviceIndex, Absdf_LoadEnum] , fixed=TRUE, ignore.case = TRUE)) {
                # Assume the second term is the actual standard deviation
                #testString <- "80&20.1"

                AbsStr <- str_split(Absdf[NBSDeviceIndex, Absdf_LoadEnum], "&", n = Inf, simplify = FALSE)
                AbsMean <- as.numeric(AbsStr[[1]][1])
                AbsSD <- as.numeric(AbsStr[[1]][2])



                #################################### CHECK FOR WORST AVRG BEST Options, DEFAULT is AVRG ###################
                if (grepl("_worst", OutPutTankName, fixed=TRUE, ignore.case = TRUE)) {
                  AbsRate <- AbsMean - AbsSD
                } else if (grepl("_rand", OutPutTankName, fixed=TRUE, ignore.case = TRUE)) {
                  AbsValRand <- rnorm(1, AbsMean, AbsSD)
                  AbsRate <- AbsValRand
                } else if (grepl("_best", OutPutTankName, fixed=TRUE, ignore.case = TRUE)) {
                  AbsRate <- AbsMean + AbsSD
                } else { AbsRate <- ((AbsMin - AbsMax) / 2)} ####### DEFAULT TO AVERAGE


                loadExtract <- ((CaseLoadM[TimeStep, LoadEnum] / 100) * AbsRate)

              } else {

                loadExtract <- ((CaseLoadM[TimeStep, LoadEnum] / 100) * as.numeric(Absdf[NBSDeviceIndex, Absdf_LoadEnum])) } ####  Abstraction point
                #browser("simple extract stop")
            }

            #Check NBS type

            if (NBSDevType == "lm.filter") {
              #browser("linear filter")
              #retrieve the model

              #https://stackoverflow.com/questions/1395115/storing-r-objects-in-a-relational-database

              zz<-textConnection('tempConnection', 'wb')
              TEXT <- ''
              TEXT <- Absdf[NBSDeviceIndex, Absdf_LoadEnum] #TEXT <- Absdf[CaseEnum, LoadEnum]
              if(is.na(TEXT)){} else {
                OutModel <- readRDS(textConnection(TEXT))



                #TEST DATA END


                #DEFAULT ConditionsDF
                #PercentExtN <- c(0) for unit testing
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
                  #Conditional_index <- grep(ConditionName, colnames(loaddf))
                  Conditional_index <- grep(ConditionName, colnames(dfSysTanks), ignore.case = TRUE)

                  #If the name is found in dfSystanks main use that
                  if(length(Conditional_index) > 0) {
                    Conditions[i] <- dfSysTanks[SysTankCaseIndex, Conditional_index]
                  } else {#else search the loadings matrix
                    Conditional_index <- grep(ConditionName, colnames(dfSysTanks[[1,2]]), ignore.case = TRUE)
                    if(length(Conditional_index) > 0) {
                      Conditions[i] <- dfSysTanks[SysTankCaseIndex, Conditional_index]
                    } else {message("Equation Parameter Not Found. Please Check the loadings Table")}

                  }



                  Conditional_index <- 0
                }

                # HardCoded Conditionals  ##############################################################
                # A list of special conditions which might be part of a model but must be calculated ###
                ########################################################################################

                if (ConditionName == "FlowCapacityRatio") {
                  Conditional_index <- grep("FlowRate", colnames(loaddf), ignore.case = TRUE)
                  FlowR <- loaddf[SysTankCaseIndex, Conditional_index]

                  Conditional_index <- grep("CAPACITY", colnames(Absdf), ignore.case = TRUE)
                  CapacityR <-Absdf[NBSDeviceIndex, Conditional_index]
                  CapacityR <- as.numeric(CapacityR)
                  Conditional_index <- grep("FlowCapacityRatio", names(Conditions), ignore.case = TRUE)
                  #browser("Conditions Check")
                  Conditions[Conditional_index] <- FlowR/CapacityR
                }




                CaseModeldf <<- data.frame(as.list(Conditions))
                OutModel <<- OutModel


                #CALL iLinear
                AbstractionPercent <- iLinear(OutModel, CaseModeldf)  #Pass model and prediction terms here

                loadExtract <- ((CaseLoadM[TimeStep, LoadEnum] / 100) * AbstractionPercent)
                #loadExtract <- ((loadTracker [CaseEnum, LoadEnum] / 100) * AbstractionPercent)
                CaseModeldf <<- 0
                OutModeldf <<- 0
              }


            }

            if (NBSDevType == "glm.filter") {

              #browser("glm")
              #retrieve the model

              #https://stackoverflow.com/questions/1395115/storing-r-objects-in-a-relational-database

              zz<-textConnection('tempConnection', 'wb')
              TEXT <- ""
              TEXT <- Absdf[NBSDeviceIndex, Absdf_LoadEnum]  # Absdf[CaseEnum, LoadEnum]

              if(is.na(TEXT)){} else {

                OutModel <- readRDS(textConnection(TEXT))


                #DEFAULT ConditionsDF for unit testing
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
                  #Conditional_index <- grep(ConditionName, colnames(loaddf))
                  Conditional_index <- grep(ConditionName, colnames(dfSysTanks), ignore.case = TRUE)

                  #If the name is found in dfSystanks main use that
                  if(length(Conditional_index) > 0) {
                    Conditions[i] <- dfSysTanks[SysTankCaseIndex, Conditional_index]
                  } else {#else search the loadings matrix
                    Conditional_index <- grep(ConditionName, colnames(dfSysTanks[[1,2]]), ignore.case = TRUE)
                    if(length(Conditional_index) > 0) {
                      Conditions[i] <- dfSysTanks[SysTankCaseIndex, Conditional_index]
                    } else {message("Equation Parameter Not Found. Please Check the loadings Table")}

                  }



                  Conditional_index <- 0
                }

                # HardCoded Conditionals  ##############################################################
                # A list of special conditions which might be part of a model but must be calculated ###
                ########################################################################################

                if (ConditionName == "FlowCapacityRatio") {
                  Conditional_index <- grep("FlowRate", colnames(loaddf), ignore.case = TRUE)
                  FlowR <- loaddf[SysTankCaseIndex, Conditional_index]

                  Conditional_index <- grep("CAPACITY", colnames(Absdf), ignore.case = TRUE)
                  CapacityR <-Absdf[NBSDeviceIndex, Conditional_index]
                  CapacityR <- as.numeric(CapacityR)
                  Conditional_index <- grep("FlowCapacityRatio", names(Conditions), ignore.case = TRUE)
                  #browser("Conditions Check")
                  Conditions[Conditional_index] <- FlowR/CapacityR
                }




                CaseModeldf <<- data.frame(as.list(Conditions))
                OutModel <<- OutModel



                #CALL iLinear
                AbstractionPercent <- iGlm(OutModel, CaseModeldf)  #Pass model and prediction terms here

                #loadExtract <- ((loadTracker [CaseEnum, LoadEnum] / 100) * AbstractionPercent)
                loadExtract <- ((CaseLoadM[TimeStep, LoadEnum] / 100) * AbstractionPercent)
              }

            }

            if (NBSDevType == "segmented.filter") {
              #browser("segmeted filter selected")
              OutModel <- 0

              #--------------------------- XPL ----------------------------------------------
              #  Get the current inflow volume and add it to prior processed water
              CaseLoadMVol <- CaseLoadM[TimeStep, CaseLoadMTotVolIndex]
              XPLStart <<- XPLEnd
              XPLEnd <<- XPLStart + CaseLoadMVol
              #------------------------------------------------------------------------------

              loadExtract <- iSegmentedCaller(OutModel, CaseEnum, LoadEnum, loadingName, XPLStart, XPLEnd, NBSDeviceIndex, dfSysTanks, SysTankCaseIndex, TimeStep)

            }

            # WORKING DRAFT
            if (NBSDevType == "CWBiModel.filter") {

              #browser("bimodal")
              loadExtract <- iCWetland.BiModal.Caller(OutModel, CaseEnum, LoadEnum, loadingName, XPLStart, XPLEnd, NBSDeviceIndex, dfSysTanks, SysTankCaseIndex, TimeStep) ###CaseEnum, LoadEnum, loadingName, FlowIn, XPLStart)


            }

            if (NBSDevType == "Bespoke") {

              #UNSUSED PLACE HOLDER FOR JSON Held Class
            }


            #browser("NBS Applied, about to record result")
            #loadTracker [CaseEnum, LoadEnum] <-  loadTracker [CaseEnum, LoadEnum] - loadExtract

            } #END SKIP LOADNGS
            if(exists("loadExtract")){

              if(is.na(loadExtract)){loadExtract <- 0} # Set load Extract to zero if there is no effect of device on that loading
              if(loadExtract > CaseLoadM[TimeStep, LoadEnum] ) {loadExtract <- CaseLoadM[TimeStep, LoadEnum]} #Cannot have negative loading


              #browser("retention time")
              #NBSRetentionFldIndex <- grep("^retention_time$", colnames(Absdf), ignore.case = TRUE)
              #NBSRetentionTime <- as.numeric(Absdf[NBSDeviceIndex, NBSRetentionFldIndex])


              #CaseLoadM[(TimeStep + NBSRetentionTime), LoadEnum] <- CaseLoadM[TimeStep, LoadEnum] - loadExtract # '[red] @Purple Update the loadings  !!! VIP VIP VIP !!!
              #CaseLoadM[TimeStep, LoadEnum] <- 0 #The effluent has moved in the retention time so set the original to 0

              #Retention time now handled in System16.R
              CaseLoadM[TimeStep, LoadEnum] <- CaseLoadM[TimeStep, LoadEnum] - loadExtract # '[red] @Purple Update the loadings
              if(CaseLoadM[TimeStep, LoadEnum] == 15.14){browser("stop")}

              ################################################################################
              ##################### Bi PRODUCTS   ############################################
              ################################################################################

              #browser("BiP")
              #Output BiProducts
              BiPRatSwitch <- FALSE # BiProduct support is not included at v1.0
              if(BiPRatSwitch <- TRUE) {


                #Check if tank is overflow ir discharge tank
                oFlowCheck <- grep("overflow", tankName2, ignore.case = TRUE)  ########## NB CHECK TANK NAME CONvENTION TO DO !!!!!!!!!!!!!
                if (identical(oFlowCheck, integer(0))) {} else { #overflow has no biproduct

                  #Check if BiPTable Exists create it not.
                  # BiP Table as one colum for each BiP and one row for each Tank
                  #receiving effluent from an NBS Unit
                  #browser(text = "BiP")
                  CheckBiPTable <- if (exists("BiPTable")) TRUE else FALSE

                  BiPCheckRank <- 0
                  if (CheckBiPTable == TRUE) {

                    #Check if BiP has a row for this tank already

                    BiPtankNameIndex <- which(BiPTable$NBSOutTank == tankName2)
                    if (length(BiPtankNameIndex) > 0) {  #The Row Exists so move one
                      BiPCheckRank <- 1


                    } else {  #The table exists but needs a new row
                      new_row <- as.list(setNames(numeric(length(BiPTable)), names(BiPTable)))
                      new_row_BiP <- as.data.frame(new_row, stringsAsFactors = FALSE)
                      BiPTable<- rbind(BiPTable, new_row_BiP)
                      BiPTable$NBSOutTank <- c(tankName2)
                      BiPLastRow <- length(BiPTable[1])
                      BiPTable[BiPLastRow]$NBSOutTank <- tankName2
                      BiPCheckRank <- 2
                    }


                  }
                  else { #Create a new BiProducts table and Add a new row
                    BiPTable <- BiPRatioTable[0,]
                    new_row <- as.list(setNames(numeric(length(BiPTable)), names(BiPTable)))
                    new_row_BiP <- as.data.frame(new_row, stringsAsFactors = FALSE)
                    BiPTable<- rbind(BiPTable, new_row_BiP)
                    NBSOutTank <- c(tankName2)
                    BiPTable <- cbind(NBSOutTank, BiPTable)
                    BiPCheckRank <- 3
                  }



                  #Get the Columns in the BIPRatioTable with common Field Name element
                  #browser(text = "BiP")
                  loadingsColNames <- colnames(CaseLoadM)
                  loadingName <- loadingsColNames[LoadEnum]
                  loadingBiPIndex <- grep(loadingName, colnames(BiPRatioTable))

                  #Get the Name of the BiProduct
                  #BiPName <- BiPRatioTable[]

                  #Multiple the loadExtract by the ratio in BiPRatioTable and add to BiPTable
                  i <- 0
                  BiPLastRow <- length(BiPTable[1])


                  for (i in loadingBiPIndex){
                    if (i > 1) {


                    if (BiPCheckRank == 1) {
                      BiPUpdateRow <- BiPtankNameIndex

                    } else {
                      BiPUpdateRow <- BiPLastRow

                    }

                    #find which case of BiProduct to Apply

                    BiPRatRowIndex <- which(rownames(BiPRatioTable) == tankName2)



                    BiPTable[BiPUpdateRow, i] <- BiPTable[BiPUpdateRow,i] + (loadExtract * BiPRatioTable[BiPRatRowIndex, i])

                    # Check if BiProduct is present in loading table

                    BiPLoadingName <- rownames(BiPTable[i])

                    CaseLoadMFieldIndex <- grep(BiPLoadingName, colnames(CaseLoadM), ignore.case = TRUE)
                    if (length(CaseLoadMFieldIndex) > 0) {
                      CaseLoadM[(TimeStep + NBSRetentionTime), CaseLoadMFieldIndex] <- CaseLoadM[CaseLoadM[TimeStep, CaseLoadMFieldIndex] , CaseLoadMFieldIndex] +  (loadExtract * BiPRatioTable[BiPRatRowIndex, i])

                    }


                    } #if i
                  } # End  oFlow check
                }





              } #///////////////////// END BIPRODUCTS  /////////////////////////////////


            filterApplied <- 1
            } else {loadExtract <- 0}
            print(loadExtract)
            #browser("loadExtract")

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



    #} close for if reciculate 283

    LoadEnum <- LoadEnum + 1 }
     #browser("flow water onward")

   #Apply the result
   #browser("Update CaseLoadM with LoadExtract")
   #browser("volume update")
   #NO NEED TO UPDATE VOLUME HERE????????????????????????
   #CaseLoadM[TimeStep, CaseLoadMTotVolIndex] <- CaseLoadM[TimeStep, CaseLoadMTotVolIndex] + CaseLoadM[TimeStep, CaseLoadMTotVolIndex]
   #   CaseLoadM[(TimeStep + NBSRetentionTime), CaseLoadMTotVolIndex] <- CaseLoadM[(TimeStep + NBSRetentionTime), CaseLoadMTotVolIndex] + CaseLoadM[TimeStep, CaseLoadMTotVolIndex]
   #    if (is.na(CaseLoadM[(TimeStep + NBSRetentionTime), CaseLoadMTotVolIndex])) {CaseLoadM[(TimeStep + NBSRetentionTime), CaseLoadMTotVolIndex] <- CaseLoadM[TimeStep, CaseLoadMTotVolIndex] }


  ##############################################################################
  ###################### NBS END ###############################################
  ##############################################################################

  #browser('NBS Load Loop Completed')



  NBSCalcOutList <- list(dfSysTanks, CaseLoadM)
  #browser("NBS End")
  return(NBSCalcOutList)

}

Nice.Main3.TankMixer <- function(sourceTankName, targetTankName, dfSysTanks,timelag) {

  #for each time step in tank1, for lead lcading in tank 1, call iTank with tanke name <- tank 2
  #Apply lag
  #browser("TankMix Start")
  sourceTankIndex <- which(dfSysTanks$TankCol == sourceTankName)
  targetTankIndex <- which(dfSysTanks$TankCol == targetTankName)

  if( (length(sourceTankIndex))+(length(targetTankIndex)) < 2) {
    if(length(sourceTankIndex)==1) {
      #browser("tank renaming")  #########  IMPORTANT - THIS DOES NOT RESPECT LINK TIME !!
      #Copy the tank whole
      sourceTankCopy <- dfSysTanks[sourceTankIndex,]
      dfSysTanks <- rbind(dfSysTanks, sourceTankCopy)
      sysTankRLen <- nrow(dfSysTanks)
      #give it the new name
      TankColIndex <- grep("TankCol", colnames(dfSysTanks), ignore.case = TRUE)
      dfSysTanks[sysTankRLen, TankColIndex] <- targetTankName
      }

  } else {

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

  CaseLoadMTotVolIndex <- grep("^TotalVolume$", colnames(tank1CaseLoadM), ignore.case = TRUE)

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
            if(exists("CaseEnum") == FALSE) {
              CaseEnum <- -1
              #browser("NO CASE")
            }

            #Add the time lag because we are mixing tanks that could have a link time. Time step applies the current loading to the new tank at the
            #time it arrives.

            TimeStep <- TimeStep + timelag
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
  } # end of if both tanks exist
  return(dfSysTanks)

}

iTank <- function(tankName, CaseOutPut, CaseEnum, MixSwitch, IOSwitch, dfSysTanks, Load1, Vol1, TimeStep, LoadEnum) {
  #browser(text = "iTank")
  #Look for an existing tank and subtank


  dfSysTanks <- dfSysTanks
  aTank = subset(dfSysTanks, TankCol == tankName)



  TankColIndex <- grep("TankCol", colnames(dfSysTanks), ignore.case = TRUE)
  Load1b <- Load1
  Vol1b <- Vol1
  TimeStepB <- TimeStep
  LoadEnumB <- LoadEnum
  #CaseEnumB <- CaseEnum
  # Vol1  The new loading volume
  # Load  1 the new loading
  # Vol2 The total volume of water in the tank
  # Load2 the current amount of pollutant in the tank
  newTank <- 0



  if (is.na(aTank[1,TankColIndex])) { #add the caseoutput as a new tank)
    #dfSysTanks[1, 6] <- "test"
    dfSysTanks <- rbind(dfSysTanks, CaseOutPut[1,])
    sysTankRLen <- nrow(dfSysTanks)

    dfSysTanks[sysTankRLen, TankColIndex] <- tankName
    #dfSysTanks[sysTankRLen, TankColIndex+1] <- subTank
    newTank <- 1

  } else {# MIX the influent with existing contents of the target aTank



    #Index the right tank
    dfSysTanksIndex <- which(dfSysTanks$TankCol == tankName)
    #sysTankRLen <- nrow(dfSysTanks)
    #iMix <- function(Vol1, Load1, Vol2, Load2)



    Vol1 <- Vol1# loadTracker[CaseEnum, FlowRateIndex]
    Load1 <- Load1

    dfSysTotVolIndex <- grep("^TotalVolume$", colnames(dfSysTanks[[1,2]]), ignore.case = TRUE) #Get Colum Index #



    #get the volume of any existing water in the tank at that time step

    #WATER IN TANKS IS PER TIME STEP, WATER COLLECTED IN OVERFLOW TANKS IS MIXED ON RELEASE to Discharge!!!!
    Load2 <- dfSysTanks[[dfSysTanksIndex,2]][TimeStep,  LoadEnum]
    Vol2 <-  dfSysTanks[[dfSysTanksIndex,2]][TimeStep,  dfSysTotVolIndex]

    #If either the loading or the volume already there is zero set both vol and load to zero
    if(is.na(Load2)) {Vol2 <- 0} else {if(Load2 == 0) {Vol2 <- 0}}


    if(is.na(Vol2)) {Vol2 <- 0}
    if(is.na(Load2)) {Load2 <- 0}


    mixedLoadings <- iMix(Vol1, Load1, Vol2, Load2)

    MixedLoad <- as.numeric(mixedLoadings[1])
    MixedVol <- as.numeric(mixedLoadings[2])

    # Update SysTank
    dfSysTanks[[dfSysTanksIndex,2]][TimeStep, LoadEnum] <- MixedLoad
    templist <-  colnames(dfSysTanks[[1,2]])
    aTankVolIndex <- grep("^TotalVolume$", colnames(dfSysTanks), ignore.case = TRUE)
    aTankmyDFTotVolIndex <- grep("^TotalVolume$", templist, ignore.case = TRUE)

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

  #copy the non loading Case data into the Tank
  #browser("Update Tank with non loading case parameters")
  loadColFRI <- grep("^FlowRate$", colnames(loaddf), ignore.case = TRUE)

  loadColIndex <- loadColFRI + 1
  while(loadColIndex <= (length(loaddf))) {
    loadColName <- colnames(loaddf[loadColIndex])
    dfSysTanksColIndex <- grep(paste("^", loadColName, sep = ""), colnames(dfSysTanks), ignore.case = TRUE)

    #Check for inconsistent case parameters

    if(newTank == 1) {
      SysTIndex <- sysTankRLen
    } else {SysTIndex <- dfSysTanksIndex}

    if(is.na(dfSysTanks[SysTIndex,  dfSysTanksColIndex])){} else {
    if(dfSysTanks[SysTIndex,  dfSysTanksColIndex] > 0) {
      if(CaseEnum > 0) {
        if(dfSysTanks[SysTIndex,  dfSysTanksColIndex] != loaddf[CaseEnum, loadColIndex]){
          message("WARNING: Attempting to mix Cases with different non-loading parameters to the same tank. Existing values will be overwritten. To maintain different values supply the NBS from seperate tanks")
        }
      }

    }
    }
    #browser("CaseEnum")
    if(CaseEnum > 0){
      dfSysTanks[SysTIndex,  dfSysTanksColIndex] <- loaddf[CaseEnum, loadColIndex]
    }

    loadColIndex <- loadColIndex + 1
    }
  #browser("End iTank")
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
  #if(TotalVolume == 160) {browser("totalvolume1")}
  MixedLoading <- MixedLoading / TotalVolume  #to get new concentration

  MixedLoadingList <- list(MixedLoading, TotalVolume)

  return(MixedLoadingList)
}

################################################################################
###                NBS Templates                                            ####
################################################################################


iLinear <- function(OutModel, CaesModeldf) {


  #Function parameters > either the dataframe of the data to regress, or the fitted model, a xalue for X representing
  #a vector with a value for each coefficient using the sakme names as the original model.


  #CALLED ONCE PER LOADING PER CASE

  #If from data fit here

  PredictediLmDevN <- predict(OutModel, newdata = CaseModeldf)

  return(PredictediLmDevN)


}

iGlm <- function(OutModel, CaesModeldf) {


  #Function parameters > either the dataframe of the data to regress, or the fitted model, a xalue for X representing
  #a vector with a value for each coefficient using the sakme names as the original model.


  #CALLED ONCE PER LOADING PER CASE

  #If from data fit here


  PredictediGlmDev <- predict(OutModel, newdata = CaseModeldf)

  return(PredictediGlmDev)


}

iSegmentedCaller <- function(OutModel, CaseEnum, LoadEnum, loadingName, XPLStart, XPLEnd, NBSDeviceIndex, dfSysTanks, SysTankCaseIndex, TimeStep) {
  TimeStep <- TimeStep
  #retrieve the model
  #browser('SegCaller')
  #https://stackoverflow.com/questions/1395115/storing-r-objects-in-a-relational-database
  #
   zz<-textConnection('tempConnection', 'wb')

   TEXT <- Absdf[NBSDeviceIndex, LoadEnum]

   if(is.na(TEXT)){loadExtract <- 0} else {

     if (is.list(OutModel)) {} else { OutModel <- readRDS(textConnection(TEXT)) }
   #}



  #DEFAULT ConditionsDF
  #PercentExtN <- c(0)
  #PercentExtP <- c(0)
  #PercentExtColoid <- c(0)
  #FlowCapacityRatio <- c(0.8)
  #Temperature <- c(10)
  #XPL <- c(70)



  #Read required conditions from the model
  Conditions <- OutModel$coefficients
  names(Conditions) <- names(OutModel$coefficients)
  #Set the fist column to the dependent variable (the loading)
  names(Conditions)[1] <- loadingName
  Conditions[1] <- 0

  #loop over each condition and get its value from the SYSTEM TABLE table.
  # THIS CANNOT BE SET PER CASE AS MUTLIPLE CASES MAY BE COMBINED.
  Conditional_index <- 0
  lastCondition_index <- (grep("^U1", names(Conditions), ignore.case = TRUE)) - 1
  #browser("segmented")
  for (i in 2: length(Conditions)) {

    ConditionName <- names(Conditions)[i]
    #Conditional_index <- grep(ConditionName, colnames(loaddf))
    Conditional_index <- grep(ConditionName, colnames(dfSysTanks), ignore.case = TRUE)

    #If the name is found in dfSystanks main use that
    if(length(Conditional_index) > 0) {
      Conditions[i] <- dfSysTanks[SysTankCaseIndex, Conditional_index]
    } else {#else search the loadings matrix
      Conditional_index <- grep(ConditionName, colnames(dfSysTanks[[1,2]]), ignore.case = TRUE)
      if(length(Conditional_index) > 0) {
        Conditions[i] <- dfSysTanks[[SysTankCaseIndex,2]][TimeStep,Conditional_index]
      } else {message("Equation Parameter Not Found. Please Check the loadings Table")}

    }



    Conditional_index <- 0
    if(is.na(Conditions[i])) {
      Warning1 <- paste("WARNING:", loadingName, "Is NA, replacing with 0")
      message(Warning1)
      Conditions[i] <- 0
      }
  }

  # ######################################################################################
  #                               Hard Coded Conditionals                              ###
  # A list of special conditions which might be part of a model but must be calculated ###
  ########################################################################################

  if (ConditionName == "FlowCapacityRatio") {
    Conditional_index <- grep("FlowRate", colnames(loaddf), ignore.case = TRUE)
    FlowR <- loaddf[SysTankCaseIndex, Conditional_index]

    Conditional_index <- grep("CAPACITY", colnames(Absdf), ignore.case = TRUE)
    CapacityR <-Absdf[NBSDeviceIndex, Conditional_index]
    CapacityR <- as.numeric(CapacityR)
    Conditional_index <- grep("FlowCapacityRatio", names(Conditions), ignore.case = TRUE)
    #browser("Conditions Check")
    Conditions[Conditional_index] <- FlowR/CapacityR
  }

  ########################################################################################
  #                                END hard coded Conditionals                         ###
  ########################################################################################

  segConstantPercent <- TRUE # Used in Segmented Regression, HARD CODE, NEEDS TO COME FROM NBS UNIT TABLE
  if (segConstantPercent == TRUE) { #Y return from isegmented treated as a constant percent extraction

    Conditional_index <- grep("^XPL$", names(Conditions), ignore.case = TRUE)
    Conditions[Conditional_index] <- XPL
    CaseModeldf <<- data.frame(as.list(Conditions))
    OutModel <<- OutModel

    #data.frame(Nitrates, Temperature, Coloids, FlowCapacityRatio, XPL)

    #CALL iSegmented
    #browser("segmented")



    segConstantY <- iSegmented(OutModel, CaseModeldf)
    segTotal <- (segConstantY[1] * (XPLEnd - XPLStart)) #Convert Percent to Total here   Seems to havebecome a list, bug in segmented??



  } else {# Y Returned treated as a cumulative weight

    #Build List of XPL and PSI

    XPLBreakPoints <- rep(0, (as.integer((length(OutModel$psi)/2))+1))




    i <- 1
    while ((i <= (length(OutModel$psi)/3))) {

      if ( c(OutModel$psi[i,2])  > XPLStart) {
        if ( c(OutModel$psi[i,2])  > XPLEnd) {
          XPLBreakPoints[i] <- c(OutModel$psi[i,2])

        }
      }
      i <- i + 1
    }


    XPLBreakPoints[i] <- XPLStart
    XPLBreakPoints[i+1] <- XPLEnd
    XPLBreakPointsSorted <- XPLBreakPoints
    i <- 0
    XPLBreakPointsOrder <- sort.list(XPLBreakPoints)
    for (i in  XPLBreakPointsOrder) {
      XPLBreakPointsSorted[i] <-  XPLBreakPoints[XPLBreakPointsOrder[i]]
    }


    #CALCULATE THE AREA UNDER THE Segmented graph#####################
    i <- 1
    segTotal <- 0
    while (i < (length(XPLBreakPointsSorted))) {

      #caclular segStart by passing XLBreakPointsSorted[i] as XPL

      Conditional_index <- grep("XPL", names(Conditions), ignore.case = TRUE)
      Conditions[Conditional_index] <- XPLBreakPointsSorted[i]
      CaseModeldf <- data.frame(as.list(Conditions))

      segStartY <- iSegmented(OutModel, CaseModeldf)
      i = i+1
      #caclulate segEnd by passing XLBreakPointsSorted[i] as XPL
      Conditional_index <- grep("XPL", names(Conditions), ignore.case = TRUE)
      Conditions[Conditional_index] <- XPLBreakPointsSorted[i]
      CaseModeldf <- data.frame(as.list(Conditions))
      segEndY <- iSegmented(OutModel, CaseModeldf)

      segSquare <- segStartY * (XPLBreakPointsSorted[i] - XPLBreakPointsSorted[i-1])  #y times X diff
      segYdiff <- segEndY - segStartY
      segTriangle <- segYdiff * (XPLBreakPointsSorted[i] - XPLBreakPointsSorted[i-1]) #y diff / 2 times X diff
      segTotal <- segTotal + (segSquare + (segTriangle/2))


    }
  }

  #!!!!!!!!!! UNLIKE LM AND GLM, WHICH RETURN THE RAW RESULT OFTHE MODEL (A PERCENTAGE) WHICH IS THEN CONVERTED TO A TOTAL !!!
  #!!!!!!!!!! iSegmented RETURNS THE TOTAL DIRECTLY AS IT MUST BE CALCULATED FROM MULTIPLE CALLS TO THE MODEL !!!!!!!!!!!!!!!!



  loadExtract <- segTotal / (XPLEnd - XPLStart)  #XPL difference gives the total volume of water thus loadExtract per litre
  ##################################################################

  #AbstractionTotal > Assumed thatthe the returned values is the cumulative volume of extracted pollutant in the same units as the laoding.
   }
  return (loadExtract)
}

iSegmented <- function(OutModel, CaesModeldf) {

  #This class implements abstraction via one or more linear trends,where X is the state of saturation and Y the abstraction efficiency.

  # https://CRAN.R-project.org/package=segmented
  #the package will find the correct model type from the Obj



  PredictedSegDev <- predict(OutModel,newdata = CaseModeldf)


  return(PredictedSegDev)

}

iCWetland.BiModal.Caller  <- function( OutModel, CaseEnum, LoadEnum, loadingName, XPLStart, XPLEnd, NBSDeviceIndex, dfSysTanks, SysTankCaseIndex, TimeStep) { ##CaseEnum, LoadEnum, loadingName, FlowIn, XPLStart


  # The first phase must be Cleaning, with each cleaning phase interrupted by one recovery phase. Each period may end with either type of phase.
  # Each cycle will start with the device in the state at which the previous cycle,or period, ended. If the Case is following a previous
  # Case on the same device, whether the state caries between cases will depend on the setting of the Case Independence parameter..

  # Determine if there will be WITHIN Case recycling??   FOR NOT ASSUME NOTE ???????????????????????????????????????????????????????????????????
  #If Recyling then the inflow is devided by the number of cleaning phases and the output from one wet phase is input to the next.
  #If no recyling then then the inflow is divided by the number of cleaning phases, with output from each wet phase accumulated and mixed each time.


  #browser("CWBi")
  loadExtractAccumulator <- 0
  # Get the pattern of wetting and drying

  #loadingCase <- loaddf[CaseEnum,]
  loadingCase <- as.data.frame((dfSysTanks[SysTankCaseIndex,]))
  loadingPatternlist <- as.list(as.numeric(scan(text = loadingCase$PulsePattern, what = "", sep = ":")))


  #Get the bimodal models

  zz<-textConnection('tempConnection', 'wb')
  #TEXT <- Absdf[CaseEnum, LoadEnum]
  TEXT <- Absdf[NBSDeviceIndex, LoadEnum]

  if(is.na(TEXT)){loadExtract <- 0} else {

  biModalList <- as.list(scan(text = TEXT, what = "", sep = ":"))
  biModalVector<- strsplit(TEXT, split = ":")
  biModalList <- c("","","","","")

  OutModel <- 0
  RecoveryModel <- 0

#for unit testing
#   i <- 1
#   for (i in biModalVector) {
#
#     biModalList[i] <- i
#
#   }


#for unit testing
#   OutModel <- 0
#   RecoveryModel <- 0
#
#
#   i <- 1
#   for (i in biModalVector) {
#
#     biModalList[i] <- i
#
#   }

  i <- 2
  while (i <= length(biModalVector[[1]][])) {

    if (biModalVector[[1]][i-1] == "Clean") {
      OutModel <- readRDS(textConnection(biModalVector[[1]][i]))






    }

    if(biModalVector[[1]][i-1] == "Recover") {
      RecoveryModel <- readRDS(textConnection(biModalVector[[1]][i]))

    }
    i <- i+1
  }



  #CaseModel



  p <-1

  #browser("peven")
  while (p <= length(loadingPatternlist)) {


    #Create Logical to check if the loadPattern index is even or odd
    p_logical <- p %% 2 == 0
    #p <- 5
    p_even <- p[p_logical]
    p_even

    # NOTE : OUTMODEL OVER RIDES SEGMENTED CALLER'S OWN MODEL GENERATION
    if (isTRUE(p_even != 0)) { #recovery phase

      #RECOVER PRECONDITIONS - only enter recover if conditions are met

      #Recovery period - given conditions calcutae what proportion of the phase the device is in recovery.

      #Calculate device state at and of recovery period.


      XPLRecovered <- 0
      #browser("call seg from Bi")
      ##### NB XPL Start is passed by value as 0, XPLEnd is passed by value from the pattern list.
      #as.numeric(loadingPatternlist[[p+1]])) is the % of the total timestep that is this for part of the dry phase.

      XPLRecovered <- iSegmentedCaller(RecoveryModel, CaseEnum, LoadEnum, loadingName, 0, as.numeric(loadingPatternlist[[p]]), NBSDeviceIndex, dfSysTanks, SysTankCaseIndex, TimeStep)

      XPLStart <- XPLEnd - XPLRecovered
      if (XPLStart < 0) {XPLStart <- 0}



      #Calculate BiProducts???????????????

      #Return

    } else {#Filter phase


      #browser(text= 'BiModalCaller')
      tempSys <- 0
      tempSys <- dfSysTanks[SysTankCaseIndex,2]
      totVolInd <- length(tempSys[[1]][1,])
      totVol <- tempSys[[1]][TimeStep,totVolInd]
      XPLEnd <- XPLStart + ((totVol/ 100) * as.numeric(loadingPatternlist[[p]])) #adust XPLEnd based on the % of the maximum inflow to be processed
      ##as.numeric(loadingPatternlist[[p+1]])) is the % of the total timestep that is this for part of the wet phase.
      #loadExtract <- iSegmentedCaller(OutModel, CaseEnum, LoadEnum, loadingName, XPLStart, XPLEnd, SysTankCaseIndex, TimeStep)
      loadExtract <- iSegmentedCaller(OutModel, CaseEnum, LoadEnum, loadingName, XPLStart, XPLEnd, NBSDeviceIndex, dfSysTanks, SysTankCaseIndex, TimeStep)

      loadExtractAccumulator <- loadExtractAccumulator + loadExtract

    }


    p <- p + 1

  }


  }
  return (loadExtractAccumulator)
}

iCWetland.BiModal.Filter <- function(OutModel, CaseModeldf, XPLStart, p) {

  loadExtract <- iSegmented(OutModel, CaseModeldf)

  return(loadExtract)

}

iCWetland.BiModal.Recover <- function(RecoveryModel, CaseModeldf, XPLStart, p) {

  recoveredXLP <- iSegmented(RecoveryModel, CaseModeldf)

  return(recoveredXLP)


}

#iConditionals() #This class will adjust abstraction based on If/Then conditions

#Filt.Simple(DevName, Loadings, FlowRateIn, FlowCapacity, Absdf, tankName)  # For calling function from source. #




#}

iSkewNormal <- function(n, LoadMean, LoadMax, LoadMin) {

  # Function to generate skew-normal samples from mean, min, max
  # where min/max are the 95% confidence limits (2.5% and 97.5% quantiles)

    LoadMax1 <- LoadMax
    LoadMin1 <- LoadMin
    LoadMean1 <- LoadMean

    # Objective function to minimize error between target mean/quantiles
    objective <- function(par) {
      xi    <- par[1]
      omega <- abs(par[2])   # scale must be positive
      alpha <- par[3]

      # Compute mean
      delta <- alpha / sqrt(1 + alpha^2)
      mu <- xi + omega * delta * sqrt(2/pi)

      # Compute quantiles
      q_low  <- qsn(0.025, xi, omega, alpha)  # 2.5%
      q_high <- qsn(0.975, xi, omega, alpha)  # 97.5%

      # Squared error
      (mu - mean_val)^2 + (q_low - min_val)^2 + (q_high - max_val)^2
    }
browser('init')
    # Initial guess: (location, scale, skewness)

    init <- c(LoadMean1, abs(LoadMax1 - LoadMin1) / 6, 0)

    # Run optimizer with bounds for stability
    fit <- optim(init, objective, method = "L-BFGS-B",
             lower = c(-Inf, 0.001, -10),  # xi, omega, alpha
             upper = c(Inf, Inf, 10))

    # Extract fitted parameters
    xi    <- fit$par[1]
    omega <- abs(fit$par[2])  # ensure positive scale
    alpha <- fit$par[3]


    # Generate samples
    samples <- rsn(n, xi, omega, alpha)

  return(samples)
}

