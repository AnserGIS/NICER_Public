#NBS Systems

#This  code will read the NBS System table row by row and run the NBS System in order.
#Connect to the CASE table in post gress and read each line in order,

# FOR EACH ROW #################################################################

for (sysRowIndex in rownames(Systemdf)) {
  iSysRow <- Systemdf[sysRowIndex,1]

  systemTypeIndex <- grep("^CaseName$", colnames(Systemdf), ignore.case = TRUE)
  sysRowName <- iSysRow[systemTypeIndex]
    testforCase <- grepl("^Case$", iSysRow[systemTypeIndex])

    if (grepl("^CASE", sysRowName, ignore.case = TRUE)) {

    x <- 1
    # IF the  row is a case,
    # Grep the row in the loadings DF by CASE NAME. From this get CaseEnum based on its row index.
    sysRowName <- paste("^", sysRowName, "$", sep= "")
    CaseEnum <- grep(sysRowName, rownames(loaddf), perl = TRUE)








    #Call CaseHandeler

    #MIX in any prior overflow up to capacity of the new NBS.
      #from the CaseLoop

    #run the new case
      # From the Time step loop

    #Out put from the NBSDevice is MIXED into the tank in THE APPROPRIATE TIME UNIT

    #Update all tanks
    ## Update iTank
    ## Update overflow tank
    ## Update discharge tank



  } else {
    x <- 2

  }



  #ELSE IF the next row is an iTank.
  #MIX in any undischarged overflow
  #Apply any time delay in piping between devices
  #look ahead for devices and get their time units
  #Apply any aggregations to smallest of the next steps time units.


  #FOR EACH aggregate iTank division, treat as Case.
  #Apply iTank Conditionals to loadings
  #Apply Division to effluent to each NBS outflow.
  #Process each NBS in Syystem_tbl order

  #Else IF the next row is an NBS, go to next row.



  print(iSysRow)
}

SysRowIndex <- 0



# END FOR EACH ROW #############################################################

#Trigger report

print("loadings")
print(loadings)

print("loadTracker")
print(loadTracker)


print("BiPTable")
print(BiPTable)


print("CaseOutPut")
print(CaseOutPut)


print("dfSysTanks")
print(dfSysTanks)

#Report from Discharge Tank
#Report from final tank
