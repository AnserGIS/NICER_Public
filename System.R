#NBS Systems

#This  code will read the NBS System table row by row and run the NBS System in order.
#Connect to the CASE table in post gress and read each line in order,

# FOR EACH ROW #################################################################


# IF the next row is another case,
  #MIX in any prior overflow up to capacity of the new NBS.
  #run the new case
  #Out put from the NBSDevice is MIXED into the tank in THE APPROPRIATE TIME UNIT

  #Update all tanks
  ## Update iTank
    ## Update overflow tank
    ## Update discharge tank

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


# END FOR EACH ROW #############################################################


#Trigger report
#Report from Discharge Tank
#Report from final tank
