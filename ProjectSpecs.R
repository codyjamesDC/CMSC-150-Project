# This function is for the matrix of the Complete Pollutant Reductions per Project Unit
pollutantReduction = function(){
  # Initialize the pollutant reduction per project unit
  largeSolarPark = c(60, 0, 0, 0, 0, 0, 0, 0, 0, 0)
  smallSolarInstallations = c(18, 0, 0, 0, 0, 0, 0, 0, 0, 0)
  windFarm = c(55, 0, 0, 0, 0, 0, 0, 0, 0, 0)
  gasToRenewablesConversion = c(25, 1, 0.2, 0.1, 1.5, 0.5, 2, 0.05, 0.01, 0.3)
  boilerRetrofit = c(20, 0.9, 0.4, 0.2, 0.1, 0.05, 1.2, 0.02, 0.01, 0.05)
  catalyticConvertersForBuses = c(30, 2.8, 0.6, 0.8, 0, 0.5, 5, 0.01, 0.05, 0.02)
  dieselBusReplacement = c(48, 3.2, 0.9, 1, 0, 0.7, 6, 0.02, 0.08, 0.03)
  trafficSignal = c(12, 0.6, 0.1, 0.4, 0.05, 0.2, 3, 0.02, 0.02, 0.01)
  lowEmissionStoveProgram = c(2, 0.02, 0.01, 0.7, 0, 0.01, 1.5, 0.03, 0.2, 0)
  residentialInsulation = c(15, 0.1, 0.05, 0.05, 0.02, 0.02, 0.5, 0, 0, 0.01)
  industrialScrubbers = c(6, 0.4, 6, 0.4, 0, 0.1, 0.6, 0.01, 0.01, 0)
  wasteMethaneCaptureSystem = c(28, 0.2, 0.1, 0.05, 8, 0.2, 0.1, 0, 0, 0.05)
  landfillGasToEnergy = c(24, 0.15, 0.05, 0.03, 6.5, 0.1, 0.05, 0, 0, 0.03)
  reforestation = c(3.5, 0.04, 0.02, 0.01, 0.8, 0.03, 0.1, 0.01, 0.005, 0.005)
  urbanTreeCanopyProgram = c(4.2, 0.06, 0.01, 0.03, 0.6, 0.02, 0.15, 0.005, 0.02, 0.002)
  industrialEnergyEfficiency = c(22, 0.5, 0.3, 0.15, 0.2, 0.1, 1, 0.01, 0.01, 0.03)
  naturalGasLeak = c(10, 0.05, 0.01, 0.01, 4, 0.02, 0.02, 0, 0, 0.01)
  agriculturalMethaneReduction = c(8, 0.02, 0.01, 0.02, 7.2, 0.05, 0.02, 0.1, 0, 0.05)
  cleanCookStove = c(3.2, 0.04, 0.02, 0.9, 0.1, 0.02, 2, 0.05, 0.25, 0)
  railElectrification = c(80, 2, 0.4, 1.2, 0, 0.6, 10, 0.02, 0.1, 0.05)
  evChargingInfrastracture = c(20, 0.3, 0.05, 0.1, 0, 0.05, 0.5, 0.01, 0.01, 0.01)
  biocharForSoils = c(6, 0.01, 0, 0.01, 2.5, 0.01, 0.01, 0.2, 0, 0.02)
  industrialVOC = c(2, 0.01, 0, 0, 0, 6.5, 0.1, 0, 0, 0)
  heavyDutyTruck = c(36, 2.2, 0.6, 0.6, 0, 0.3, 4.2, 0.01, 0.04, 0.02)
  harborElectrification = c(28, 1.9, 0.8, 0.7, 0, 0.2, 3.6, 0.01, 0.03, 0.02)
  blackCarbonReduction = c(1.8, 0.02, 0.01, 0.6, 0.05, 0.01, 1, 0.02, 0.9, 0)
  wetlandsRestoration = c(10, 0.03, 0.02, 0.02, 3.2, 0.01, 0.05, 0.15, 0.02, 0.04)
  householdLPGConversion = c(2.5, 0.03, 0.01, 0.4, 0.05, 0.02, 1.2, 0.03, 0.1, 0)
  industrialProcessChange = c(3, 0.02, 0.01, 0, 0, 0, 0, 0, 0, 1.5)
  behavioralDemandReduction = c(9, 0.4, 0.05, 0.05, 0.01, 0.3, 2.5, 0.01, 0.01, 0.01)
  
  # Compile the projects to a vector
  completeList = c(largeSolarPark, smallSolarInstallations, windFarm, gasToRenewablesConversion,
                   boilerRetrofit, catalyticConvertersForBuses, dieselBusReplacement, trafficSignal,
                   lowEmissionStoveProgram, residentialInsulation, industrialScrubbers,
                   wasteMethaneCaptureSystem, landfillGasToEnergy, reforestation, urbanTreeCanopyProgram,
                   industrialEnergyEfficiency, naturalGasLeak, agriculturalMethaneReduction, cleanCookStove,
                   railElectrification, evChargingInfrastracture, biocharForSoils, industrialVOC, heavyDutyTruck,
                   harborElectrification, blackCarbonReduction, wetlandsRestoration, householdLPGConversion,
                   industrialProcessChange, behavioralDemandReduction)
  
  rowLabel = c("Large Solar Park","Small Solar Installations", "Wind Farm", "Gas-to-Renewables Conversion",
               "Boiler Retrofit", "Catalytic Converters For Buses", "Diesel Bus Replacement", "Traffic Signal/Flow Upgrade",
               "Low-Emission Stove Program", "Residential Insulation/Efficiency", "Industrial Scrubbers",
               "Waste Methane Capture System", "Landfill Gas-to-Energy", "Reforestation (acre-package)", 
               "Urban Tree Canopy Program (street trees)", "Industrial Energy Efficiency Retrofit", "Natural Gas Leak Repair", 
               "Agricultural Methane Reduction", "Clean Cook Stove & Fuel Switching (community scale)", "Rail Electrification", "EV Charging Infrastracture", 
               "Biochar for Soils (per project unit)", "Industrial VOC", "Heavy-Duty-Truck Retrofit", "Port/Harbor Electrification", "Black Carbon Reduction", 
               "Wetlands Restoration", "Household LPG Conversion Program", "Industrial Process Change", "Behavioral Demand-Reduction Program")
  
  colLabel = c("CO2", "NO", "SO2", "PM2.5", "CH4", "VOC", "CO", "NH3", "BC", "N2O")
  
  row = 30
  col = 10
  
  reductionTable = matrix(data = completeList, nrow = row, ncol = col, byrow = TRUE, dimnames = list(rowLabel, colLabel))
  
  return(reductionTable)
}

# This function is for the Target Minimum of each Pollutant in tons
targetPollutants = function(){
  minTarget = c(1000, 35, 25, 20, 60, 45, 80, 12, 6, 10)
  
  return(minTarget)
}

# This function is for the Mitigation Project Costs
mitigationProjectCost = function(chosen){
  projectCost = c(
    4000, 1200, 3800, 3200, 1400, 2600, 5000, 1000, 180, 900, 
    4200, 3600, 3400, 220, 300, 1600, 1800, 2800, 450, 6000, 
    2200, 1400, 2600, 4200, 4800, 600, 1800, 700, 5000, 400
  )
  
  # Initialize the vector for chosen project cost
  projectCostVector = c()
  
  # Traverse to the chosen mitigation projects
  for(i in 1:length(projectCost)){
    # If ith is in the chosen vector, then it is chosen, and append to a vector
    if(i %in% chosen){
      projectCostVector = c(projectCostVector, projectCost[i])
    }
  }
  
  # Return a vector with the project costs
  return(projectCostVector)
}

# This function is for the chosen projects 
chosenProjects = function(){
  chosen = c()
  
  return(chosen)
}

# This function is to get the constraints of the chosen mitigation projects
# Requirement: a vector
getConstraints = function(chosen){
  matrix = pollutantReduction()
  
  # Drop is false to ensure the matrix will not collapse to a vector due to only one project chosen
  return(matrix[chosen, , drop = FALSE])
}

# setwd("C:/Users/codyj/Desktop/College/SecondYear/CMSC 150/Final Project")
# list.files()