# This function is for printing the resulting table if the chosen projects are feasible
printSolution = function(finalSolution, costProject, projectNames){
  
  # Get the optimized value in the RHS of the last row
  optimizedCost = finalSolution[length(finalSolution)]
  
  numProjects = length(costProject)
  numPollutants = 10  # always 10 unless changed
  startCol = numPollutants + numProjects + 1
  endCol = numPollutants + numProjects + numProjects

  cat("\nThe Optimized Cost\n")
  cat(sprintf("The cost of this optimal mitigation project is $%.4f\n\n", optimizedCost))
  
  # ===== TABLE HEADER =====
  cat(sprintf("%-55s %-20s %-20s\n",
              "Mitigation Project", "Number of Units", "Cost"))
  cat(paste(rep("-", 95), collapse=""), "\n")
  
  projectIndex = 1
  
  for(col in startCol:endCol){
    units = finalSolution[col]
    if(units != 0){
      cost = units * costProject[projectIndex]
      cat(sprintf("%-55s %-20.5f %-20.5f\n", projectNames[projectIndex], units, cost))
    }
    projectIndex = projectIndex + 1
  }
}

# setwd("C:/Users/codyj/Desktop/College/SecondYear/CMSC 150/Final Project")
# list.files()