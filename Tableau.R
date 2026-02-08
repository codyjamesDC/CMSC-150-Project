options(max.print = 5000)
options(digits = 4)

source("ProjectSpecs.R")
source("Simplex.R")
source("Solution.R")

initialTableau = function(costProject, constraints, targets){
  # Get the number of projects
  numProjects = length(costProject) # 30
  numPollutants = length(targets) # 10
  
  numMaxUnits = numProjects # 30
  numSlack = numProjects # 30
  
  totalRows = numProjects + 1 # 31
  totalColumns = numPollutants + numMaxUnits + numSlack + 2 # 72
  
  RHS = totalColumns # 72
  
  numProjectConstraintStart = numPollutants + 1 # 11
  numProjectConstraintEnd = numProjectConstraintStart + numProjects - 1 # 40
  
  numSlackStart = numProjectConstraintEnd + 1 # 41
  numSlackEnd = numSlackStart + numSlack - 1 # 70
  
  tab = matrix(0, nrow = totalRows, ncol = totalColumns)
  
  # Columns
  # 1:10 - Pollutant Constraints - 10
  # 11:40 - Project Constraints (<= 20) - 30
  # 41:70 - Slack Variables - 30
  # 71 - Z Column - 1
  # 72 - Solution - 1
  
  # Assign the pollutant constraints
  for(j in 1:numPollutants){
    for(i in 1:numProjects){
      tab[i, j] = constraints[i, j]
    }
  }
  
  # Assign the solution row and negate the values
  for(i in 1:numPollutants){
    tab[totalRows, i] = -targets[i]
  }
  
  # Assign the max project constraints 
  for(i in numProjectConstraintStart:numProjectConstraintEnd){
    tab[totalRows, i] = 20
  }
  
  # Assign the project constraints with negative value
  rowIndex = numProjectConstraintStart
  for(i in 1:numProjects){
    tab[i, rowIndex] = -1
    rowIndex = rowIndex + 1
  }
  
  # Assign the slack variables
  rowIndex = numSlackStart
  for(i in 1:numProjects){
    tab[i, rowIndex] = 1
    rowIndex = rowIndex + 1
  }
  
  # Z column
  tab[totalRows, totalColumns - 1] = 1
  
  # Assign the objective column
  for(i in 1:numProjects){
    tab[i, RHS] = costProject[i]
  }
  
  return(tab)
}

main = function(){
  # Chosen is for the chosen projects
  chosen = chosenProjects()
  
  # If there are no project chosen
  if(length(chosen) == 0){
    cat("\nNo chosen projects!\n")
    return(NULL)
  }
  
  # This is to get the cost of projects chosen
  costProject = mitigationProjectCost(chosen)
  
  # This poll reduction is to get the constraints of each chosen project
  constraints = getConstraints(chosen)
  
  # Get the target pollutants
  targetPoll = targetPollutants()
  
  # Get the project names and pollutant names for labels
  projectNames = rownames(constraints) 
  pollutantNames = colnames(constraints)
  
  # Initial Tableau
  table = initialTableau(costProject, constraints, targetPoll)
  
  # Get the number of projects chosen
  numProjects = length(chosen) 
  
  # Initialize labels on each column and row for their project names and variable names
  colLabels = c(pollutantNames, paste0("X", 1:numProjects), paste0("S", 1:numProjects), "Z", "RHS") 
  rowLabels = c(projectNames, "Objective Row") 
  
  # Put the labels on the table
  colnames(table) = colLabels 
  rownames(table) = rowLabels
  
  # == SIMPLEX ==
  result = simplex(table)
  
  # Check if the project chosen are feasible or not
  isFeasible = result$feasible
  
  # Print all tableau iterations regardless if feasible or not
  cat("\n================== ITERATION DETAILS ==================\n")
  for(i in 1:length(result$iterations)){
    cat(sprintf("\n----- Iteration %d -----\n", result$iterations[[i]]$iteration))
    print(result$iterations[[i]]$tableau)
    
    cat("Basic Solution:\n")
    print(result$iterations[[i]]$basicSol)
  }
  
  if(isFeasible){
    finalSolution = result$basicSol
    
    # Display the final solution vector in full (named row if available)
    cat("\n================== FINAL SOLUTION VECTOR (objective row) ==================\n")
    print(finalSolution[41:(length(pollutantNames) + numProjects + numProjects + 2)])
    
    printSolution(finalSolution, costProject, projectNames)
  } else {
    cat("\nNOT FEASIBLE — the selected project combination cannot meet pollutant targets.\n")
  }
}

main()

# setwd("C:/Users/codyj/Desktop/College/SecondYear/CMSC 150/Final Project")
# list.files()