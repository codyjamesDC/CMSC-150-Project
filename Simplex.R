simplex = function(tableau){
  # Make a copy of the tableau
  tab = tableau
  
  # Get the number of rows and columns
  nrows = nrow(tab)
  ncols = ncol(tab)
  
  iteration = 0
  maxIteration = 5000
  isFeasible = TRUE
  
  # Initialize iterations list
  iterations = list()
  
  # Main simplex method loop
  while(TRUE){
    # Store current state
    iterations[[iteration + 1]] = list(tableau = tab,iteration = iteration,basicSol = tab[nrows, ])
    
    iteration = iteration + 1
    
    if(iteration >= maxIteration){
      print("\nMAX ITERATIONS REACHED")
      break
    }
    
    # ===============================
    # Step 1: Find the pivot column
    # ===============================
    # Get the last row
    objRow = tab[nrows, 1:(ncols-1)]
    
    # Find the least number with the greatest magnitude 
    pivotCol = which.min(objRow)
    
    # Check if all coefficients are non-negative (optimal)
    if(objRow[pivotCol] >= 0){
      print("\nOptimal solution found!")
      break
    }
    
    # ===============================
    # Step 2: Get the test ratio
    # ===============================
    ratio = c()
    ratioRow = c()
    
    # Traverse to each row and check if the value of the row in the pivot column is greater than zero
    # if it is, then use it to solve for the test ratio of that row, otherwise skip.
    for(i in 1:(nrows-1)){
      if(tab[i, pivotCol] > 0){
        ratio = c(ratio, tab[i, ncols]/tab[i, pivotCol])
        ratioRow = c(ratioRow, i)
      }
    }
    
    # Check if the ratio is empty
    if(length(ratio) == 0){
      isFeasible = FALSE
      break
    }
    
    # Find the lowest ratio
    lowestRatio = ratio[1]
    pivotRow = ratioRow[1]
    
    for(k in 1:length(ratioRow)){
      if(ratio[k] < lowestRatio){
        lowestRatio = ratio[k]
        pivotRow = ratioRow[k]
      }
    }
    
    # ===============================
    # Step 3: Update the rows
    # ===============================
    pivotElement = tab[pivotRow, pivotCol]
    
    # Normalize pivot row
    tab[pivotRow, ] = tab[pivotRow, ]/pivotElement
    
    # Eliminate other rows
    for(i in 1:nrows){
      if(i != pivotRow){
        tab[i, ] = tab[i, ] - (tab[pivotRow, ] * tab[i, pivotCol])
      }
    }
    
    # Extract basic solution
    numVars = ncols
    basicSol = c()
    
    # Initialize all basic solution to zero
    for(i in 1:numVars){
      basicSol = c(basicSol, 0)
    }
    
    # Get the basic solution in the last row and store them to a vector
    for(i in 1:numVars){
      basicSol[i] = tab[nrows, i]
    }
  }
  
  # Get the z value
  zValue = tab[nrows, ncols]
  
  # Create return list
  labeledList = list(finalTableau = tab, basicSolMatrix = basicSol, Z = zValue, feasible = isFeasible, iterations = iterations)
  
  return(labeledList)
}

# setwd("C:/Users/codyj/Desktop/College/SecondYear/CMSC 150/Final Project")
# list.files()