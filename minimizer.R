# Maria Kirsten Chin A. Sy
# E-5L
# 2025-11171

plantData <- list(
  # Time block order: 1,2,3,4,5,6
  
  # Operating cost of each plant group by time block
  operating_cost = rbind(
    Coal = c(3800, 3838, 3914, 3990, 3952, 3876),
    Natural_Gas = c(6500, 6565, 6695, 6825, 6760, 6630),
    Geothermal = c(1500, 1515, 1545, 1575, 1560, 1530),
    Hydro = rep(300, 6),
    Oil_based = c(14000, 14140, 14420, 14700, 14560, 14280),
    Solar = rep(40, 6),
    Wind = rep(60, 6)
  ),
  
  # Demand per timeblock
  demand = c(6300, 8600, 11800, 12300, 14000, 10600),
  
  # Capacity per plant group
  capacity = c(
    Coal = 7000,
    Natural_Gas = 3300,
    Geothermal = 800,
    Hydro = 2500,
    Oil_based = 1500,
    Solar = 2500,
    Wind = 400
  ),
  
  # Availability per plant group 
  availability = rbind(
    Coal = rep(1, 6),
    Natural_Gas = rep(1, 6),
    Geothermal = rep(1, 6),
    Hydro = rep(1, 6),
    Oil_based = rep(1, 6),
    Solar = c(0, 0.10, 0.60, 0.55, 0.08, 0),
    Wind = c(0.35, 0.30, 0.25, 0.25, 0.30, 0.35)
  ),
  
  # Emission rate per plant group
  emission = c(
    Coal = 0.95,
    Natural_Gas = 0.4,
    Geothermal = 0.1,
    Hydro = 0,
    Oil_based = 0.75,
    Solar = 0,
    Wind = 0
  )
)

generateVariables <- function(selectedPlants) {
  # Adds columns containing necessary variables based on selected plants
  # Format: <PlantName>_B<block#>
  
  varPlants <- c()
  varNames <- c()
  varBlocks <- c()
  
  for (plant in selectedPlants) {
    for (block in 1:6) {
      name <- paste0(plant, "_B", block)
      varNames <- c(varNames, name)
      varBlocks <- c(varBlocks, block)
    }
    varPlants <- c(varPlants, rep(plant, 6))
  }
  
  # Plant_B# - plant - block data frame
  variables <- data.frame(
    name = varNames,
    plant = varPlants, 
    block = varBlocks
  )
  
  return(variables)
}

generateConstraints <- function(selectedPlants, co2Enabled, co2Limit, plantData) {
  # Generate constraints in the form:
  # Constraint_Name - type - plant - block - = - constant
  
  # === INITIALIZE VECTORS NEEDED FOR CONSTRAINT LIST ===
  constNames = c() # Constraint names: eg. Demand_B1
  constType = c() # Type: eg. demand
  constPlants = c() # Plant involved: eg. Coal
  constBlocks = c() # Block involved: eg. 1
  constEquality = c() # Equality: eg. <=
  constRHS = c() # Right-hand side value
  
  # === ADD DEMAND CONSTRAINTS ===
  # Demand_B# - demand - plant - block - = - constant
  for (block in 1:6) {
    name <- paste0("Demand_B", block)
    constNames <- c(constNames, name)
    constType <- c(constType, "demand")
    constPlants <- c(constPlants, NA)
    constBlocks <- c(constBlocks, block)
    constEquality <- c(constEquality, ">=") 
    constRHS <- c(constRHS, plantData$demand[block]) 
  }
  
  # === ADD CAPACITY CONSTRAINTS FOR EVERY SELECTED PLANT ===
  # Capacity_Plant_B# - capacity - plant - block - = - constant
  for (plant in selectedPlants) {
    for (block in 1:6) {
      name <- paste0("Capacity_", plant, "_B", block)
      constNames <- c(constNames, name)
      constType <- c(constType, "capacity")
      constPlants <- c(constPlants, plant)
      constBlocks <- c(constBlocks, block)
      constEquality <- c(constEquality, "<=") 
      constRHS <- c(constRHS, plantData$capacity[plant] * plantData$availability[plant, block])   
    }
  }
  
  # === ADD COAL-RELATED CONSTRAINTS IF COAL IS SELECTED ===
  if ("Coal" %in% selectedPlants) {
    
    # COAL MINIMUM
    # Coal_Min_B# - coal_min - plant - block - = - constant
    for (block in 1:6) {
      name <- paste0("Coal_Min_B", block)
      constNames <- c(constNames, name)
      constBlocks <- c(constBlocks, block)
      constType <- c(constType, "coal_min")
      constPlants <- c(constPlants, "Coal")
      constEquality <- c(constEquality, ">=")
      constRHS <- c(constRHS, 0.40 * plantData$capacity["Coal"])
    }
    
    # COAL RAMPING
    # Ramp up: coal(t) - coal(t-1)
    # Coal_Ramp_Up_B# - coal_ramp_up - plant - block - = - constant
    for (block in 2:6) {
      name <- paste0("Coal_Ramp_Up_B", block) 
      constNames <- c(constNames, name)
      constBlocks <- c(constBlocks, block)
      constType <- c(constType, "coal_ramp_up")
      constPlants <- c(constPlants, "Coal")
      constEquality <- c(constEquality, "<=")
      constRHS <- c(constRHS, 1500)
    }
    # Ramp down: coal(t-1) - coal(t)
    # Coal_Ramp_Down_B# - coal_ramp_down - plant - block - = - constant
    for (block in 2:6) {
      name <- paste0("Coal_Ramp_Down_B", block) 
      constNames <- c(constNames, name)
      constBlocks <- c(constBlocks, block)
      constType <- c(constType, "coal_ramp_down")
      constPlants <- c(constPlants, "Coal")
      constEquality <- c(constEquality, "<=")
      constRHS <- c(constRHS, 1500)
    }
  }
  
  # === ADD HYDRO WATER CONSTRAINT IF HYDRO IS SELECTED ===
  # Hydro_Water - hydro_water - plant - block - = - constant
  if ("Hydro" %in% selectedPlants) {
    constNames <- c(constNames, "Hydro_Water")
    constType <- c(constType, "hydro_water")
    constPlants <- c(constPlants, "Hydro")
    constBlocks <- c(constBlocks, NA)
    constEquality <- c(constEquality, "<=")
    constRHS <- c(constRHS, 8000)
  }
  
  # === ADD CO2 CONSTRAINT IF CO2 IS ENABLED ===
  # CO2_Cap - co2 - plant - block - = - constant
  if (co2Enabled) {
    constNames <- c(constNames, "CO2_Cap")
    constType <- c(constType, "co2")
    constPlants <- c(constPlants, NA)
    constBlocks <- c(constBlocks, NA)
    constEquality <- c(constEquality, "<=")
    constRHS <- c(constRHS, co2Limit)
  }
  
  # === JOINS EVERYTHING INTO A DATAFRAME ===
  constraints <- data.frame(
    name = constNames,
    type = constType,
    plant = constPlants,
    block = constBlocks,
    equality = constEquality,
    rhs = constRHS
  )
  
  return(constraints)
}

buildMatrix <- function(variables, constraints, plantData) {
  num_of_variables <- nrow(variables)
  num_of_constraints <- nrow(constraints)
  mat = matrix(0, nrow = num_of_constraints, ncol = num_of_variables)
  
  # === COEFFICIENT MATRIX ===
  
  # Check every constraint
  for (i in 1:num_of_constraints) {
    
    # Get constraint information
    constType <- constraints$type[i]
    constPlant <- constraints$plant[i]
    constBlock <- constraints$block[i]
    
    # Get previous block for coal ramping constraints (if applicable)
    prevBlock <- constBlock-1
    
    # Check every variable
    for (j in 1:num_of_variables) {
      
      # Get variable information
      varPlant <- variables$plant[j]
      varBlock <- variables$block[j]
      
      # === BUILD DEMAND CONSTRAINT ROWS ===
      if (constType == "demand") {
        if (constBlock == varBlock) {
          mat[i,j] <- 1
        }
      }
      
      # === BUILD CAPACITY CONSTRAINT ROWS ===
      else if (constType == "capacity") {
        if ((constPlant == varPlant) && (constBlock == varBlock)) {
          mat[i,j] <- 1
        }
      }
      
      # === BUILD COAL MINIMUM CONSTRAINT ROWS ===
      else if (constType == "coal_min") {
        if ((varPlant == "Coal") && (constBlock == varBlock)) {
          mat[i,j] <- 1
        }
      }
      
      # === BUILD COAL RAMP CONSTRAINT ROWS ===
      # RAMP UP
      else if (constType == "coal_ramp_up") {
        if ((varPlant == "Coal")) {
          if (varBlock == constBlock) {
            mat[i,j] = 1
          } else if (varBlock == prevBlock) {
            mat[i,j] = -1
          }
        }
      }
      # RAMP DOWN
      else if (constType == "coal_ramp_down") {
        if (varPlant == "Coal") {
          if (varBlock == constBlock) {
            mat[i,j] = -1
          } else if (varBlock == prevBlock) {
            mat[i,j] = 1
          }
        }
      }
      
      # === BUILD HYDRO WATER CONSTRAINT ROW ===
      else if (constType == "hydro_water") {
        if (varPlant == "Hydro") {
          mat[i,j] = 4
        }
      }
      
      # === BUILD CO2 CAP CONSTRAINT ROW ===
      else if (constType == "co2") {
        mat[i,j] = 4 * plantData$emission[varPlant]
      }
      
    }
    
  }
  
  # === OBJECTIVE ROW ===
  objective = c()
  
  for (i in 1:num_of_variables) {
    varPlant <- variables$plant[i]
    varBlock <- variables$block[i]
    objective <- c(objective, 4 * plantData$operating_cost[varPlant, varBlock])
  }
  
  # === RHS ===
  rhs <- constraints$rhs
  
  primalData <- list(
    mat = mat,
    objective = objective,
    rhs = rhs,
    variables = variables,
    constraints = constraints
  )
  
  return(primalData)
}

formDual <- function(primalData, t_mat) {
  # Matrix
  dualMat <- t_mat
  
  # Objective
  dualObj <- primalData$rhs
  
  # Flip variables with "<=" sign
  for (i in 1:length(primalData$constraints$equality)) {
    if (primalData$constraints$equality[i] == "<=") {
      dualMat[,i] <- dualMat[,i] * -1
      dualObj[i] <- dualObj[i] * -1
    }  
  }
  
  # Right-hand side
  dualRHS <- primalData$objective
  
  # Variables
  varNames <- c()
  # Creates variable names in the format s<number>
  for (i in 1:nrow(primalData$constraints)) {
    varNames <- c(varNames, paste0("s",i))
  }
  # Stores dual problem variables and the constraint it corresponds to
  dualVars <- list(name = varNames, const = primalData$constraints)
  
  # Slack variables
  dualSlacks <- primalData$variables
  
  # Creates a list of dual form data
  dualData <- list(
    mat = dualMat,
    objective = dualObj,
    rhs = dualRHS,
    variables = dualVars,
    slacks = dualSlacks
  )
  
  return(dualData)
}

basicSolution <- function(tableau) {
  totalRows <- nrow(tableau)
  totalCols <- ncol(tableau)
  values <- rep(0, totalCols - 1)
  
  # Checks if the column is basic except for the last column (solution column)
  for (j in 1:(totalCols-1)) {
    basicRow <- 0
    isBasic <- TRUE
    for (i in 1:totalRows) {
      # If an element is 1 in the column
      if (abs(tableau[i,j] - 1) < 1e-8) { # Checks if there is a basicRow yet
        if (basicRow == 0) {
          basicRow = i
        } else { # Otherwise, declares it as a non-basic column
          isBasic <- FALSE
        }
      } else if (abs(tableau[i,j]) >= 1e-8) { # If an element is not 0 or 1, declares column as non-basic
        isBasic <- FALSE
      } 
    }
    
    # If column is basic, sets the solution for the variable as the corresponding element at the constant column
    if (isBasic == TRUE && basicRow != 0) {
      values[j] <- tableau[basicRow,totalCols]
    }
  }
  
  return(values)
}

buildTableau <- function(dualData) {
  numOfVariables <- length(dualData$variables$name)
  numOfSlacks <- nrow(dualData$slacks)
  
  # Initialize matrix
  nrows <- numOfSlacks + 1
  ncols <- numOfVariables + numOfSlacks + 2
  tableau <- matrix(0, nrow=nrows, ncol=ncols)
  
  # Add the coefficient matrix from the dual problem data to the tableau
  tableau[1:numOfSlacks, 1:numOfVariables] <- dualData$mat
  
  # Add the rhs from the dual problem data to the tableau
  tableau[,ncols] <- c(dualData$rhs,0) # Add extra 0 to meet required length
  
  # Add the objective from the dual problem data to the tableau
  tableau[nrows,] <- c(dualData$objective,rep(0,numOfSlacks+2)) # Add extra 0s to meet required length
  
  tableau[nrows,] <- tableau[nrows,] * -1 # Multiply last row by -1
  
  tableau[nrows, ncols - 1] <- 1 # Add 1 at the last row at the Z column
  
  # Add identity matrix for slack variables
  for (i in 1:numOfSlacks) {
    tableau[i, numOfVariables+i] <- 1
  }
  
  tableauData <- list(
    tableau = tableau,
    variables = dualData$variables,
    slacks = dualData$slacks
  )
  
  return(tableauData)
}

simplex <- function(tableauData) {
  tableau <- tableauData$tableau
  
  numOfVariables <- length(tableauData$variables$name)
  numOfConstraints <- nrow(tableauData$slacks)
  
  totalRows <- nrow(tableau)
  totalCols <- ncol(tableau)
  
  numOfIterations <- 0
  isFeasible <- TRUE
  reachMaxIters <- FALSE
  
  # Stores the tableau stetes after each iteration
  # A list item contains: iteration number, tableau, pivot row, and pivot column
  tableauPerIter <- list()
  
  
  while (TRUE) {
    # === FINDS PIVOT COLUMN ===
    # Iterates through the last row and finds the negative number with the highest absolute value
    pivotCol <- 0
    minValue <- 0
    for (j in 1:(totalCols-1)) {
      if (tableau[totalRows, j] < minValue) {
        pivotCol <- j
        minValue <- tableau[totalRows, j]
      }
    }
    
    # === STOPPING CONDITION ===
    # Breaks if no negative objective coefficient is found
    # Adds current iteration tableau to the list
    if (pivotCol == 0) {
      tableauPerIter[[length(tableauPerIter) + 1]] <- list(
        iteration = numOfIterations,
        tableau = tableau,
        pivotRow = NA,
        pivotCol = NA
      )
      break
    }
    
    # === FINDS THE PIVOT ROW ===
    pivotRow <- 0
    minRatio <- Inf
    # Iterates through the last column and calculates the ratio of each using the formula:
    # ratio = value at the last column/corresponding value at the pivot column
    # Then, compares every ratio to find the minimum
    for (i in 1:numOfConstraints) {
      if (tableau[i,pivotCol] > 0) { # Prevents division by 0 or negative
        ratio <- tableau[i, totalCols]/tableau[i, pivotCol] # Calculates current ratio
        if (ratio < minRatio) { # Compares with stored ratio
          pivotRow <- i
          minRatio <- ratio
        }
      }
    }
    
    # === INFEASIBLE CASE ===
    # Breaks if no pivot row found
    # Adds current iteration tableau to the list
    if (pivotRow == 0) {
      isFeasible <- FALSE
      tableauPerIter[[length(tableauPerIter) + 1]] <- list(
        iteration = numOfIterations,
        tableau = tableau,
        pivotRow = NA,
        pivotCol = pivotCol
      )
      break
    }
    
    # === SAFETY LIMIT ===
    # Prevents an endless loop (stops at 1000 iterations)
    if (numOfIterations >= 1000) {
      isFeasible <- FALSE
      reachMaxIters <- TRUE
      tableauPerIter[[length(tableauPerIter) + 1]] <- list(
        iteration = numOfIterations, tableau = tableau,
        pivotRow = NA, pivotCol = NA
      )
      break
    }
    
    # === STORE THE CURRENT TABLEAU (before updating pivots) ===
    tableauPerIter[[length(tableauPerIter) + 1]] <- list(
      iteration = numOfIterations, 
      tableau = tableau,
      pivotRow = pivotRow, 
      pivotCol = pivotCol
    )
    
    # === GET PIVOT ELEMENT ===
    pivotElement <- tableau[pivotRow, pivotCol]
    
    # === NORMALIZES PIVOT ROW ===
    tableau[pivotRow, ] <- tableau[pivotRow, ]/pivotElement
    
    # === ELIMINATES OTHER PIVOT ELEMENTS ===
    for (i in 1:totalRows) {
      if (i != pivotRow) {
        # Gets multiplier
        multiplier <- tableau[i,pivotCol]
        
        # Multiplies the entire pivot row with the multiplier and substracts it from current row
         tableau[i,] <- tableau[i,]-(multiplier*tableau[pivotRow,])
      }
    }
    
    # === UPDATE ITERATION COUNTER ===
    numOfIterations <- numOfIterations + 1
  }
  
  # === BUILD THE GENERAL RESULT LIST  ===
  results <- list(
    feasibility = isFeasible,
    numOfIterations = numOfIterations,
    tableau = tableau,
    tableauPerIter = tableauPerIter,
    sNames = tableauData$variables$name,
    xNames = tableauData$slacks$name,
    reachMaxIters = reachMaxIters
  )
  
  
  # === CHECK IF FEASIBLE === 
  # Adds solutions if feasible
  if (isFeasible) {
    # === EXTRACT SOLUTION FOR UNKNOWNS ===
    unknownValues <- tableau[totalRows,(numOfVariables+1):(totalCols-2)]
    
    # === CREATES SOLUTION DATA FRAME FOR UNKNOWNS ==
    results$unknowns <- data.frame(
      variable = tableauData$slacks$name,
      plant = tableauData$slacks$plant,
      block = tableauData$slacks$block,
      value = c(unknownValues)
    )
    
    # === EXTRACT SOLUTION FOR PRICES ===
    # Variables for shadow prices are s1 to s6 which belong to the 1st 6 columns
    priceValues <- basicSolution(tableau)[1:6]
    
    
    # === CREATES SOLUTION DATA FRAME FOR UNKNOWNS ==
    results$price <- data.frame(
      variable = tableauData$variables$name[1:6],
      block = tableauData$variables$const$block[1:6],
      value = priceValues/4 
    )
    
    # === MINIMUM COST ===
    results$minCost <- tableau[totalRows, totalCols]
  }
  
  results$numUnknowns <- numOfConstraints 
  results$numConstraints <- numOfVariables
  
  # Returns list
  return(results)
}

minimize <- function(selectedPlants, co2Enabled, co2Limit, plantData) {
  # Generate variables
  variables <- generateVariables(selectedPlants)
  # Generate constraints
  constraints <- generateConstraints(selectedPlants, co2Enabled, co2Limit, plantData)
  # Builc matrix (without slack variables)
  primalData <- buildMatrix(variables, constraints, plantData)
  # Transpose matrix
  t_mat <- t(primalData$mat)
  # Form dual problem
  dualData <- formDual(primalData, t_mat)
  # Build tableau to be used in Simplex Method
  tableau <- buildTableau(dualData)
  # Perform Simplex Method on the tableau
  results <- simplex(tableau)
  
  return(results)
}
