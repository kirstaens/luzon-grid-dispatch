source("minimizer.R")

# ===== LIBRARIES =====
library(shiny)
library(bslib) # Provides input_switch()


# ===== PLANT DATA ======

plantInfo <- list(
  Coal = c("Coal", "Cheap but slow: cannot change output
quickly or run below 40% of capacity"),
  Natural_Gas = c("Natural Gas", "Costs more than coal, but flexible"),
  Geothermal = c("Geothermal", "Cheap and steady"),
  Hydro = c("Hydro", "Very cheap, but the dams hold only so much
water per day"),
  Oil_based = c("Oil-based", "Most expensive; runs only when nothing
cheaper is left"),
  Solar = c("Solar", "Produces only when the sun is up"),
  Wind = c("Wind", "Produces only when the wind blows")
)


# ===== HELPER FUNCTIONS ======

# Used for grouping the plant group name (heading) and description for layouting
labelGenerator <- function(lst) {
  tagList(
    tags$strong(lst[1], class="choice-heading"),
    tags$strong(lst[2], class="choice-desc")
  )
}

# Applies the labelGenerator function for all items in plantInfo
choiceLabels = lapply(plantInfo, labelGenerator)

# Creates summary card
summaryCard <- function(label, value) {
  div(
    class = "metric-card",
    div(class = "metric-label", label),
    div(class = "metric-value", value)
  )
}

# Placeholder text that shows when minimize hasn't been clicked or during the first run
placeholder <- function() {
  div(class = "placeholder",
      "Choose plant groups on the left, then click Minimize.")
}

# Builds unknown table for tab 1
buildUnknownsTable <- function(unknown) {
  # seq(): generates numbers from 1 with a step of 6 until unknown's number of rows (1, 7, 13, 19)
  # These are the indeces of the 1st instance of a plant group which is stored in plants
  plants <- unknown$plant[seq(1, nrow(unknown), by = 6)]
  
  # Fetches the corresponding heading in plantInfo list indexed at 1 and adds it to the vector
  plantNames <- c()
  for (p in plants) {
    plantNames <- c(plantNames, plantInfo[[p]][1])
  }
  
  # Columns: blocks 1-6
  # Rows: plant groups
  # Fills the matrix by row where the cell values are from the values list from the unknown data frame, the first 6 values corresponds to the Coal plant group and so on and so forth
  values <- matrix(unknown$value, ncol = 6, byrow = TRUE)
  
  # Table with row names as plant group names, columns as timeblocks, and content as values
  out <- data.frame(plantNames, values)
  colnames(out) <- c("", paste0("B", 1:6))
  
  return(out)
}

pivotNote <- function(h, res) {
  # Fetches all column names (slack variables + x variables)
  allNames <- c(res$sNames, res$xNames)
  
  if (!is.na(h$pivotRow)) {
    paste0("Pivot: row ", h$pivotRow, ", column ", allNames[h$pivotCol])
  } else if (!is.na(h$pivotCol)) {
    paste0("No valid pivot row in column ", allNames[h$pivotCol], ", so the problem is infeasible")
  } else if (res$feasibility) {
    "No negative entries remain in the bottom row: optimal."
  } else {
    "Iteration limit reached."
  }
}

# Formats numbers with until 4 decimal digits
formatValue <- function(x) {
  v <- round(x, 4)
  v[v == 0] <- 0 # Turns -0 into 0 
  # format sets it as a fixed point decimal, digits sets it to 4 decimal digits
  formatC(v, format = "f", digits = 4)
}

# Formats numbers with until 2 decimal digits
formatMoney <- function(x) {
  v <- round(x, 2)
  # format sets it as a fixed point decimal, digits sets it to 2 decimal digits, and divides every 3 numbers by ","
  formatC(v, format = "f", digits = 2, big.mark = ",")
}

# Builds the HTML a tableau for styling purposes
tableauHTML <- function(tableau, sNames, xNames, rowLabels, pivotRow = NA, pivotCol = NA) {
  totalRows <- nrow(tableau)
  totalCols <- ncol(tableau)
  
  # Formats every cell value
  txt <- matrix(formatValue(as.vector(tableau)), nrow = totalRows)
  
  # Checks if the tableau is infeasible
  isInfeasible <- is.na(pivotRow) && !is.na(pivotCol)
  
  # Creates header row with the 1st column as blank
  # This produces <th></th>, <th>S1</th> and so on
  headers <- c("", sNames, xNames, "Z", "Solution")
  headCells <- paste0("<th>", headers, "</th>") # Vector of <th>...</th>
  
  # Runs only if a pivot column exists
  if (!is.na(pivotCol)) {
    headClass <- "pivot-label" # Applies pivot styling to that one header cell
    if (isInfeasible) {
      headClass <- "infeasible-label" 
    }
    # Modifies the corresponding cell in the headCells vector (1 is added to the pivot column as the tableau has an extra column for the row labels so column i in the display is column i+1 in tableau)
    headCells[pivotCol + 1] <- paste0("<th class='", headClass, "'>", headers[pivotCol + 1], "</th>")
  }
  
  # Wraps all header cells into 1 string and wraps them in a table row
  headHTML <- paste0("<tr>", paste0(headCells, collapse = ""), "</tr>")
  
  # Row labels with Z for the objective row
  rowLabels <- c(rowLabels, "Z")
  
  # Body rows
  bodyRows <- c()
  
  for (i in 1:totalRows) {
    # Every cell in a non-pivot row gets an empty styleclass
    cellClass <- rep("", totalCols)
    
    # If a pivot row exists and is equal to the current row, every cell in that row receives the pivot-cell style
    if (!is.na(pivotRow) && i == pivotRow) {
      cellClass[] <- "pivot-cell"
    }
  
    # For the rest of the rows that aren't pivot rows
    if (!is.na(pivotCol)) {
      # If the column in that cell is a:
      if (isInfeasible) {
        # 1. Infeasible column: that cell gets infeasible styling
        cellClass[pivotCol] <- "infeasible-col"
      } else if (i == pivotRow) {
        # 2. Pivot element: that cell gets pivot-element styling
        cellClass[pivotCol] <- "pivot-element"
      } else {
        # 3. Pivot column: that cell gets pivot-cell styling
        cellClass[pivotCol] <- "pivot-cell"
      }
    }
    
    # Opening tag of each cell, with its class if it has one
    cellHTML <- character(totalCols) # Empty character vector
    for (j in 1:totalCols) {
      if (cellClass[j] == "") {
        cellHTML[j] <- paste0("<td>", txt[i, j], "</td>")
      } else {
        cellHTML[j] <- paste0("<td class='", cellClass[j], "'>", txt[i, j], "</td>")
      }
    }
    
    # Highlights the row label of the pivot row, else sets style to default row-label
    labelClass <- "row-label"
    if (!is.na(pivotRow) && i == pivotRow) {
      labelClass <- "pivot-label"
    } 
    
    # If the current row is not the objective row, sets class to empty, else, sets it to z-row
    rowClass <- ""
    if (i == totalRows) {
      rowClass <- " class='z-row'"
    }
    
    # Builds one row
    rowHTML <- paste0("<tr", rowClass, ">
              <th class='", labelClass, "'>", rowLabels[i], "</th>", # Row label
              paste0(cellHTML, collapse = ""), # Row cells 
              "</tr>") # Wrapped in a row
    
    # Appends row to the body rows
    bodyRows <- c(bodyRows, rowHTML)
  }   
  
  # Places table header in <thead> and all the rows in <tbody>
  paste0("<table class='tableau'><thead>", headHTML, "</thead><tbody>", paste0(bodyRows, collapse = ""), "</tbody></table>")
}

# Builds the HTML of the basic solution
basicSolutionHTML <- function(tableau, sNames, xNames) {
  
  # Basic solution of every column except Solution (S, unknowns, and Z)
  values <- basicSolution(tableau)
  
  # Creates header row with the 1st column as blank
  # This produces <th></th>, <th>S1</th> and so on
  headers <- c("", sNames, xNames, "Z")
  headHTML <- paste0("<tr>", paste0("<th>", headers, "</th>", collapse = ""), "</tr>")
  
  bodyRow <- paste0("<tr>
    <th class='row-label'>Basic Solution</th>", # Row label
    paste0("<td>", formatValue(values), "</td>", collapse = ""), # Row values
    "</tr>" # Wraps in 1 table row
  )
  
  # Places table header in <thead> and the row in <tbody>
  paste0("<table class='tableau'><thead>", headHTML, "</thead><tbody>",bodyRow, "</tbody></table>")
}

# Generates a tableau followed by its basic solution table
# scrollable = TRUE gives the tableau its own vertical scroll box.
tableauBlock <- function(h, res, rowLabels, scrollable = TRUE) {
  
  # Adds scroller to the tableau
  scrollClass <- "tableau-scroll tall"
  if (!scrollable) {
     scrollClass <- "tableau-scroll"
  }
  
  tagList(
    # Tableau
    div(
      class = scrollClass,
      HTML(tableauHTML(h$tableau, res$sNames, res$xNames,
                       rowLabels = rowLabels,
                       pivotRow = h$pivotRow,
                       pivotCol = h$pivotCol))
    ),
    # Sectiton title
    h5(class = "section-title", "Basic Solution"),
    # Basic solution
    div(
      class = "tableau-scroll",
      HTML(basicSolutionHTML(h$tableau, res$sNames, res$xNames))
    )
  )
}

# Generates heading, pivot note, tableau, and basic solution
iterationBlock <- function(tableauPerIter, res, rowLabels = allNames) {
  heading <- paste("Iteration", tableauPerIter$iteration)
  
  tagList(
    h5(heading),
    p(class = "pivot-note", pivotNote(tableauPerIter, res)),
    tableauBlock(tableauPerIter, res, rowLabels = res$xNames)
  )
}

# ===== UI GENERATOR =====

ui <- fluidPage(
  # Links css stylesheet
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css")
  ),
  
  sidebarLayout( # Creates 2 column layout
    
    # LEFT COLUMN
    sidebarPanel(
      width = 3,
      
      # Plant group checkboxes
      div(class="plant-groups",
          checkboxGroupInput("plants", "PLANT GROUPS",
             # Removes name of the list items and uses the grouped plant group heading 
             # and description as the text seen by the user beside the checkbox
             choiceNames = unname(choiceLabels), 
             # Uses the names of the plantInfo list items as the value of each chebox
             choiceValues = names(choiceLabels),
             # Sets nothing as selected upon running the program
             selected = NULL
          )
      ),
      
      # Select all plant groups button
      actionButton(
        inputId = "select_all",
        label = "Select All",
        class = "select-all-btn"
      ),
      
      # Reset plant group selection button
      actionButton(
        inputId = "reset",
        label = "Reset",
        class = "reset-btn"
      ),

      # Toggle for co2 cap
      div(class="co2-toggle",input_switch("co2_on", "LIMIT CO2", value = FALSE)),
      
      # Field for co2 cap that is only made available if co2 cap is on
      conditionalPanel(
      condition = "input.co2_on",
      div(class="co2-limit",
          numericInput(
            inputId = "co2_limit",
            label = "CO2 CAPACITY",
            value = 165000,
            min = 0,
            step = 1000
          )
        )
      ),
      
      # Minimize button
      actionButton(
        inputId = "minimize",
        label = "Minimize",
        class = "minimize-btn"
      )
      
    ),
    
    # RIGHT COLUMN
    mainPanel(
      
      # Title (wrapped for styling, same applies for other components)
      div(class="title", titlePanel("Luzon Grid Dispatch and Price Simulator")),
      
      tabsetPanel(
        # TAB 1: Minimized cost, number of iterations, number of unknowns, number of constraints, unknowns, prices
        tabPanel("Minimization Results", br(), uiOutput("resultsUI")),
        
        # TAB 2: Simplex tableau
        tabPanel("Simplex Tableau", br(), uiOutput("iterationsUI"))
      )
    )
  )
)


# === SERVER ===
server <- function(input, output, session) {
  
  # SELECT ALL BUTTON HANDLING
  observeEvent(input$select_all, {
    # Selects every plant group
    updateCheckboxGroupInput(session, "plants", selected = names(plantInfo))
  })
  
  # RESET BUTTON HANDLING
  observeEvent(input$reset, {
    # Unselects every plant group
    updateCheckboxGroupInput(session, "plants", selected = character(0))
  })
  
  # MINIMIZE BUTTON HANDLING
  # 3 STATUSES: Invalid, Optimal, Infeasible
  minBtnHandler <- eventReactive(input$minimize, {
    
    # === INVALID ===
    # Returns a list of status and error message
    
    # ERROR HANDLING: If the 'plants' (plant group checkboxes) input's length is 0, no plant was selected and throws an error
    if (length(input$plants) == 0) {
      return(list(
        status = "invalid",
        errorMsg = "Please select a plant group."
      ))
    }
    
    # Checks if co2 cap is on or off
    co2On <- FALSE
    if (input$co2_on) {
      co2On <- TRUE
    }
    
    # Initially sets co2Limit to 0
    co2Limit <- 0
    
    # ERROR HANDLING: If co2 cap is on but co2 limit is null, 0, or negative, throws an error 
    if (co2On) {
      co2Limit <- input$co2_limit
      if (is.null(co2Limit) || is.na(co2Limit) || co2Limit <= 0) {
        return(list(
          status = "invalid",
          errorMsg = "Please enter a positive CO2 cap value."
        ))
      }
    }
    
    # If no errors has been found,
    minimizeResult <- minimize(
      selectedPlants = input$plants,
      co2Enabled = co2On,
      co2Limit = co2Limit,
      plantData = plantData
    )
    
    # === OPTIMAL AND INFEASIBLE ===
    # Returns status and results from minimizer
    
    minimizeResult$status <- "optimal"
    if (!minimizeResult$feasibility) {
      minimizeResult$status <- "infeasible"
    }
    
    return(minimizeResult)
  })
  
  # === TAB 1: MINIMIZATION RESULTS ===
  output$resultsUI <- renderUI({
    
    # If minimize wasn't clicked
    if (input$minimize == 0) {
      return(placeholder())
    }
    
    # Else, calls the minimize button handler
    res <- minBtnHandler()
    
    # INVALID STATUS: Shows error message
    if (res$status == "invalid") {
      # Circular box containing error message
      return(div(class = "invalid-status", res$errorMsg))
    }
    
    # INFEASIBLE STATUS: 
    if (res$status == "infeasible") {
      return(div(
        class = "results-infeasible",
        # Circular box containing "Infeasible"
        div(class = "infeasible-status", "Infeasible"),
        # Summary cards
        div(
          class = "sum-card-row",
          summaryCard("Number of iterations", res$numOfIterations),
          summaryCard("Number of unknowns", res$numUnknowns),
          summaryCard("Number of constraints", res$numConstraints)
        )
      ))
    }
    
    # OPTIMAL STATUS:
    tagList(
      div(
        class = "results-optimal",
        # Circular box containing "Optimal"
        div(class = "optimal-status", "Optimal"),
        # Summary cards
        div(
          class = "sum-card-row",
          summaryCard("Total minimum cost, Z (₱)", formatMoney(res$minCost)),
          summaryCard("Number of iterations", res$numOfIterations),
          summaryCard("Number of unknowns", res$numUnknowns),
          summaryCard("Number of constraints", res$numConstraints)
        )
      ),
      
      # Unknowns table
      div(class = "section-title", "Output of each plant group, x (MW)"),
      div(class = "table-scroll", tableOutput("unknownsTable")),
      
      # Shadow prices table
      div(class = "section-title", "Price of electricity per block (₱)"),
      div(class = "table-scroll", tableOutput("priceTable"))
    )
  })
  
  # GENERATES TABLE OF UNKNOWNS
  output$unknownsTable <- renderTable({
    res <- minBtnHandler()
  
    # Fetches the unknown data frame generated from minimizer and builds table
    buildUnknownsTable(res$unknowns)
  }, rownames = FALSE, align = "lrrrrrr", width = "100%", striped = TRUE)
  
  # GENERATES SHADOW PRICE TABLE
  output$priceTable <- renderTable({
    res <- minBtnHandler()
    out <- data.frame(t(round(res$price$value, 2)))
    colnames(out) <- paste0("B", res$price$block)
    out
  }, rownames = FALSE, width = "100%", striped = TRUE)
  
  # TAB 2: SIMPLEX ITERATIONS
  output$iterationsUI <- renderUI({
    # If minimize wasn't clicked
    if (input$minimize == 0) {
      return(placeholder())
    }
    
    # Else, calls the minimize button handler
    res <- minBtnHandler()
    
    # INVALID STATUS: Shows error message
    if (res$status == "invalid") {
      # Circular box containing error message
      return(div(class = "invalid-status", res$errorMsg))
    }
    
    n <- length(res$tableauPerIter)
    
    # Dropdown labels: "Iteration 0, "Iteration 1", ..., "Iteration N"
    # sapply returns a vector of the iteration numbers in each item in res$tableauPerIter and pastes it to Iteration
    labels <- paste("Iteration", sapply(res$tableauPerIter, function(h) h$iteration))
    
    # seq_len(n) creates numbers 1 to n and setNames sets them as the value of choices
    choices <- setNames(seq_len(n), labels)
    
    # Creates dropdown
    tagList(
      div(
        class = "iteration-select",
        selectInput("iter_select", "ITERATION",
                    choices = choices, selected = 1,
                    selectize = FALSE, width = "260px")
      ),
      uiOutput("iterationView")
    )
  })
  
  # Shows only the iteration chosen in the dropdown
  output$iterationView <- renderUI({
    # Calls the minimize button handler
    res <- minBtnHandler()
    
    # Requires non-invalid status and iter_select input
    req(res$status != "invalid", input$iter_select)
    
    # Fetches the value of user choice
    k <- as.integer(input$iter_select)
    
    # Creates section title + note + tableau + basic solution per iteration
    # Extra argument res is added
    div(class = "iterations-scroll", iterationBlock(res$tableauPerIter[[k]], res))
  })

}

shinyApp(ui, server)
