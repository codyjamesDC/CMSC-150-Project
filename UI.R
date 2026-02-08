library(shiny)
library(bslib)
library(DT)
library(shinyjs)
library(htmltools)

# === Load Logic Files ===
source("ProjectSpecs.R")
source("Simplex.R")
source("Tableau.R")
source("Solution.R")

# === Custom Theme Definition (Nature / Ghibli) ===
nature_theme = bs_theme(
  bg = "#fdfbf7",
  fg = "#4a4a4a",
  primary = "#6a8a73",
  secondary = "#d9a066",
  base_font = font_google("Lato"),
  heading_font = font_google("Comfortaa"),
  code_font = font_google("Fira Code")
)

# === UI Definition ===
ui = fluidPage(
  useShinyjs(),
  theme = nature_theme,
  
  tags$head(
    tags$style(HTML("
    /* Background Image */
    body { 
      background-image: url('background.jpg'); 
      background-size: cover; 
      background-repeat: no-repeat; 
      background-attachment: fixed;
      background-position: center;
    }

    /* Card Styling */
    .card { border: none; border-radius: 20px; box-shadow: 0 8px 30px rgba(0,0,0,0.05); transition: transform 0.2s; }
    .card:hover { transform: translateY(-2px); }
    .card-header { background-color: #6a8a73; color: white; border-radius: 20px 20px 0 0 !important; font-weight: bold; letter-spacing: 1px; }

    /* Buttons */
    .btn-primary { background-color: #6a8a73; border: none; border-radius: 25px; padding: 10px 30px; font-weight: bold; box-shadow: 0 4px #4a6352; }
    .btn-primary:active { box-shadow: 0 1px #4a6352; transform: translateY(3px); }
    .btn-outline-secondary { border-radius: 20px; border: 2px solid #d9a066; color: #d9a066; font-weight: bold; }
    .btn-outline-secondary:hover { background-color: #d9a066; color: white; }
    .btn-outline-danger { border-radius: 20px; border: 2px solid #ef5350; color: #ef5350; font-weight: bold; }

    /* Tables */
    .matrix-container { overflow-x: auto; border: 1px solid #eee; border-radius: 10px; margin-top: 10px; }
    table.dataTable { border-collapse: separate; border-spacing: 0; }
    table.dataTable thead th { background-color: #f4f1ea; border-bottom: 2px solid #d9a066; color: #555; }

    /* Iteration Cards */
    .iter-card { background: white; padding: 12px; border-radius: 10px; margin-bottom: 25px; border-left: 6px solid #d9a066; box-shadow: 0 4px 15px rgba(0,0,0,0.05); }
    .iter-card .card-header { border-radius: 8px; padding: 10px; background: #f5f5f5; color: #333; margin-bottom: 6px; }
    
    /* Iteration content styling for visibility */
    .card-body h6 {
      background-color: rgba(255, 255, 255, 0.95);
      padding: 8px 12px;
      border-radius: 8px;
      color: #4a4a4a;
      font-weight: bold;
      margin-top: 15px;
      margin-bottom: 10px;
      display: inline-block;
    }
    
    .card-body .dataTables_info {
      background-color: rgba(255, 255, 255, 0.9);
      padding: 5px 10px;
      border-radius: 5px;
      color: #4a4a4a !important;
    }

    .sol-badge { background-color: #e8f5e9; color: #2e7d32; padding: 5px 10px; border-radius: 10px; font-size: 0.9em; font-weight: bold; }

    /* Checkbox List Styling */
    .shiny-options-group { display: grid; grid-template-columns: repeat(auto-fill, minmax(250px, 1fr)); gap: 10px; }
    .checkbox label { background: white; padding: 10px 15px; border-radius: 10px; border: 1px solid #eee; width: 100%; transition: 0.2s; cursor: pointer; }
    .checkbox label:hover { background: #f9fdfa; border-color: #6a8a73; }
    .checkbox input:checked + span { color: #6a8a73; font-weight: bold; }
    
    /* Tab Pills Styling */
    .nav-pills .nav-link { 
      background-color: white; 
      color: #6a8a73; 
      border: 2px solid #6a8a73;
      border-radius: 20px;
      font-weight: bold;
      margin-right: 10px;
      transition: all 0.3s ease;
    }
    .nav-pills .nav-link:hover { 
      background-color: #f0f5f1; 
    }
    .nav-pills .nav-link.active { 
      background-color: #6a8a73 !important; 
      color: white !important;
      border-color: #6a8a73;
    }
    
    /* Journey Log Description Text */
    .journey-desc {
      background-color: rgba(255, 255, 255, 0.9);
      padding: 12px 20px;
      border-radius: 10px;
      color: #4a4a4a;
      display: inline-block;
    }
  "))
  ),
  
  div(style = "text-align: center; padding: 40px 0 20px 0;",
      h1(icon("leaf"), "Greenvale Spirit Mitigation Project", 
         style="color: #FFFFFF; font-weight: 900; letter-spacing: -1px; text-shadow: 2px 2px 4px rgba(0,0,0,0.3);"),
      p("Curating the optimal balance between nature and industry.", 
        style="font-style: italic; color: #FFFFFF; text-shadow: 1px 1px 2px rgba(0,0,0,0.3); font-size: 1.1em;")
  ),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      style = "background-color: transparent; border: none; box-shadow: none;",
      
      div(class = "card",
          div(class = "card-header", icon("mountain"), " Pollutant Targets (Fixed)"),
          div(class = "card-body", style="background: white; border-radius: 0 0 20px 20px;",
              p("Minimum reduction required (tons):", style="font-size:0.85em; color:#666;"),
              tableOutput("target_display_table")
          )
      ),
      br(),
      div(class = "alert alert-info", style="border-radius: 15px; border:none; background-color: #e0f2f1; color: #00695c;",
          icon("info-circle"), strong(" Tip:"), br(),
          "Select all projects if unsure. The engine will find the cheapest valid subset."
      )
    ),
    
    mainPanel(
      width = 9,
      
      div(class = "card",
          div(class = "card-header", icon("clipboard-check"), " 1. Select Mitigation Projects"),
          div(class = "card-body", style="background: white; border-radius: 0 0 20px 20px; padding: 25px;",
              
              div(style="display: flex; gap: 10px; margin-bottom: 15px;",
                  actionButton("btn_all", "Select All", icon = icon("check-double"), class = "btn-outline-secondary"),
                  actionButton("btn_reset", "Clear Selection", icon = icon("eraser"), class = "btn-outline-danger")
              ),
              
              div(style = "max-height: 400px; overflow-y: auto; padding: 5px;",
                  checkboxGroupInput("projects", label = NULL,
                                     choices = setNames(1:30, rownames(pollutantReduction())),
                                     selected = NULL,
                                     width = "100%")
              )
          )
      ),
      
      br(),
      
      div(style = "text-align: center; margin: 30px 0; display: flex; justify-content: center; gap: 15px; align-items: center;",
          actionButton("run_opt", " Compute Optimal Plan", icon = icon("magic"), class = "btn-primary btn-lg", style = "flex: 1; max-width: 400px;"),
          actionButton("reset_all", " Reset App", icon = icon("rotate-left"), class = "btn-outline-danger", style = "height: 50px;")
      )
    )
  ),
  
  # Results area - full width below the sidebar layout
  shinyjs::hidden(
    div(id = "results_area", style = "margin-top: 30px; padding: 0 15px;",
        uiOutput("results_container")
    )
  )
)

# ===Server Logic ===
server = function(input, output, session) {
  
  # 1. Fixed Targets Display
  output$target_display_table = renderTable({
    targets = targetPollutants()
    names = c("CO2", "NO", "SO2", "PM2.5", "CH4", "VOC", "CO", "NH3", "BC", "N2O")
    data.frame(Pollutant = names, Target = targets)
  }, striped = TRUE, hover = TRUE, width = "100%")
  
  # 2. Buttons
  observeEvent(input$btn_all, {
    updateCheckboxGroupInput(session, "projects", selected = as.character(1:30))
  })
  
  observeEvent(input$btn_reset, {
    updateCheckboxGroupInput(session, "projects", selected = character(0))
  })
  
  # 3. Logic
  results = reactiveValues(data = NULL, triggered = FALSE, chosen = NULL, costProject = NULL, constraints = NULL)
  
  observeEvent(input$run_opt, {
    # Check if any projects are selected
    if(is.null(input$projects) || length(input$projects) == 0) {
      showNotification(
        "Please select at least one mitigation project before computing.",
        type = "error",
        duration = 5
      )
      return()
    }
    
    withProgress(message = 'Harmonizing Data...', value = 0, {
      
      chosen = sort(as.integer(input$projects))
      targets = targetPollutants()
      
      incProgress(0.25, detail = "Constructing Tableau...")
      
      costProject = mitigationProjectCost(chosen)
      
      # Ensure constraints is always a matrix
      raw_constraints = getConstraints(chosen)
      if(is.vector(raw_constraints)){
        constraints = matrix(raw_constraints, nrow = 1)
        rownames(constraints) = rownames(pollutantReduction())[chosen]
        colnames(constraints) = colnames(pollutantReduction())
      } else {
        constraints = raw_constraints
      }
      
      table = initialTableau(costProject, constraints, targets)
      
      incProgress(0.55, detail = "Running Simplex Algorithm...")
      sim_result = simplex(table)
      
      incProgress(0.9, detail = "Finalizing Report...")
      
      results$data = sim_result
      results$chosen = chosen
      results$costProject = costProject
      results$constraints = constraints
      results$triggered = TRUE
      
      shinyjs::show("results_area")
    })
  })
  
  # === RESET STATE ===
  observeEvent(input$reset_all, {
    updateCheckboxGroupInput(session, "projects", selected = character(0))
    
    results$data = NULL
    results$triggered = FALSE
    results$chosen = NULL
    results$costProject = NULL
    results$constraints = NULL
    
    shinyjs::hide("results_area", anim = TRUE, animType = "fade")
    
    showNotification("App has been reset.", type = "message", duration = 2)
  })
  
  # 4. Render Results Container
  output$results_container = renderUI({
    req(results$triggered)
    
    if(!results$data$feasible) {
      return(
        div(class = "card", style = "border: 2px solid #ef9a9a;",
            div(class = "card-body", style = "text-align: center; color: #c62828;",
                h3(icon("exclamation-triangle"), "Infeasible Solution"),
                p("The chosen projects cannot meet the environmental targets."),
                p("Please add more projects to your selection."),
                hr(),
                actionButton("show_log_fail", "View Journey Log (Debug)", class = "btn btn-sm btn-outline-danger"),
                br(), br(),
                div(id = "fail_log", style = "display:none;", uiOutput("iteration_log"))
            )
        )
      )
    }
    
    tagList(
      div(class = "card", style="background: #e8f5e9; border: 1px solid #c8e6c9; margin-bottom: 20px;",
          div(class = "card-body", style="text-align: center;",
              h2(style="color: #2e7d32; font-weight: bold;",
                 paste0("$", formatC(results$data$Z, format="f", digits=2, big.mark=","))),
              p("Total Optimized Cost (Z)", style="color: #666; text-transform: uppercase; letter-spacing: 2px; font-size: 0.8em;")
          )
      ),
      
      tabsetPanel(
        type = "pills",
        tabPanel("Solution", icon = icon("file-signature"),
                 br(),
                 div(class = "card", div(class = "card-body", DTOutput("solution_table")))
        ),
        tabPanel("Iteration Log", icon = icon("history"),
                 br(),
                 div(class = "journey-desc", style = "margin-bottom: 25px;",
                     p("The mathematical path to the solution. Click on iteration cards to expand.", 
                       style = "margin: 0;")
                 ),
                 uiOutput("iteration_log")
        )
      )
    )
  })
  
  # 5. Solution Table
  output$solution_table = renderDT({
    req(results$data)
    finalSol = results$data$basicSol
    costProject = results$costProject
    projectNames = rownames(results$constraints)
    
    numProjects = length(costProject)
    numPollutants = 10
    startCol = numPollutants + numProjects + 1
    endCol = numPollutants + numProjects + numProjects
    
    units_vector = finalSol[startCol:endCol]
    
    df = data.frame(
      `Mitigation Project` = character(),
      `Number of Project Units` = numeric(),
      Cost = numeric(),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
    
    idx = 1
    for(u in units_vector) {
      if(abs(u) > 1e-5) {
        p_cost = u * costProject[idx]
        df[nrow(df) + 1, ] = list(projectNames[idx], u, p_cost)
      }
      idx = idx + 1
    }
    
    datatable(df, options = list(dom = 't', pageLength = 50), rownames = FALSE,
              class = 'cell-border stripe hover') %>%
      formatCurrency('Cost') %>%
      formatRound('Number of Project Units', 4) %>%
      formatStyle('Mitigation Project', fontWeight = 'bold', color = '#2f4f4f')
  })
  
  # 6. Iteration Log
  output$iteration_log = renderUI({
    req(results$data)
    
    iterations = results$data$iterations
    
    cards = lapply(iterations, function(iter) {
      iter_id = iter$iteration
      collapse_id = paste0("collapse_iter_", iter_id)
      tbl_id = paste0("tbl_", iter_id)
      x_id = paste0("xsol_", iter_id)
      s_id = paste0("ssol_", iter_id)
      
      tags$div(
        tags$div(
          class = "iter-card",
          style = "cursor: pointer;",
          onclick = sprintf("Shiny.setInputValue('toggle_iter_%s', Math.random())", iter_id),
          tags$div(
            class = "card-header",
            tags$h5(
              style="margin:0; display:flex; justify-content:space-between; align-items:center;",
              tags$span(icon("shoe-prints"), paste("Iteration", iter_id)),
              tags$span(class="sol-badge", paste("Current Z:", round(iter$basicSol[length(iter$basicSol)], 4)))
            )
          )
        ),
        shinyjs::hidden(
          tags$div(
            id = collapse_id,
            class = "card-body",
            style = "background: white; padding: 20px; border-radius: 10px; margin-bottom: 30px;",
            h6("Tableau Matrix"),
            DTOutput(tbl_id),
            br(), br(),
            h6("Basic Solution — Decision Variables"),
            DTOutput(x_id),
            br(), br(),
            h6("Basic Solution — Slack Variables"),
            DTOutput(s_id),
            div(style = "height: 30px;")
          )
        )
      )
    })
    
    tagList(cards)
  })
  
  # 7. Register renderDT for iterations and handle toggles
  observeEvent(results$data, {
    req(results$data)
    iterations = results$data$iterations
    num_projects = length(results$chosen)
    pollutant_names = c("CO2","NO","SO2","PM2.5","CH4","VOC","CO","NH3","BC","N2O")
    
    col_labels = c(
      pollutant_names,
      paste0("x", 1:num_projects),
      paste0("s", 1:num_projects),
      "Z", "RHS"
    )
    
    # Create DT outputs for each iteration
    lapply(iterations, function(iter) {
      iter_id = iter$iteration
      tbl_id = paste0("tbl_", iter_id)
      x_id = paste0("xsol_", iter_id)
      s_id = paste0("ssol_", iter_id)
      
      mat = iter$tableau
      if (ncol(mat) == length(col_labels)) {
        colnames(mat) = col_labels
      } else {
        colnames(mat) = paste0("Col", 1:ncol(mat))
      }
      
      output[[tbl_id]] = renderDT({
        datatable(mat, options = list(scrollX = TRUE, searching = FALSE, paging = FALSE), rownames = FALSE)
      })
      
      sol_vec = iter$basicSol
      
      # Decision variables - create single row with variable names as columns
      x_names = paste0("x", 1:num_projects)
      x_values = sol_vec[(10 + 1):(10 + num_projects)]
      x_df = data.frame(matrix(x_values, nrow = 1))
      colnames(x_df) = x_names
      rownames(x_df) = "Value"
      
      # Slack variables - create single row with slack names as columns
      s_names = paste0("s", 1:num_projects)
      s_values = sol_vec[(10 + num_projects + 1):(10 + 2*num_projects)]
      s_df = data.frame(matrix(s_values, nrow = 1))
      colnames(s_df) = s_names
      rownames(s_df) = "Value"
      
      output[[x_id]] = renderDT({
        datatable(x_df, options = list(dom = 't', paging = FALSE, searching = FALSE, scrollX = TRUE), 
                  rownames = TRUE)
      })
      
      output[[s_id]] = renderDT({
        datatable(s_df, options = list(dom = 't', paging = FALSE, searching = FALSE, scrollX = TRUE), 
                  rownames = TRUE)
      })
    })
    
    # Set up toggle observers for each iteration
    lapply(iterations, function(iter) {
      iter_id = iter$iteration
      collapse_id = paste0("collapse_iter_", iter_id)
      toggle_input = paste0("toggle_iter_", iter_id)
      
      observeEvent(input[[toggle_input]], {
        shinyjs::toggle(collapse_id)
      }, ignoreInit = TRUE)
    })
  })
  
  # Toggle fail log
  observeEvent(input$show_log_fail, {
    shinyjs::toggle("fail_log")
  })
}

# === Run App ===
shinyApp(ui = ui, server = server)

# setwd("C:/Users/codyj/Desktop/College/SecondYear/CMSC 150/Final Project")
# list.files()