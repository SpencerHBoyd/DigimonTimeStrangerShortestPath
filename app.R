# Digimon Time Stranger - Evolution Path Finder Shiny App
# Required libraries
library(shiny)
library(bslib)
library(dplyr)
library(DT)
library(visNetwork)

# ==============================================================================
# DIJKSTRA'S ALGORITHM
# ==============================================================================
dijkstra <- function(graph, start, end) {
  nodes <- unique(c(graph$from, graph$to))
  distances <- rep(Inf, length(nodes))
  names(distances) <- nodes
  distances[start] <- 0
  previous <- rep(NA, length(nodes))
  names(previous) <- nodes
  unvisited <- nodes
  
  while(length(unvisited) > 0) {
    current_distances <- distances[unvisited]
    current <- names(current_distances)[which.min(current_distances)]
    
    if(current == end || distances[current] == Inf) {
      break
    }
    
    neighbors <- graph[graph$from == current, ]
    
    for(i in 1:nrow(neighbors)) {
      neighbor <- neighbors$to[i]
      if(neighbor %in% unvisited) {
        alt_distance <- distances[current] + 1
        if(alt_distance < distances[neighbor]) {
          distances[neighbor] <- alt_distance
          previous[neighbor] <- current
        }
      }
    }
    unvisited <- unvisited[unvisited != current]
  }
  
  path <- c()
  current <- end
  while(!is.na(current)) {
    path <- c(current, path)
    current <- previous[current]
  }
  
  return(list(
    distance = distances[end],
    path = path,
    steps = if(is.finite(distances[end])) distances[end] else NA
  ))
}

# ==============================================================================
# LOAD DATA FUNCTION
# ==============================================================================
load_evolution_data <- function(csv_file, bidirectional = TRUE) {
  evolution_data <- read.csv(csv_file, stringsAsFactors = FALSE)
  evolution_data <- evolution_data[complete.cases(evolution_data[c("from", "to")]), ]
  
  if(bidirectional) {
    reverse_edges <- data.frame(
      from = evolution_data$to,
      to = evolution_data$from,
      fromPersonality = evolution_data$toPersonality,
      toPersonality = evolution_data$fromPersonality,
      stringsAsFactors = FALSE
    )
    evolution_data <- rbind(evolution_data, reverse_edges)
    evolution_data <- unique(evolution_data)
  }
  
  return(evolution_data)
}

# ==============================================================================
# SHINY UI
# ==============================================================================
ui <- fluidPage(
  theme = bslib::bs_theme(
    bootswatch = "darkly",
    primary = "#FF6B35",
    success = "#4ECDC4"
  ),
  
  titlePanel("Digimon Time Stranger - Evolution Path Finder"),
  
  fluidRow(
    # Main Content Column
    column(
      width = 8,
      tabsetPanel(
        id = "tabs_content",
        tabPanel("Evolution Path",
                 fluidRow(
                   column(
                     width = 8, # Can be adjusted as needed
                     div(
                       style = "background-color: #34495e; padding: 10px; border-radius: 5px; margin-bottom: 15px;",
                       fluidRow(
                         column(4, 
                                selectInput("start_digimon", "From:",
                                            choices = NULL,
                                            selected = NULL)
                         ),
                         column(4, 
                                selectInput("end_digimon", "To:",
                                            choices = NULL,
                                            selected = NULL)
                         )
                       ),
                       fluidRow(
                         column(4, 
                                actionButton("find_path", "Find Evolution Path", 
                                             class = "btn-primary btn-lg",
                                             style = "margin-right: 10px;"
                                )
                         ),
                         column(4, 
                                checkboxInput("bidirectional", "Allow De-Digivolution", value = TRUE)
                         )
                       )
                     )
                   )
                 ),
                 br(),
                 uiOutput("path_result"),
                 br(),
                 h4("Evolution Path Visualization"),
                 tags$div(
                   style = "background-color: #f5f7f6; padding: 10px; border-radius: 5px;",
                   visNetworkOutput("path_network", height = "500px")
                 ),
                 br(),
                 h4("Path Details"),
                 tableOutput("path_details")
        ),
        
        tabPanel("Personality Evolution Tree",
                 fluidRow(
                   column(
                     width = 12,
                     div(
                       style = "background-color: #34495e; padding: 10px; border-radius: 5px; margin-bottom: 15px;",
                       selectInput("base_digimon", "Base Digimon:",
                                   choices = NULL,
                                   selected = NULL),
                       uiOutput("personality_display")
                     )
                   )
                 ),
                 br(),
                 h4("Evolution Network (Same Personality)"),
                 tags$div(
                   style = "background-color: #FFFFFF; padding: 10px; border-radius: 5px; margin-bottom: 20px;",
                   visNetworkOutput("personality_network", height = "700px")
                 ),
                 h4("Reachable Digimon List"),
                 DT::dataTableOutput("personality_tree")
        ),
        
        tabPanel("Digimon Database",
                 fluidRow(
                   column(
                     width = 12,
                     div(
                       style = "background-color: #34495e; padding: 10px; border-radius: 5px; margin-bottom: 15px;",
                       textInput("digimon_search", "Search Digimon"),
                       selectInput("digimon_type_filter", "Type:", 
                                   choices = c("All", "Vaccine", "Data", "Virus", "Vaccine/Data", "Virus/Data"),
                                   selected = "All")
                     )
                   )
                 ),
                 br(),
                 DT::dataTableOutput("digimon_table")
        )
      )
    )
  )
)

# ==============================================================================
# SHINY SERVER
# ==============================================================================
server <- function(input, output, session) {
  
  # Reactive values to store data
  connections_data <- reactiveVal(NULL)
  digimon_data <- reactiveVal(NULL)
  
  # Try to load files from working directory on startup
  observe({
    # Try to load connections file
    if(file.exists("DigimonTimeStrangerConnections.csv") && is.null(connections_data())) {
      tryCatch({
        data <- load_evolution_data("DigimonTimeStrangerConnections.csv", TRUE)
        connections_data(data)
        showNotification("Evolution connections loaded!", type = "message", duration = 3)
      }, error = function(e) {
        showNotification(paste("Error loading connections:", e$message), type = "error")
      })
    }
    
    # Try to load digimon info file
    if(file.exists("DigimonTimeStrangerList.csv") && is.null(digimon_data())) {
      tryCatch({
        # Read with special handling for encoding issues
        data <- read.csv("DigimonTimeStrangerList.csv", 
                         stringsAsFactors = FALSE,
                         fileEncoding = "UTF-8-BOM",
                         skipNul = TRUE)
        
        # Remove any completely empty rows
        data <- data[rowSums(is.na(data)) != ncol(data), ]
        
        digimon_data(data)
        showNotification("Digimon database loaded!", type = "message", duration = 3)
        
      }, error = function(e) {
        showNotification(paste("Error loading Digimon data:", e$message), type = "error")
      })
    }
  })
  
  # Update bidirectional setting
  observeEvent(input$bidirectional, {
    if(file.exists("DigimonTimeStrangerConnections.csv")) {
      tryCatch({
        data <- load_evolution_data("DigimonTimeStrangerConnections.csv", input$bidirectional)
        connections_data(data)
      }, error = function(e) {
        showNotification(paste("Error reloading connections:", e$message), type = "error")
      })
    }
  })
  
  # Update digimon dropdowns when data loads
  observe({
    req(digimon_data())
    
    digimon_list <- sort(unique(digimon_data()$Name))
    
    # Update all dropdowns with no default selection
    updateSelectInput(session, "start_digimon", 
                      choices = c("Select a Digimon" = "", digimon_list),
                      selected = "")
    updateSelectInput(session, "end_digimon", 
                      choices = c("Select a Digimon" = "", digimon_list),
                      selected = "")
    updateSelectInput(session, "base_digimon",
                      choices = c("Select a Digimon" = "", digimon_list),
                      selected = "")
  })
  
  # Find path when button is clicked
  path_result <- eventReactive(input$find_path, {
    req(connections_data(), input$start_digimon, input$end_digimon)
    
    if(input$start_digimon == input$end_digimon) {
      return(list(error = "Start and end Digimon cannot be the same!"))
    }
    
    result <- dijkstra(connections_data(), input$start_digimon, input$end_digimon)
    
    if(!is.finite(result$steps)) {
      return(list(error = "No evolution path found between these Digimon!"))
    }
    
    # Build path details with personality info
    path_details <- data.frame()
    if(length(result$path) > 1) {
      for(i in 1:(length(result$path) - 1)) {
        from_mon <- result$path[i]
        to_mon <- result$path[i + 1]
        edge <- connections_data()[connections_data()$from == from_mon & 
                                     connections_data()$to == to_mon, ][1, ]
        
        path_details <- rbind(path_details, data.frame(
          Step = i,
          From = from_mon,
          FromPersonality = edge$fromPersonality,
          To = to_mon,
          ToPersonality = edge$toPersonality,
          stringsAsFactors = FALSE
        ))
      }
    }
    
    return(list(
      result = result,
      details = path_details
    ))
  })
  
  # Display path result
  output$path_result <- renderUI({
    result <- path_result()
    
    if(!is.null(result$error)) {
      return(div(
        style = "padding: 20px; background-color: #721c24; border: 2px solid #f5c6cb; border-radius: 10px;",
        h4("X Error", style = "color: #f8d7da;"),
        p(result$error, style = "color: #f8d7da; font-size: 16px;")
      ))
    }
    
    div(
      style = "padding: 20px; background-color: #155724; border: 2px solid #4ECDC4; border-radius: 10px;",
      h3("Path Found!", style = "color: #4ECDC4;"),
      h4(paste("Evolution Steps Required:", result$result$steps), style = "color: #d4edda;"),
      div(
        style = "display: flex; align-items: center;",
        h4("Path:", style = "color: #d4edda; margin-right: 10px; margin-bottom: 0;"),
        div(
          paste(result$result$path, collapse = " -> "), 
          style = "font-size: 20px; font-weight: bold; color: #FF6B35; white-space: nowrap; line-height: 1.2;"
        )
      )
    )
  })
  
  # Display path details table
  output$path_details <- renderTable({
    result <- path_result()
    if(!is.null(result$error)) return(NULL)
    result$details
  }, striped = TRUE, hover = TRUE, bordered = TRUE)
  
  # Visualize evolution path as network
  output$path_network <- renderVisNetwork({
    result <- path_result()
    if(!is.null(result$error) || length(result$result$path) < 2) {
      return(NULL)
    }
    
    req(digimon_data())
    path <- result$result$path
    
    # Create nodes from path
    nodes <- data.frame(
      id = path,
      label = path,
      stringsAsFactors = FALSE
    )
    
    # Stage color mapping
    stage_colors <- c(
      "In-Training I" = "#FFB6C1",
      "In-Training II" = "#FFA07A",
      "Rookie" = "#FFD700",
      "Champion" = "#98FB98",
      "Armor" = "#DDA0DD",
      "Hybrid" = "#FF69B4",
      "Ultimate" = "#87CEEB",
      "Mega" = "#9370DB",
      "Mega +" = "#8B008B"
    )
    
    # Process nodes with additional information
    for(i in 1:nrow(nodes)) {
      node_info <- digimon_data()[digimon_data()$Name == nodes$id[i], ]
      
      if(nrow(node_info) > 0) {
        stage <- node_info$Stage[1]
        
        # Tooltips
        nodes$title[i] <- paste0(
          "<div style='color: #000000;'>",
          "<b>", nodes$id[i], "</b><br>",
          "Stage: ", stage, "<br>",
          "Personality: ", node_info$Personality[1],
          "</div>"
        )
        
        # Color based on stage
        nodes$color[i] <- stage_colors[stage]
        if(is.na(nodes$color[i])) nodes$color[i] <- "#D3D3D3"
      } else {
        nodes$title[i] <- nodes$id[i]
        nodes$color[i] <- "#D3D3D3"
      }
      
      nodes$font.color[i] <- "#000000"
      nodes$font.size[i] <- 16
    }
    
    # Modify first and last nodes
    nodes$size <- 25
    nodes$size[c(1, nrow(nodes))] <- 35
    nodes$borderWidth <- 2
    nodes$borderWidth[c(1, nrow(nodes))] <- 4
    
    # Create edges
    edges <- data.frame(
      from = path[-length(path)],
      to = path[-1],
      arrows = "to",
      width = 3,
      color = "#666666",
      stringsAsFactors = FALSE
    )
    
    # Create more flexible network
    visNetwork(nodes, edges, height = "400px", width = "100%") %>%
      visLayout(
        randomSeed = 123  # For reproducibility, remove for true randomness
      ) %>%
      visEdges(
        color = list(color = "#666666", highlight = "#FF6B35"),
        smooth = list(enabled = TRUE, type = "dynamic")
      ) %>%
      visNodes(
        font = list(color = "#000000", size = 16, face = "arial"),
        shape = "circle"
      ) %>%
      visInteraction(
        dragNodes = TRUE,
        dragView = TRUE,
        zoomView = TRUE
      ) %>%
      visPhysics(
        solver = "forceAtlas2Based",
        forceAtlas2Based = list(
          gravitationalConstant = -50,
          centralGravity = 0.01,
          springLength = 100,
          springConstant = 0.08
        )
      ) %>%
      visOptions(
        highlightNearest = list(enabled = TRUE, hover = TRUE),
        selectedBy = "stage"  # Optional: allow filtering by stage
      )
  })
  
  # Display digimon database
  output$digimon_table <- DT::renderDataTable({
    req(digimon_data())
    DT::datatable(
      digimon_data(),
      options = list(
        pageLength = 25,
        searchHighlight = TRUE,
        autoWidth = TRUE
      ),
      filter = "top"
    )
  })
  
  # Display personality for selected base Digimon
  output$personality_display <- renderUI({
    req(digimon_data(), input$base_digimon)
    
    if(input$base_digimon == "") {
      return(NULL)
    }
    
    base_info <- digimon_data()[digimon_data()$Name == input$base_digimon, ]
    if(nrow(base_info) == 0) {
      return(NULL)
    }
    
    div(
      style = "margin-top: 10px; padding: 10px; background-color: #343a40; border-radius: 5px;",
      strong("Personality: "),
      span(base_info$Personality[1], style = "color: #4ECDC4;")
    )
  })
  
  # Personality-based evolution tree
  output$personality_tree <- DT::renderDataTable({
    req(digimon_data(), connections_data(), input$base_digimon)
    
    if(input$base_digimon == "") {
      return(NULL)
    }
    
    # Get base personality
    base_info <- digimon_data()[digimon_data()$Name == input$base_digimon, ]
    if(nrow(base_info) == 0) {
      return(NULL)
    }
    base_personality <- base_info$Personality[1]
    
    # Find all reachable Digimon with same personality using BFS
    visited <- c()
    to_visit <- c(input$base_digimon)
    reachable <- data.frame()
    
    while(length(to_visit) > 0) {
      current <- to_visit[1]
      to_visit <- to_visit[-1]
      
      if(!(current %in% visited)) {
        visited <- c(visited, current)
        
        # Get current Digimon's info
        current_info <- digimon_data()[digimon_data()$Name == current, ]
        if(nrow(current_info) > 0) {
          reachable <- rbind(reachable, current_info)
        }
        
        # Find connections where personality matches
        neighbors <- connections_data()[
          connections_data()$from == current & 
            connections_data()$fromPersonality == base_personality &
            connections_data()$toPersonality == base_personality,
        ]
        
        new_neighbors <- neighbors$to[!(neighbors$to %in% visited)]
        to_visit <- c(to_visit, new_neighbors)
      }
    }
    
    # Remove duplicates and sort
    reachable <- unique(reachable)
    reachable <- reachable[order(reachable$Stage, reachable$Name), ]
    
    # Remove ID and Personality columns
    display_cols <- setdiff(names(reachable), c("ID", "Personality"))
    reachable_display <- reachable[, display_cols, drop = FALSE]
    
    DT::datatable(
      reachable_display,
      options = list(
        pageLength = 25,
        searchHighlight = TRUE,
        autoWidth = TRUE
      ),
      caption = paste0("All Digimon reachable from ", input$base_digimon, 
                       " with ", base_personality, " personality"),
      rownames = FALSE
    )
  })
  
  # Personality-based evolution network visualization
  output$personality_network <- renderVisNetwork({
    req(digimon_data(), connections_data(), input$base_digimon)
    
    if(input$base_digimon == "") {
      return(NULL)
    }
    
    # Get base personality
    base_info <- digimon_data()[digimon_data()$Name == input$base_digimon, ]
    if(nrow(base_info) == 0) {
      return(NULL)
    }
    base_personality <- base_info$Personality[1]
    
    # Find all reachable Digimon and their connections using BFS
    visited <- c()
    to_visit <- c(input$base_digimon)
    network_edges <- data.frame()
    
    while(length(to_visit) > 0) {
      current <- to_visit[1]
      to_visit <- to_visit[-1]
      
      if(!(current %in% visited)) {
        visited <- c(visited, current)
        
        # Find connections where personality matches
        neighbors <- connections_data()[
          connections_data()$from == current & 
            connections_data()$fromPersonality == base_personality &
            connections_data()$toPersonality == base_personality,
        ]
        
        # Add edges to network
        if(nrow(neighbors) > 0) {
          network_edges <- rbind(network_edges, neighbors)
        }
        
        new_neighbors <- neighbors$to[!(neighbors$to %in% visited)]
        to_visit <- c(to_visit, new_neighbors)
      }
    }
    
    if(nrow(network_edges) == 0) {
      return(NULL)
    }
    
    # Create nodes dataframe
    all_nodes <- unique(c(network_edges$from, network_edges$to))
    nodes <- data.frame(
      id = all_nodes,
      label = all_nodes,
      stringsAsFactors = FALSE,
      row.names = NULL
    )
    
    # Define stage order for hierarchical levels
    stage_order <- c("In-Training I", "In-Training II", "Rookie", "Champion", "Armor", "Hybrid", "Ultimate", "Mega", "Mega +")
    
    # First pass: collect actual stages present in the network
    stages_present <- c()
    for(i in 1:nrow(nodes)) {
      node_info <- digimon_data()[digimon_data()$Name == nodes$id[i], ]
      if(nrow(node_info) > 0) {
        stage <- node_info$Stage[1]
        if(!is.na(stage) && stage %in% stage_order) {
          stages_present <- c(stages_present, stage)
        }
      }
    }
    
    # Keep stages in their original order, but only include present ones
    stages_present <- stage_order[stage_order %in% stages_present]
    
    # Create a mapping from actual stages to compact levels
    compact_levels <- setNames(seq_along(stages_present), stages_present)
    
    # Second pass: add stage and other info from digimon_data
    for(i in 1:nrow(nodes)) {
      node_info <- digimon_data()[digimon_data()$Name == nodes$id[i], ]
      if(nrow(node_info) > 0) {
        stage <- node_info$Stage[1]
        
        nodes$title[i] <- paste0(
          "<div style='color: #000000;'>",
          "<b>", nodes$id[i], "</b><br>",
          "Stage: ", stage, "<br>",
          "Personality: ", node_info$Personality[1],
          "</div>"
        )
        nodes$group[i] <- as.character(stage)
        
        # Set compact level based on stage (no gaps for missing stages)
        if(!is.na(stage) && stage %in% names(compact_levels)) {
          nodes$level[i] <- compact_levels[stage]
        } else {
          nodes$level[i] <- 4  # Default to middle level
        }
        
        # Color based on stage
        stage_colors <- c(
          "In-Training I" = "#FFB6C1",
          "In-Training II" = "#FFA07A",
          "Rookie" = "#FFD700",
          "Champion" = "#98FB98",
          "Armor" = "#DDA0DD",
          "Hybrid" = "#FF69B4",
          "Ultimate" = "#87CEEB",
          "Mega" = "#9370DB",
          "Mega +" = "#8B008B"
        )
        nodes$color[i] <- stage_colors[stage]
        if(is.na(nodes$color[i])) nodes$color[i] <- "#D3D3D3"
        
        # Set font properties for better visibility
        nodes$font.color[i] <- "#000000"
        nodes$font.size[i] <- 14
        nodes$font.face[i] <- "arial"
        nodes$borderWidth[i] <- 2
        nodes$borderWidthSelected[i] <- 3
      } else {
        nodes$title[i] <- nodes$id[i]
        nodes$group[i] <- "Unknown"
        nodes$color[i] <- "#D3D3D3"
        nodes$font.color[i] <- "#000000"
        nodes$font.size[i] <- 14
        nodes$font.face[i] <- "arial"
        nodes$level[i] <- 4
      }
    }
    
    # Highlight the base Digimon with better contrast
    nodes$color[nodes$id == input$base_digimon] <- "#FF6B35"
    nodes$font.color[nodes$id == input$base_digimon] <- "#000000"
    nodes$font.size[nodes$id == input$base_digimon] <- 16
    nodes$borderWidth[nodes$id == input$base_digimon] <- 4
    nodes$size[nodes$id == input$base_digimon] <- 30
    nodes$size[nodes$id != input$base_digimon] <- 20
    
    # Create edges dataframe
    edges <- data.frame(
      from = network_edges$from,
      to = network_edges$to,
      arrows = "to",
      smooth = TRUE,
      stringsAsFactors = FALSE
    )
    
    # Remove duplicate edges
    edges <- unique(edges)
    
    # Create network with hierarchical layout
    visNetwork(nodes, edges, height = "700px", width = "100%") %>%
      visHierarchicalLayout(
        direction = "UD",
        sortMethod = "directed",
        levelSeparation = 150,
        nodeSpacing = 150,
        treeSpacing = 200,
        blockShifting = FALSE,
        edgeMinimization = TRUE
      ) %>%
      visEdges(
        color = list(color = "#666666", highlight = "#FF6B35"),
        smooth = list(enabled = TRUE, type = "cubicBezier")
      ) %>%
      visNodes(
        font = list(color = "#000000", size = 14, face = "arial"),
        borderWidth = 2,
        borderWidthSelected = 3,
        shape = "circle"
      ) %>%
      visInteraction(
        dragNodes = FALSE,
        dragView = TRUE,
        zoomView = TRUE,
        navigationButtons = TRUE
      ) %>%
      visPhysics(enabled = FALSE) %>%
      visOptions(
        highlightNearest = list(enabled = TRUE, hover = TRUE, degree = 1),
        nodesIdSelection = TRUE
      ) %>%
      visLegend(
        addNodes = list(
          list(label = "In-Training I", shape = "dot", color = "#FFB6C1", font = list(color = "#000000", size = 12)),
          list(label = "In-Training II", shape = "dot", color = "#FFA07A", font = list(color = "#000000", size = 12)),
          list(label = "Rookie", shape = "dot", color = "#FFD700", font = list(color = "#000000", size = 12)),
          list(label = "Champion", shape = "dot", color = "#98FB98", font = list(color = "#000000", size = 12)),
          list(label = "Armor", shape = "dot", color = "#DDA0DD", font = list(color = "#000000", size = 12)),
          list(label = "Hybrid", shape = "dot", color = "#FF69B4", font = list(color = "#000000", size = 12)),
          list(label = "Ultimate", shape = "dot", color = "#87CEEB", font = list(color = "#000000", size = 12)),
          list(label = "Mega", shape = "dot", color = "#9370DB", font = list(color = "#000000", size = 12)),
          list(label = "Mega +", shape = "dot", color = "#8B008B", font = list(color = "#000000", size = 12)),
          list(label = "Base Digimon", shape = "dot", color = "#FF6B35", font = list(color = "#000000", size = 12))
        ),
        useGroups = FALSE,
        position = "right",
        width = 0.18
      )
  })
}

# ==============================================================================
# RUN APP
# ==============================================================================
shinyApp(ui = ui, server = server)