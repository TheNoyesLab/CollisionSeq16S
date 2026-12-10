#Include necessary libraries
library(tidyverse)
library(shiny)
library(shinythemes)
library(base64enc)
library(shinydashboard)
library(shinydashboardPlus)
library(shinyWidgets)

#load data
app_data <- readRDS(file.path(getwd(), "taxa_data.rds"))
list2env(app_data, envir = environment())

#Filters dataset to rows matching specific genus
#Finds all unique groups that genus appears in
#Returns list of all distinct genera that occur in those same groups
isolate_genus<-function(data, desired_genus){
  isolate_data <- data |> filter(genus == desired_genus)
  group_nums <- unique(isolate_data$group)
  matches <- data |> filter(group %in% group_nums) |> select(genus) |> distinct(.keep_all = TRUE)
  matches <- matches |> arrange(desc(genus == desired_genus))|>filter(genus != "NA")  # puts the target genus on top
  return(matches)}

genus_more_info<-function(data, desired_genus){
  isolate_data<-data|> filter(genus == desired_genus)
  group_nums<-unique(isolate_data$group)
  matches<-data|>filter(group %in% group_nums)|>distinct(.keep_all = TRUE)
}

isolate_species<-function(data, desired_genus, desired_species){
  isolate_data<-data|> filter(genus == desired_genus, species == desired_species)
  group_nums<-unique(isolate_data$group)
  matches<-data|>filter(group %in% group_nums)|>select(genus, species)|>distinct(.keep_all = TRUE)
  matches <- matches |> arrange(desc(genus == desired_genus & species == desired_species))|>filter(genus != "NA")
  return(matches)
}

species_more_info<-function(data, desired_genus, desired_species){
  isolate_data<-data|> filter(genus == desired_genus, species == desired_species)
  group_nums<-unique(isolate_data$group)
  matches<-data|>filter(group %in% group_nums)|>distinct(.keep_all = TRUE)
}

data_to_string <- function(df) {
  paste(apply(df[-1,, drop = FALSE], 1, function(row) paste(row, collapse = " ")), collapse = ", <br>")}

exists_v_region_genus<-function(data, desired_genus, v_region){
  df <- data[data$genus == desired_genus, ]
  df[!is.na(df[[v_region]]), ]}

exists_v_region_species<-function(data, desired_genus, desired_species, v_region){
  df <- data[data$genus == desired_genus & data$species == desired_species, ]
  df[!is.na(df[[v_region]]), ]}

db_region_map <- list(
  gg    = list(V12 = 1, V34 = 4, V56 = 7, V79 = 10),
  rdp   = list(V12 = 2, V34 = 5, V56 = 8, V79 = 11),
  silva = list(V12 = 3, V34 = 6, V56 = 9, V79 = 12)
)
get_taxa_data <- function(is_genus_only, database, vregion, coi_list, desired_genus, desired_species) {
  if (!database %in% names(db_region_map)) {
    stop("FAILED: database not in db_region_map -> '", database, "'")}
  
  if (!vregion %in% names(db_region_map[[database]])) {
    stop("FAILED: vregion not in db_region_map for database -> '", vregion, "'")}
  
  db_index <- db_region_map[[database]][[vregion]]
  
  df <- coi_list[[db_index]]
  
  if (is_genus_only) {
    data<-isolate_genus(df, desired_genus)
    return(data)
  } else {
    data<-isolate_species(df, desired_genus, desired_species)
    return(data)}}

db_map <- list(silva = silva_v_regions, gg = gg_v_regions, rdp = rdp_v_regions)

check_bacteria_in_database<- function(is_genus_only, database, desired_genus, desired_species = NA, vregion) {
  # Ensure database is supported
  if (!database %in% names(db_map)) {
    stop("Unsupported database: ", database)}
  
  df <- db_map[[database]]
  
  if (is_genus_only) {
    exists_v_region_genus(df, desired_genus, vregion)
  } else {
    exists_v_region_species(df, desired_genus, desired_species, vregion)
  }}

render_v_region_coi <- function(data, is_genus_only, desired_genus, desired_species) {
  if (nrow(data) == 0) {
    return(HTML("No Collisions of Interest Found."))
  } else if (nrow(data) == 1) {
    return(HTML("Collisions of interest are within the same Genus."))
  } else {
    header <- paste(data[1, ], collapse = " ") |> paste0(",")
    COIs <- data_to_string(data)
    return(HTML(paste("For", header, "collisions of Interest Are:<br>", COIs)))}}


#run app

b64 <- dataURI(file = "www/UMN.png", mime = "image/png")

#Front end (How page looks)
ui <- dashboardPage(
  #Header and style contents
  skin="red", 
  dashboardHeader(
    title = tags$div(
      style = "display:flex; align-items:center;",
      tags$img(src = b64, height = 35, style = "margin-right:12px;margin-top:-2px;"),
      tags$span("CollisionSeq16S", style = "font-size:18px;font-weight:600;color:#FFCC33;")
    ),
    titleWidth = 300
  ),
  dashboardSidebar(
    width = 220,
    sidebarMenu(
      menuItem("Introduction", tabName = "about", icon = icon("info-circle")
      ),
      menuItem("V-Region Collisions", tabName = "v_regions", icon = icon("dna")
      ),
      menuItem("Download", tabName = "download", icon = icon("download")
      )
    ),
    tags$style(HTML(".main-sidebar {background-color: #7A0019 !important;}
      .sidebar-menu > li > a {color: #FFCC33 !important;}
      .sidebar-menu > li.active > a,
      .sidebar-menu > li:hover > a {
        background-color: #500012 !important;
        color: #FFFFFF !important;
      }
      
      /* Header logo */
      .skin-red .main-header .logo {
        background-color: #7A0019 !important;
        color: #FFCC33 !important;
      }
      
      /* Navbar background & link colors */
      .skin-red .main-header .navbar {
        background-color: #7A0019 !important;
      }
      .skin-red .main-header .navbar .nav > li > a {
        color: #FFCC33 !important;
      }
    "))
  ),
  
  #Body style and box header contents 
  dashboardBody(
    tags$head(
      tags$style(HTML("
        /* Page background */
        .content-wrapper, .right-side {background-color: #F8F8F8 !important;}
        
        /* Custom 'maroon' status for boxPlus */
        .box.box-solid.box-maroon > .box-header {
          background-color: #7A0019 !important;  /* UMN maroon */
          color: #FFCC33 !important;             /* UMN gold text */
          border-bottom: 1px solid #7A0019 !important;
        }
        .box.box-solid.box-maroon > .box-body {
          background-color: #FFFFFF !important;
          color: #000000 !important;
        }
        
        #genus_species {
        margin-top: -8px;
        }
      "))
    ),
    tabItems(
      #First Tab
      tabItem(tabName = "about",
              fluidRow(box(width = 12,title = "Introduction", class = "box-maroon", status = "maroon", solidHeader = TRUE, htmlOutput("intro"))),
              fluidRow(box(width = 12,title = "GitHub Link", class = "box-maroon", status = "maroon", solidHeader = TRUE, htmlOutput("git_hub"))),
              fluidRow(box(width = 12, title = "Database Data", class = "box-maroon", status = "maroon", solidHeader = TRUE,
                           fluidRow(box(width = 12, title = "GreenGenes2 Database", status = "warning", solidHeader = TRUE,
                                        downloadLink("download_gg", "⬇ Download Greengenes 2024.09 Release Trainset (GreenGenes2 database used)"))), 
                           fluidRow(box(width = 12, title = "RDP Database", status = "warning", solidHeader = TRUE, downloadLink("download_rdp", "⬇ Download RDP Trainset 19 (RDP Database Used)"))),
                           fluidRow(box(width = 12, title = "SILVA Database", status = "warning", solidHeader = TRUE, downloadLink("download_silva", "⬇ Download SILVA v138.1 Trainset (SILVA Database Used)")))
              ))
      ),
      
      #Second Tab
      tabItem(tabName = "v_regions", 
              fluidRow(box(width = 12, title = "Search", solidHeader = TRUE, class = "box-maroon", status = "maroon",
                           fluidRow(style = "display: flex; align-items: center;",
                                    column(width = 3, radioButtons("database", "Select Database:", choices = c("Silva" = "silva", "GreenGenes" = "gg", "RDP" = "rdp"), selected = "silva", inline = FALSE)),
                                    column(width = 3, style = "margin-top: 10px;",tags$label("Select Matching Criteria:", class = "control-label"), switchInput("genus_species", value = TRUE, onLabel = "Genus", offLabel = "Species")),
                                    column(width = 3, radioButtons("percent", "Select Collision Threshold:", choices = c("90%" = "90", "95%" = "95", "97%" = "97", "100%" = "100"), selected = "100", inline = FALSE)),
                                    column(width = 4, selectizeInput("taxa_of_interest",
                                                                     "Enter bacteria of interest:",
                                                                     choices = NULL,       # initially empty
                                                                     multiple = FALSE,
                                                                     options = list(
                                                                       placeholder = 'Start typing a genus or species...',
                                                                       openOnFocus = FALSE,
                                                                       maxOptions = 1000,   # how many suggestions to show
                                                                       create = TRUE        # allows custom entry if not in list
                                                                     )
                                    )),
                                    column(width = 2, style = "margin-top: 10px;", actionButton("submit", "Run Query", class = "btn-primary"))),
                           #Enter key also clicks submit button
                           tags$script(HTML("
          // Trigger Shiny submit when Enter is pressed
$(document).on('keydown', '.selectize-input input', function(e) {
  if (e.keyCode === 13) {
    e.preventDefault();
    $('#submit').click();
  }
});
"))
              )),
              fluidRow(box(width = 12, title = "Status", solidHeader = TRUE, class = "box-maroon", status = "maroon", textOutput("regions_ided"),
                           fluidRow(
                             column(width = 3, box(width = 12, title = "V1-V2 Region", status = "warning", solidHeader = TRUE, uiOutput("v_12_status"))), 
                             column(width = 3, box(width = 12, title = "V3-V4 Region", status = "warning", solidHeader = TRUE, uiOutput("v_34_status"))),
                             column(width = 3, box(width = 12, title = "V5-V6 Region", status = "warning", solidHeader = TRUE, uiOutput("v_56_status"))),
                             column(width = 3, box(width = 12, title = "V7-V9 Region", status = "warning", solidHeader = TRUE, uiOutput("v_79_status"))))
              )
              ),
              fluidRow(box(width = 12, title = "Collisions of Interest", solidHeader = TRUE, class = "box-maroon", status = "maroon",
                           fluidRow(
                             column(width = 3, box(width = 12, title = "V1-V2 Region", status = "warning", solidHeader = TRUE, uiOutput("v_12_coi"))), 
                             column(width = 3, box(width = 12, title = "V3-V4 Region", status = "warning", solidHeader = TRUE, uiOutput("v_34_coi"))),
                             column(width = 3, box(width = 12, title = "V5-V6 Region", status = "warning", solidHeader = TRUE, uiOutput("v_56_coi"))),
                             column(width = 3, box(width = 12, title = "V7-V9 Region", status = "warning", solidHeader = TRUE, uiOutput("v_79_coi")))
                           )
              ))
      ),
      #Third Tab
      tabItem(tabName = "download",
              fluidRow(box(width = 12,title = "Download Data", class = "box-maroon", status = "maroon", solidHeader = TRUE, downloadButton("download_data", "Download CSV"))
              ),
              fluidRow(box(width = 12, title = "Data Dictionary", class = "box-maroon", status = "maroon", solidHeader = TRUE, uiOutput("data_dictionary")))
      )
    )))



#Back end (data and rendering)
server <- function(input, output, session) {
  
  #Introduction tab 
  #Introductory text
  output$intro<-renderText(paste("Welcome to the CollisionSeq16S tool! This tool is designed to help you identify potential collisions that may occur from hypervariable-based bacterial identification.<br><br> 
                                 <strong>Usage</strong><br>
                                 In order to use this software, please choose a database of interest, then enter a bacteria of interest; either a genus only, or a genus and species depending on what side the switch is toggled to. Press the enter key or click \"Run Query\" to display how many sequences may be found for each hypervariable V-Region and the collisions.<br><br>
                                 <strong>Notes</strong><br>
                                 <ul>
                                  <li>Sequences displayed are only for collisions \"of interest,\" meaning that the sequence must collide with that of at least two other species.</li>
                                  <li>A result of \"Collisions are within the same Genus\" indicates that collisions are only happening between species in the same Genus.</li>
                                 </ul>
                                  <br><br>
                                 <strong style='display:block; text-align:center;'>*Please note! If you do not spell things in the desired format of the particular database or you exclude information, you may get inaccurate results. Using the dropdown menu that changes as you type to find your bacteria of interest is HIGHLY ENCOURAGED.</strong>"
  ))
  #Github link 
  output$git_hub<-renderUI({
    HTML('<a href="https://github.com/TheNoyesLab/maes_16S_dashboard" target="_blank">Click here to visit The GitHub</a>')
  })
  
  
  #Download reference database gg
  output$download_gg <- downloadHandler(
    filename = function() { "gg_13_8_train_set_97.fa.gz" },
    content = function(file) {
      download.file(
        "https://benjjneb.github.io/dada2/gg_13_8_train_set_97.fa.gz",
        destfile = file,
        mode = "wb"
      )
    }
  )
  
  #Download reference database RDP 
  output$download_rdp <- downloadHandler(
    filename = function() { "rdp_19_toSpecies_trainset.fa.gz" },
    content = function(file) {
      download.file(
        "https://zenodo.org/records/14168771/files/rdp_19_toSpecies_trainset.fa.gz?download=1",
        destfile = file,
        mode = "wb"
      )
    }
  )
  
  #Download reference database silva 
  output$download_silva <- downloadHandler(
    filename = function() { "silva_nr99_v138.1_train_set.fa.gz" },
    content = function(file) {
      download.file(
        "https://zenodo.org/record/4587955/files/silva_nr99_v138.1_train_set.fa.gz",
        destfile = file,
        mode = "wb"
      )
    }
  )
  
  #VRegions tab
  
  #Output for V-Regions 
  v12_query_output <- reactiveVal(NULL)
  v34_query_output <- reactiveVal(NULL)
  v56_query_output <- reactiveVal(NULL)
  v79_query_output <- reactiveVal(NULL)
  
  percent_data <- reactive({
    if (input$percent == "90") {
      coi_list_90
    }else if (input$percent == "95") {
      coi_list_95
    }else if(input$percent == "97"){
      coi_list_97
    }else{
      coi_list_100
    }
  })
  
  #Get database of interest input 
  observe({
    data_source <- switch(input$database,
                          "silva" = silva_v_regions,
                          "gg"    = gg_v_regions,
                          "rdp"   = rdp_v_regions)
    if (is.null(data_source) || nrow(data_source) == 0) return()
    
    #Get unique possible entries for database (for dropdown menu)
    if (isTRUE(input$genus_species)) {
      taxa_choices <- sort(unique(data_source$genus))
    } else {
      taxa_choices <- sort(unique(paste(data_source$genus, data_source$species)))
    }
    
    #Dropdown menu for searchbar
    updateSelectizeInput(
      session,
      "taxa_of_interest",
      choices = taxa_choices,
      selected = character(0),
      server = TRUE)
  })
  
  #Observe submitted bacteria of interest and return appropriate response  
  observeEvent(input$submit, {
    # Trim input and split by spaces
    taxa_input <- strsplit(trimws(input$taxa_of_interest), " ")[[1]]
    
    # Empty input check
    if (length(taxa_input) == 0 || all(taxa_input == "")) {
      output$regions_ided <- renderText("⚠ Please enter a genus or genus + species.")
      return(NULL)
    }
    
    is_genus_only <- input$genus_species
    input_genus <- taxa_input[1]
    input_species <- ifelse(length(taxa_input) >= 2, taxa_input[2], NA)
    
    # Validate input length for species mode
    if (!is_genus_only && length(taxa_input) < 2) {
      output$regions_ided <- renderText("⚠ Error: Please enter both genus and species.")
      return(NULL)
    }
    
    if (is_genus_only && length(taxa_input) > 1) {
      output$regions_ided <- renderText("⚠ Error: Please enter only a genus (not both genus and species).")
      return(NULL)
    }
    
    # --- V12 Region ---
    observeEvent(input$submit, {
      start <- Sys.time()
      
      data_v12 <- get_taxa_data(input$genus_species, input$database, "V12", percent_data(), input_genus, input_species)
      
      extend_data_v12<-if (is_genus_only & input$database == "silva") {
        genus_more_info(percent_data()[[3]], input_genus)
      } else if (is_genus_only & input$database == "gg"){
        genus_more_info(percent_data()[[1]], input_genus)}
      else if (is_genus_only & input$database == "rdp"){
        genus_more_info(percent_data()[[2]], input_genus)}
      else if (input$database == "silva"){
        species_more_info(percent_data()[[3]], input_genus, input_species)
      }
      else if (input$database == "gg"){
        species_more_info(percent_data()[[1]], input_genus, input_species)
      }
      else if (input$database == "rdp"){
        species_more_info(percent_data()[[2]], input_genus, input_species)
      }
      
      v12_query_output(extend_data_v12 |> 
                         dplyr::select(genus, species, v1_v2, group) |> 
                         mutate(database = input$database, v_region = "V1-V2") |> 
                         dplyr::rename(sequence = v1_v2))
      
      output$v_12_coi <- renderUI({
        render_v_region_coi(data_v12, is_genus_only, input_genus, input_species)
      })
      
      exists_data_v12 <- check_bacteria_in_database(is_genus_only, input$database, input_genus, input_species, "v1_v2")
      
      output$v_12_status <-renderUI({if (nrow(exists_data_v12) == 0) HTML("No sequences found in database for V-Region.")
        else {HTML(paste("There are ", as.character(nrow(exists_data_v12)), "Total Sequences Found"))
        }})
      
      # --- V34 Region ---
      data_v34 <- get_taxa_data(input$genus_species, input$database, "V34", percent_data(), input_genus, input_species)
      
      extend_data_v34<-if (is_genus_only & input$database == "silva") {
        genus_more_info(percent_data()[[6]], input_genus)
      } else if (is_genus_only & input$database == "gg"){
        genus_more_info(percent_data()[[4]], input_genus)}
      else if (is_genus_only & input$database == "rdp"){
        genus_more_info(percent_data()[[5]], input_genus)}
      else if (input$database == "silva"){
        species_more_info(percent_data()[[6]], input_genus, input_species)
      }
      else if (input$database == "gg"){
        species_more_info(percent_data()[[4]], input_genus, input_species)
      }
      else if (input$database == "rdp"){
        species_more_info(percent_data()[[5]], input_genus, input_species)
      }
      
      v34_query_output(extend_data_v34|>select(genus, species, v3_v4, group)|>mutate(database = rep(input$database), v_region = rep("V3-V4"))|>dplyr::rename(sequence = v3_v4))
      
      output$v_34_coi <- renderUI({
        render_v_region_coi(data_v34, is_genus_only, input_genus, input_species)
      })
      
      exists_data_v34 <- check_bacteria_in_database(is_genus_only, input$database, input_genus, input_species, "v3_v4")
      
      output$v_34_status <-renderUI({if (nrow(exists_data_v34) == 0) HTML("No sequences found in database for V-Region.")
        else {HTML(paste("There are ", as.character(nrow(exists_data_v34)), "Total Sequences Found"))
        }})
      
      # --- V56 Region ---
      data_v56 <- get_taxa_data(input$genus_species, input$database, "V56", percent_data(), input_genus, input_species)
      
      extend_data_v56<-if (is_genus_only & input$database == "silva") {
        genus_more_info(percent_data()[[9]], input_genus)
      } else if (is_genus_only & input$database == "gg"){
        genus_more_info(percent_data()[[7]], input_genus)}
      else if (is_genus_only & input$database == "rdp"){
        genus_more_info(percent_data()[[8]], input_genus)}
      else if (input$database == "silva"){
        species_more_info(percent_data()[[9]], input_genus, input_species)
      }
      else if (input$database == "gg"){
        species_more_info(percent_data()[[7]], input_genus, input_species)
      }
      else if (input$database == "rdp"){
        species_more_info(percent_data()[[8]], input_genus, input_species)
      }
      
      v56_query_output(extend_data_v56|>select(genus, species, v5_v6, group)|>mutate(database = rep(input$database), v_region = rep("V5-V6"))|>dplyr::rename(sequence = v5_v6))
      
      output$v_56_coi <- renderUI({
        render_v_region_coi(data_v56, is_genus_only, input_genus, input_species)
      })
      
      exists_data_v56<- check_bacteria_in_database(is_genus_only, input$database, input_genus, input_species, "v5_v6")
      
      output$v_56_status <-renderUI({if (nrow(exists_data_v56) == 0) HTML("No sequences found in database for V-Region.")
        else {HTML(paste("There are ", as.character(nrow(exists_data_v56)), "Total Sequences Found"))
        }})
      
      # --- V79 Region ---
      data_v79 <- get_taxa_data(input$genus_species, input$database, "V79", percent_data(), input_genus, input_species)
      
      extend_data_v79<-if (is_genus_only & input$database == "silva") {
        genus_more_info(percent_data()[[12]], input_genus)
      } else if (is_genus_only & input$database == "gg"){
        genus_more_info(percent_data()[[10]], input_genus)}
      else if (is_genus_only & input$database == "rdp"){
        genus_more_info(percent_data()[[11]], input_genus)}
      else if (input$database == "silva"){
        species_more_info(percent_data()[[12]], input_genus, input_species)
      }
      else if (input$database == "gg"){
        species_more_info(percent_data()[[10]], input_genus, input_species)
      }
      else if (input$database == "rdp"){
        species_more_info(percent_data()[[11]], input_genus, input_species)
      }
      
      v79_query_output(extend_data_v79|>select(genus, species, v7_v9, group)|>mutate(database = rep(input$database), v_region = rep("V7-V9"))|>dplyr::rename(sequence = v7_v9))
      
      output$v_79_coi <- renderUI({
        render_v_region_coi(data_v79, is_genus_only, input_genus, input_species)
      })
      
      exists_data_v79<- check_bacteria_in_database(is_genus_only, input$database, input_genus, input_species, "v7_v9")
      
      output$v_79_status <-renderUI({if (nrow(exists_data_v79) == 0) HTML("No sequences found in database for V-Region.")
        else {HTML(paste("There are ", as.character(nrow(exists_data_v79)), "Total Sequences Found"))
        }})
      
      end <- Sys.time()
      print(end - start)
    })
    
    # Status message for user
    output$regions_ided <- renderText({
      paste("Query submitted for:", paste(taxa_input, collapse = " "))
    })
  })
  
  data_for_download<-reactive({
    
    dfs<-list(v12_query_output(), 
              v34_query_output(), 
              v56_query_output(), 
              v79_query_output())|>
      compact()
    if (length(dfs) == 0) {
      return(data.frame())
    }
    
    reduce(dfs, full_join)
  })
  
  #Output download data based on input query
  output$download_data <- downloadHandler(
    filename = function() {
      paste0("collision_data_", input$database, "_", input$taxa_of_interest, "_", input$percent, ".csv", sep = "")
    },
    content = function(file) {
      write.csv(data_for_download(), file, row.names = FALSE)
    })
  
  #Output data dictionary for user convenience 
  output$data_dictionary <- renderUI({HTML("
                                      <ul>
                                        <li><strong>genus:</strong> Genus</li>
                                        <li><strong>species:</strong> Species</li>
                                        <li><strong>sequence:</strong> The isolated part of the 16S sequence for the hypervariable region</li>
                                        <li><strong>group:</strong> The group that is colliding with one another (has identical sequences)</li>
                                        <li><strong>database:</strong> The database used</li>
                                        <li><strong>v_region:</strong> The hypervariable region isolated for the collision</li>
                                      </ul>")})
  
}

#Run app
shinyApp(ui,server,options=list(height=900))
