#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

# Link to project results: https://ergunyagmurkaya-ngdprppppc-relative-to-gm.share.connect.posit.cloud

# Reference: Git Set-Up: https://happygitwithr.com/

# getwd()
library(shiny)
library(shinythemes)
library(DT)
library(readxl)
library(dplyr)
library(ggplot2)
library(ggrepel)
library(tidyverse)
library(rhandsontable)
library(shinyjs)
library(later)


# CHAPTER 1: Most Common Variables - Country GDP per Capita & Pop, Total GDP & Pop, Mean Prod per Capita #

data <- read_xlsx("WEOOct2026all.xlsx", "Countries")
data1 <- data %>% filter (INDICATOR.ID %in% c ("NGDPRPPPPC","LP") )

years <- as.character(1980:2025)
df1 <- data1  %>% select( COUNTRY.ID, INDICATOR.ID,  all_of(years))
df1_gdppc <- df1 %>% filter (INDICATOR.ID == "NGDPRPPPPC")
df1_pop <- df1 %>% filter (INDICATOR.ID == "LP") %>% subset()



# NGDPRPPP is not available to me through WEO, so I calculate it by multiplying NGDPRPPPPC and LP.
NGDPRPPP <- data.frame(matrix(ncol=48, nrow=197))
colnames(NGDPRPPP) <- c("COUNTRY.ID","INDICATOR.ID", years)
NGDPRPPP [,1] <- df1_gdppc[,1]
NGDPRPPP [,2] <- "NGDP"
NGDPRPPP [,3:48] <- mapply('*', df1_gdppc[3:48], df1_pop[3:48]) # Multiplication

TotalGDP <- data.frame(matrix(ncol=48, nrow=1)) # Empty Row Vector for TotalGDP
colnames(TotalGDP) <- c("COUNTRY.ID","INDICATOR.ID", years)
TotalGDP[1:2] <- c("Global","Total GDP")
TotalGDP[3:48] <- colSums(NGDPRPPP[3:48], na.rm = TRUE)

TotalPop <- data.frame(matrix(ncol=48, nrow=1)) # Empty Row Vector for TotalPop
colnames(TotalPop) <- c("COUNTRY.ID","INDICATOR.ID", years)
TotalPop[1:2] <- c("Global","Total Pop")
TotalPop[3:48] <- colSums(df1_pop[3:48], na.rm = TRUE)

MeanPPC <- data.frame(matrix(ncol=48, nrow=3)) # Empty 3x48 Vector for Overall View
colnames(MeanPPC) <- c("COUNTRY.ID","INDICATOR.ID", years)
MeanPPC[1,] <- TotalGDP
MeanPPC[2,] <- TotalPop
MeanPPC[3,1:2] <- c("Global", "Global Mean Prod per Capita")
MeanPPC[3,3:48] <- as.numeric( MeanPPC[1,3:48] / MeanPPC[2,3:48]) # Total GDP / Total Pop


# Some other variables
selected_pop10 <- df1_pop[order(df1_pop[[48]], decreasing = TRUE, na.last = NA)[1:10], ]
# 10 countries with the most populations in 2025

unique_countries2 <- unique(data1[, c("COUNTRY.ID", "COUNTRY")]) %>% 
  arrange(COUNTRY.ID)
new_row <- data.frame(COUNTRY.ID = "GM",  COUNTRY = "Global Mean" )  
unique_countries1 <- bind_rows( new_row, unique_countries2)
# View(unique_countries1)

# For Chapter 2
MeanPPCv2 <- MeanPPC
MeanPPCv2[3,1:2] <- c("GM", "NGDPRPPPPC")
combined_gdppc <- bind_rows(df1_gdppc, MeanPPCv2[3,])

# For Chapter 2
NGDPPC_long <- combined_gdppc %>%
  pivot_longer(cols = 3:48, names_to = "year", names_transform = list(year = as.integer), values_to = "gdppc") %>%
  mutate(year = as.numeric(year)) 

# For Chapter 3
RelativeNGDPPC <- data.frame(matrix(ncol=48, nrow=197))
RelativeNGDPPC [1:197,1] <- df1_pop[,1] # Country Names to the first Column
RelativeNGDPPC [1:197,2] <- "Relative GDP per Capita"
RelativeNGDPPC [1:197,3:48] <- as.numeric(mapply('/', df1_gdppc[3:48], MeanPPC[3,3:48]))
colnames(RelativeNGDPPC) <- c("COUNTRY.ID","INDICATOR.ID", years)

# For Chapter 3
RelativeNGDPPC_long <- RelativeNGDPPC %>%
  pivot_longer(
    cols = 3:48,
    names_to = "year",
    names_transform = list(year = as.integer),
    values_to = "rngdppc"
  ) %>%
  mutate(year = as.numeric(year))

# END OF CHAPTER 1 # 



# Define UI with css                                                              ### UI
ui <- fluidPage(
    theme = shinytheme ("spacelab"),
    shinyjs::useShinyjs(),
    tags$head(
      tags$link(
        rel = "stylesheet",
        type = "text/css",
        href = "NGDPRPPPPC_Relative_to_GM.css"
      )),

    # Application title
    titlePanel("NGDPRPPPPC Relative to GM"),
    
    #Navbar
    navbarPage ("Tabs:",
      
      tabPanel("Info",
               h2("Disclaimer", style = "text-align: center;"),
               p("This Shiny App is made for learning purposes. It may contain mistakes. Work in progress..", br(), "Data received from IMF Database at 29.10.2026.", br(), 
                "R Code can be found at: https://github.com/ergunyagmurkaya/NGDPRPPPPC_Relative_to_GM .", br(),
                "The table and the graphs are loaded usually in 20 seconds." ),
               h2("ID, Name and Descriptions for Used IMF-Indicators", style = "text-align: center; margin-top: 50px;"),
               h3("NGDPRPPPPC"),
               h4("Gross domestic product (GDP), Constant prices, Per capita, purchasing power parity (PPP) international dollar, ICP benchmark 2021"),
               p("Gross domestic product reflects the total income earned through the production of goods and services in an economic territory during an accounting period. It can be measured in three different ways: using either the expenditure approach, the income approach, or the production approach.  Values that have had the effect of price changes removed, expressed as time series in constant prices (fixed base) or chain-linked volume terms, or as non-time series in previous year's prices Average income or economic output per person adjusted for cost-of-living differences between countries, expressed in international dollars. ICP benchmark 2021"),
               h3("LP", style = "margin-top: 20px;"),
               h4("Population, Persons for countries / Index for country groups"),
               p("The total number of people living in a specific area or country. Persons for countries / Index for country groups"),
               h2("Methods", style = "text-align: center; margin-top: 50px;"),
               p("GM - Global Mean:", br(), "I multiplied NGDPRPPPPC with LP for each year and for each country, called it NGDPRPPP.", br(),
                  "I summed NGDPRPPP for each year, called it TotalGDP.", br(),
                  "I summed LP for each year, called it TotalPop.", br(),
                  "I divided TotalGDP to TotalPop for each year, called it MeanPPC - Mean Production per Capita / later called it GM - Global Mean.", br(),
                  "The empty values are not filled. I see that as a possible cause of error, but I didn't filled them with estimations, because I need to check first which country founded in which year.", br(), 
                  "In the tab 'NGDPRPPPPC and GM', I visualize that GM among countries' GDP per Capita over the years.", br(),
                  "Later I divide each NGDPRPPPPC to GM for each year, creating the NGDPRPPPPC relative to GM.", br(),
                  "In the tab 'NGDPRPPPPC Relative to GM (GM = 1)', I visualize that GDP per Capita relative to GM, and GM as base = 1.",br(),br(),
                  "The top 10 most populous countries are selected based on the populations in 2025."),
               h2("Link to Raw Data:", style = "text-align: center; margin-top: 50px;"), 
               p("https://data.imf.org/-/media/iData/External-Storage/Documents/0FA3DC49A04D446E9D69DBEB29979E1C/en/WEOOct2026all.xlsx"),
               a("Click to Download" , href = "https://data.imf.org/-/media/iData/External-Storage/Documents/0FA3DC49A04D446E9D69DBEB29979E1C/en/WEOOct2026all.xlsx"),
               h2("Contact", style = "text-align: center; margin-top: 50px;"),
               p("For any questions you can contact me via email at ergun.yagmurkaya@gmail.com"),
               a("Click to send email", href = "mailto:ergun.yagmurkaya@gmail.com?subject=Question%20about%20the%20Shiny%20app%20NGDPRPPPPC_Relative_to_GM&body=Hello,"),
               br()
               ), # End of tabPanel Info
      
      tabPanel("Table" ,
               h6("This table is for users that want to see the numbers, which are at the right-end of the table, but not want download some or any file. It allows regex, e.g. for AUT and AUS together use in filter: ^(AUS|AUT)$ "),
               DTOutput("mytable", width = "100%", height = "90%") # End of Table
      ),    
      
      tabPanel("NGDPRPPPPC and GM" ,
               sidebarPanel( width = 3,
                             class = "checkbox-scrollable",
                             tags$p("At page-load, the top 10 most populous countries are selected based on the populations in 2025."),
                             tags$h3("Filters:"),
                             checkboxGroupInput(
                               "checkbox_group_1", 
                               "Countries", 
                               choices = setNames(
                                 unique_countries1$COUNTRY.ID,
                                 paste(
                                   unique_countries1$COUNTRY.ID,
                                   unique_countries1$COUNTRY,
                                   sep = " - "
                                 )
                               ),
                               selected = c(selected_pop10$COUNTRY.ID, "GM")
                             ) # End of checkboxGroupInput 
               ), # End of sidebarPanel 
               
               mainPanel( width = 9,
                          h3("NGDPRPPPPC and GM"), 
                          plotOutput("NGDPPC_long")
               ) # End of mainPanel
               
      ), # End of tabPanel NGDPRPPPPC and GM
      
      tabPanel ("NGDPRPPPPC Relative to GM (GM = 1)",
                sidebarPanel( width = 3,
                  class = "checkbox-scrollable",
                  tags$p("At page-load, the top 10 most populous countries are selected based on the populations in 2025."),
                  tags$h3("Filters:"),
                  checkboxGroupInput(
                    "checkbox_group_2", 
                    "Countries", 
                    choices = setNames(
                      unique_countries2$COUNTRY.ID,
                      paste(
                        unique_countries2$COUNTRY.ID,
                        unique_countries2$COUNTRY,
                        sep = " - "
                      )
                    ),
                    selected = selected_pop10$COUNTRY.ID
                  ) # End of checkboxGroupInput 
                ), # End of sidebarPanel 
                
                mainPanel( width = 9,
                  h3("NGDPRPPPPC Relative to GM (GM = 1)"), 
                  plotOutput("RelativeNGDPPC_long")
                ) # End of mainPanel
                
                ), # End of tabPanel NGDPRPPPPC Relative to GM (GM = 1)
                
      tabPanel("Graphs with Input" , 
               sidebarPanel( width = 3,  
                             div( class = "user-input-container",
                               h3 ("Input"),
                               p("Please insert at least two years and values to compare."),
                             rHandsontableOutput("user_input_table", 
                                                 width = "100%",),
                             div (  
                             class = "year-buttons", 
                             actionButton(
                               "add_year",
                               "Add year",
                               icon = icon("plus"),
                               class = "btn-primary"
                             ),
                             actionButton(
                               "delete_year",
                               "Delete year",
                               icon = icon("trash"),
                               class = "btn-danger"
                             ) 
                             ) # End of buttons div.
                             ), # End of user-input div.
                             # Country filter
                             hr(),
                             h3("Filters:"),
                             
                             selectizeInput(
                               inputId = "checkbox_group_3",
                               label = "Countries",
                               choices = setNames(
                                 unique_countries2$COUNTRY.ID,
                                 paste(
                                   unique_countries2$COUNTRY.ID,
                                   unique_countries2$COUNTRY,
                                   sep = " - "
                                 )
                               ),
                               selected = NULL,
                               multiple = TRUE,
                               width = "100%",
                               options = list(
                                 placeholder = "Search and select countries",
                                 plugins = list("remove_button")
                               )
                             )
                             
               ), # End of sidebarPanel

               mainPanel( width = 9, 
                          wellPanel(
                            style = "background-color: #F0F2F5; border: 1px solid #D5D8DC;
                            border-radius: 8px; padding: 15px;",
                            h4("Select comparison method:"),
                            fluidRow(
                              column(width = 6,
                                checkboxInput(
                                  "compare_absolute",
                                  "Compare Absolute Values against Global Mean",
                                  value = TRUE
                                )
                              ),
                              column(
                                width = 6,
                                checkboxInput(
                                  "compare_relative",
                                  "Compare Relative Values against Global Mean",
                                  value = FALSE
                                )
                              )
                            )
                          ),
                          plotOutput(
                            "user_input_graph",
                            height = "700px"
                          )
                          ) # End of MainPanel
      ) # End of tabPanel Graphs with User-Input
      
        
    ) # End of navbarPage My First App
) # End of fluidPage

# Define server logic required to draw a histogram
server <- function(input, output, session) {                                      ### SERVER ###


  #TABLE                                                                          #TABLE

  output$mytable <- 
    renderDT({
    desc_col <- which(names(data) %in% c("INDICATOR.Description","INDICATOR"))
    datatable(data, 
      escape = setdiff(names(data), c("INDICATOR.Description", "INDICATOR")),
      options = list(
        paging = TRUE,
        autoWidth = FALSE,
        scrollX = TRUE,
        scrollY = "600px",
        scrollCollapse = TRUE,
        pageLength = 200,
        dom = 'Bfrtip',
        buttons = c('csv', 'excel'),
        search = list(regex = TRUE),
        columnDefs = list(
          list(
            targets = desc_col,
            render = JS(
        "function(data, type, row, meta) {",
        "return type === 'display' && data.length > 90 ?",
        "'<span title=\"' + data + '\">' + data.substr(0, 90) + '...</span>' : data;",
        "}")
        

    ))),
    extensions = 'Buttons',
    selection = 'multiple',
    filter    = "top"
    )    
})

# Reference:  https://clarewest.github.io/blog/post/making-tables-shiny/
# Reference:  https://stackoverflow.com/questions/51261903/r-shiny-collapse-long-rows-in-data-table

  # GRAPHS                                                                        # GRAPHS

  flag_weighted_palette <- readRDS("flag_weighted_palette.rds")
  all_country_colors <- setNames(
    flag_weighted_palette$unified_hex,
    flag_weighted_palette$iso_alpha3
  )
  # View(all_country_colors)
  all_country_colors["GM"] <- "#345D85" 

 
  ## CHAPTER 2: Visualizing the Countries Together and Global Mean: 
  
  output$NGDPPC_long <- renderPlot({ 
    
    selected_data1 <- NGDPPC_long %>%
      dplyr::filter(COUNTRY.ID %in% input$checkbox_group_1)
    # print(head(selected_data1))
    
    # To get the ISO Codes at the right end of the graph.
    # Get the last observation for each country
    last_values <- NGDPPC_long %>%
      group_by(COUNTRY.ID) %>%
      filter(year == max(year, na.rm = TRUE)) %>%
      ungroup() %>%
      dplyr::filter(COUNTRY.ID %in% input$checkbox_group_1)
    # View(last_values)
    
    # View(NGDPPC_long)
    ggplot(selected_data1, aes(x = year, y = gdppc, color = `COUNTRY.ID`, group = `COUNTRY.ID`)) +
      geom_line() + scale_color_manual(values = all_country_colors) + 
      geom_text_repel( data = last_values, aes( x = year, y = gdppc, label = COUNTRY.ID, color = COUNTRY.ID ),
                       inherit.aes = FALSE, direction = "y", hjust = 0, nudge_x = 1, force = 1, force_pull = 5, box.padding = 0.15, point.padding = 0.1,
                       max.overlaps = Inf, max.iter = 10000, max.time = 2, segment.color = NA, show.legend = FALSE ) +
      scale_x_continuous(expand = expansion(mult = c(0.02, 0.02))  ) +
      coord_cartesian(clip = "off") +
      labs(x = "Year", y = "GDP per Capita and Global Mean", title = "GDP per Capita and Global Mean Prod. per Capita") +
      theme(legend.position = "none")
    # plot.margin = margin(5.5, 35, 5.5, 5.5)
  }, height = 700, res = 96)   

  # END OF CHAPTER 2: Visualizing the Countries Together and Global Mean #
  
  
  ## CHAPTER 3: Visualizing the top Countries Together Relative to Global Mean Base = 1 #
 
  output$RelativeNGDPPC_long <- renderPlot({ 
    
    selected_data2 <- RelativeNGDPPC_long %>%
      dplyr::filter(COUNTRY.ID %in% input$checkbox_group_2)
    # print(head(selected_data2))
    
    # To get the ISO Codes at the right end of the graph.
    # Get the last observation for each country
    last_values <- RelativeNGDPPC_long %>%
      group_by(COUNTRY.ID) %>%
      filter(year == max(year, na.rm = TRUE)) %>%
      ungroup() %>%
      dplyr::filter(COUNTRY.ID %in% input$checkbox_group_2)
    # View(last_values)

    # View(RelativeNGDPPC_long)
    ggplot(selected_data2, aes(x = year, y = rngdppc, color = `COUNTRY.ID`, group = `COUNTRY.ID`)) +
      geom_line() + scale_color_manual(values = all_country_colors) + 
      geom_text_repel( data = last_values, aes( x = year, y = rngdppc, label = COUNTRY.ID, color = COUNTRY.ID ),
        inherit.aes = FALSE, direction = "y", hjust = 0, nudge_x = 1, force = 1, force_pull = 5, box.padding = 0.15, point.padding = 0.1,
        max.overlaps = Inf, max.iter = 10000, max.time = 2, segment.color = NA, show.legend = FALSE ) +
      scale_x_continuous(expand = expansion(mult = c(0.02, 0.02))  ) +
      geom_segment( data = data.frame(
          x = min(selected_data2$year),
          xend = max(selected_data2$year),
          y = 1,
          yend = 1
        ),
        aes(x = x, xend = xend, y = y, yend = yend),
        inherit.aes = FALSE,
        linetype = "dashed",
        color = all_country_colors[["GM"]]
      ) +
      coord_cartesian(clip = "off") +
      labs(x = "Year", y = "GDP per Capita Relative to Global Mean", title = "GDP per Capita relative to Global Mean Prod. per Capita (Base = 1 dashed)") +
      theme(legend.position = "none")
    # plot.margin = margin(5.5, 35, 5.5, 5.5)
  }, height = 700, res = 96)   
  
  # END OF CHAPTER 3: Visualizing the top Countries Together against Global Mean Base = 1 #
  
  ## CHAPTER 4: Visualizing the Graph with User-Input #
  
  
  # Ensure only one comparison option is selected
  
  observeEvent(input$compare_absolute, {
    
    if (isTRUE(input$compare_absolute)) {
      updateCheckboxInput(
        session,
        "compare_relative",
        value = FALSE
      )
    }
    
  })
  
  observeEvent(input$compare_relative, {
    
    if (isTRUE(input$compare_relative)) {
      updateCheckboxInput(
        session,
        "compare_absolute",
        value = FALSE
      )
    }
    
  })
  
  
  # 1. Initial table with two empty rows
  
  user_table <- reactiveVal(
    
    data.frame(
      Year = c(NA_real_, NA_real_),
      Value = c(NA_real_, NA_real_)
    )
    
  )
  
  
  # 2. Display editable table
  
  ## Output Input Table
    
    output$user_input_table <- renderRHandsontable({
      
      table_width <- session$clientData$output_user_input_table_width
      req(table_width, table_width > 1)
      
      year_width <- floor(table_width * 0.375)
      value_width <- table_width - year_width - 1
      
      rhandsontable(
        user_table(),
        rowHeaders = FALSE,
        stretchH = "none",
        overflow = "visible",
        selectCallback = TRUE
      ) %>%
        hot_col(
          "Year",
          format = "0",
          type = "numeric"
        ) %>%
        hot_col(
          "Value",
          format = "0.00",
          type = "numeric"
        ) %>%
        hot_cols(colWidths = c(year_width, value_width)) %>%
        hot_rows(rowHeights = 28)
      
    })
  
  
  # 3. Save user changes automatically
  
  observeEvent(input$user_input_table, {
    
    updated_table <- hot_to_r(input$user_input_table)
    
    current_table <- user_table()
    
    # Update only if the table has actually changed
    if (!identical(updated_table, current_table)) {
      user_table(updated_table)
    }
    
  }, ignoreInit = TRUE)
  
  
  # 4. Add and delete rows
  
  add_year_locked <- reactiveVal(FALSE)
  
  observeEvent(input$add_year, {
    
    # Prevent additional clicks during cooldown
    if (isTRUE(add_year_locked())) {
      return()
    }
    
    add_year_locked(TRUE)
    
    # Disable button
    shinyjs::disable("add_year")
    
    # Add new row
    current_table <- user_table()
    
    new_row <- data.frame(
      Year = NA_real_,
      Value = NA_real_
    )
    
    user_table(
      rbind(current_table, new_row)
    )
    
    # Re-enable button after 5 seconds
    later::later(function() {
      
      # Restore the original Shiny session context
      if (!session$isClosed()) {
        
        shiny::withReactiveDomain(session, {
          
          shinyjs::enable("add_year")
          
          add_year_locked(FALSE)
          
        })
        
      }
      
    }, delay = 0.5)
    
  }, ignoreInit = TRUE)
  
  
  # Store selected row (to delete)
  selected_year_row <- reactiveVal(NULL)
  
  observeEvent(input$user_input_table_select, {
    
    selected <- input$user_input_table_select$select$r
    
    if (!is.null(selected)) {
      selected_year_row(selected)
    }
    
  })
  
  observeEvent(input$delete_year, {
    
    current_table <- user_table()
    
    selected_row <- selected_year_row()
    
    if (is.null(selected_row)) {
      
      showNotification(
        "Please select a year to delete.",
        type = "warning"
      )
      
      return()
    }
    
    # Delete selected row (R indexing starts at 1)
    updated_table <- current_table[-(selected_row), , drop = FALSE]
    
    user_table(updated_table)
    
    selected_year_row(NULL)
    
  }, ignoreInit = TRUE)
  
  
  
  # 5. Create combined graph
  
  output$user_input_graph <- renderPlot({                                       ## OUTPUT USER INPUT GRAPH
    
    # Get valid user observations
    
    user_data <- user_table() %>%
      filter(
        !is.na(Year),
        !is.na(Value)
      )
    
    # Require at least two different years
    
    validate(
      need(
        n_distinct(user_data$Year) >= 2,
        "Please insert at least two different years and their values."
      )
    )
    
    # Calculate year range
    
    min_year <- min(user_data$Year)
    max_year <- max(user_data$Year)
    
    # Combined Data ---
    
    # Get the selected countries
    
    selected_countries <- input$checkbox_group_3
    
    # Require a comparison method
    
    req(
      input$compare_absolute ||
        input$compare_relative
    )
    
    # Determine comparison method
    
    relative_mode <- !isTRUE(input$compare_absolute) &&
      isTRUE(input$compare_relative)
    
    
    # OPTION 1:
    # Compare Input with NGDPRPPPPC and Global Mean
    
    if (!relative_mode) {
      
      data_filtered_t_input_1 <- NGDPPC_long %>%
        filter(
          COUNTRY.ID %in% c("GM", selected_countries),
          year >= min_year,
          year <= max_year
        ) %>%
        select(
          COUNTRY.ID,
          year,
          gdppc
        )
      
      user_data <- user_data %>%
        transmute(
          COUNTRY.ID = "User input",
          year = Year,
          gdppc = Value
        )
      
      combined_data <- bind_rows(
        data_filtered_t_input_1,
        user_data
      )
      
    }
    
    
    # OPTION 2:
    # Compare Input with NGDPRPPPPC Relative to GM and Base = 1
    
    else {
      
      # Filter the selected countries
      
      data_filtered_t_input_2 <- RelativeNGDPPC_long %>%
        filter(
          COUNTRY.ID %in% selected_countries,
          year >= min_year,
          year <= max_year
        ) %>%
        transmute(
          COUNTRY.ID,
          year,
          gdppc = rngdppc
        )
      
      # Extract Global Mean for each year
      
      global_mean <- NGDPPC_long %>%
        filter(
          COUNTRY.ID == "GM",
          year >= min_year,
          year <= max_year
        ) %>%
        select(
          year,
          global_mean = gdppc
        )
      
      # Join user input with Global Mean
      
      user_data <- user_data %>%
        left_join(
          global_mean,
          by = c("Year" = "year")
        )
      
      # Check whether Global Mean is available
      
      validate(
        need(
          all(
            is.finite(user_data$global_mean) &
              user_data$global_mean > 0
          ),
          "Global Mean data is missing or invalid for one or more entered years."
        )
      )
      
      # Convert absolute user input into relative values
      
      user_data <- user_data %>%
        transmute(
          COUNTRY.ID = "User input",
          year = Year,
          gdppc = Value / global_mean
        )
      
      # Combine datasets
      
      combined_data <- bind_rows(
        data_filtered_t_input_2,
        user_data
      )
      
    }
    
    # End of Combined Data ---
    
    # Plot
    
    plot_data <- combined_data

    
    # Get the first observation of each series
    
    first_values <- plot_data %>%
      filter(is.finite(gdppc)) %>%
      group_by(COUNTRY.ID) %>%
      slice_min(year, n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Get the last observation of each series
    
    last_values <- plot_data %>%
      filter(is.finite(gdppc)) %>%
      group_by(COUNTRY.ID) %>%
      slice_max(year, n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Format numerical labels
    
    format_value <- scales::label_number(
      accuracy = if (relative_mode) 0.01 else 1,
      big.mark = ","
    )
    
    
    ggplot(
      plot_data,
      aes(
        x = year,
        y = gdppc,
        color = COUNTRY.ID,
        group = COUNTRY.ID
      )
    ) +
      geom_line(linewidth = 1) +
      geom_point(
        data = plot_data %>%
          filter(COUNTRY.ID == "User input"),
        size = 2
      ) +
      
      
      # Global Mean reference line in relative mode
      {
        if (relative_mode) {
          geom_segment(
            data = data.frame(
              x = min_year,
              xend = max_year,
              y = 1,
              yend = 1
            ),
            aes(
              x = x,
              xend = xend,
              y = y,
              yend = yend,
              color = "GM"
            ),
            inherit.aes = FALSE,
            linetype = "dashed",
            linewidth = 1,
            show.legend = TRUE
          )
        }
      } +
      # End of - Global Mean reference line in relative mode
      
      # Labels for starting values
      
      geom_text_repel(
        data = first_values,
        aes(label = format_value(gdppc)),
        direction = "y",
        hjust = 1,
        nudge_x = -0.02 * (max_year - min_year),
        size = 3.5,
        segment.color = NA,
        show.legend = FALSE
      ) +
      
      # Labels for ending values
      
      geom_text_repel(
        data = last_values,
        aes(label = paste0(
          ifelse(COUNTRY.ID == "User input", "Input", COUNTRY.ID),
          "\n",
          format_value(gdppc)
        )),
        direction = "y",
        hjust = 0,
        nudge_x = 0.02 * (max_year - min_year),
        size = 3.5,
        segment.color = NA,
        show.legend = FALSE
      ) +
      
      scale_color_manual(
        values = c(
          all_country_colors,
          "User input" = "#D55E00"
        ),
        labels = function(x) {
          case_when(
            x == "GM" ~ "Global Mean",
            x == "User input" ~ "Input",
            TRUE ~ x
          )
        }
      ) +
      scale_x_continuous(
        breaks = function(x) {
          b <- pretty(c(min_year, max_year), n = 10)
          b[b == floor(b) & b >= min_year & b <= max_year]
        },
        expand = expansion(mult = c(0.12, 0.20))
      ) +
      
      coord_cartesian(clip = "off") +
      
      labs(
        title = if (relative_mode) {
          "NGDPRPPPPC Relative to GM and Input"
        } else {
          "NGDPRPPPPC, GM and Input"
        },
        
        x = "Year",
        
        y = if (relative_mode) {
          "GDP per Capita Relative to Global Mean"
        } else {
          "GDP per Capita (PPP international dollars)"
        },
        
        color = "Country / Series"
      ) +
      
      theme_minimal() +
      
      theme(
        legend.position = "bottom",
        plot.title = element_text(
          hjust = 0.5,
          face = "bold"
        )
      )
    
  }, height = 700, res = 96)
  
  
  # END OF CHAPTER 4: Visualizing the Graph with User-Input #
  
}

# Run the application 
shinyApp(ui = ui, server = server)


