library(tidyverse)
library(readxl)
library(afcharts)
library(shiny)
library(shinydashboard)
library(plotly)
library(leaflet)
library(sf)
library(dplyr)
library(rnaturalearth)
library(rnaturalearthdata)
library(scales)
library(stringr)
library(DT)


Exportp_2024 <- read_excel("UK Export potential - Fall 2024 (003).xlsx")%>%
  mutate(Year = 2024)

Exportp_2025 <- read_excel("UK Export potential - Fall 2025.xlsx")%>%
  mutate(Year = 2025)

Combined_Exports <- rbind(Exportp_2024, Exportp_2025) %>%
  mutate(HS2 = substr(`Product group code`, 1, 2),
         HS4 = if_else(!str_detect(substr(`Product group code`, 1, 4), "X"),
                       substr(`Product group code`, 1, 4),
                       NA_character_),
         HS6 = if_else(
           !str_detect(substr(`Product group code`, 1, 6), "X"),
           substr(`Product group code`, 1, 6),
           NA_character_)
         )%>%
  mutate(HS6 = if_else(nchar(HS6) == 6,HS6,NA_character_))%>%
  rename(Export_potential = `Export potential ($ thousand)`,
         Static_export_potential = `Static export potential ($ thousand)`,
         Dynamic_export_potential = `Dynamic export potential ($ thousand)`,
         Untapped_potential = `Untapped potential ($ thousand)`,
         Static_untapped_potential = `Static untapped potential ($ thousand)`,
         Dynamic_untapped_potential = `Dynamic untapped potential ($ thousand)`,
         Actual_exports = `Actual exports ($ thousand)`)%>%
  mutate(across(7:13, ~ . / 1000))%>%
  filter(HS2 <= 23)

######### Exchange Rates and Trade Blocs #############

USD_2024 <- (1.2783)
USD_2025 <- (1.3185)

eu_countries <- c(
  "Austria", "Belgium", "Bulgaria", "Croatia", "Cyprus",
  "Czech Republic", "Denmark", "Estonia", "Finland", "France",
  "Germany", "Greece", "Hungary", "Ireland", "Italy",
  "Latvia", "Lithuania", "Luxembourg", "Malta", "Netherlands",
  "Poland", "Portugal", "Romania", "Slovakia", "Slovenia",
  "Spain", "Sweden"
)

CPTPP_countries <- c(
  "Australia", "Brunei", "Canada", "Chile", "Japan",
  "Malaysia", "Mexico", "New Zealand", "Peru",
  "Singapore", "Vietnam"
)

GCC_countries <- c(
  "Bahrain", "Kuwait", "Oman",
  "Qatar", "Saudi Arabia", "United Arab Emirates"
)

MERCOSUR_countries <- c(
  "Argentina", "Bolivia", "Brazil", "Paraguay", "Uruguay"
)

ASEAN_countries <- c(
  "Brunei", "Cambodia", "Indonesia", "Laos",
  "Malaysia", "Myanmar", "Philippines",
  "Singapore", "Thailand", "Vietnam"
)

EFTA_countries <- c(
  "Iceland", "Liechtenstein",
  "Norway", "Switzerland"
)

USMCA_countries <- c(
  "Canada", "Mexico", "United States"
)

RCEP_countries <- c(
  "Australia", "Brunei", "Cambodia", "China",
  "Indonesia", "Japan", "Laos", "Malaysia",
  "Myanmar", "New Zealand", "Philippines",
  "Singapore", "South Korea", "Thailand",
  "Vietnam"
)

African_Continental_Free_Trade_Area <- c(
  "Algeria", "Angola", "Benin", "Botswana", "Burkina Faso",
  "Burundi", "Cameroon", "Cape Verde", "Central African Republic",
  "Chad", "Comoros", "Congo", "Democratic Republic of the Congo",
  "Djibouti", "Egypt", "Equatorial Guinea", "Eritrea",
  "Eswatini", "Ethiopia", "Gabon", "Gambia", "Ghana",
  "Guinea", "Guinea-Bissau", "Ivory Coast", "Kenya",
  "Lesotho", "Liberia", "Libya", "Madagascar", "Malawi",
  "Mali", "Mauritania", "Mauritius", "Morocco", "Mozambique",
  "Namibia", "Niger", "Nigeria", "Rwanda",
  "Sao Tome and Principe", "Senegal", "Seychelles",
  "Sierra Leone", "Somalia", "South Africa", "South Sudan",
  "Sudan", "Tanzania", "Togo", "Tunisia",
  "Uganda", "Zambia", "Zimbabwe"
)

############ Map Data  ##############

Map_data <- Combined_Exports %>%
  group_by(Year, `Sub-region`) %>%
  summarise(
    export_potential = sum(Export_potential, na.rm = TRUE),
    .groups = "drop")

world <- ne_countries(
  scale = "medium",
  returnclass = "sf"
)

world <- world %>%
  mutate(
    DBT_Region = case_when(
      
      subregion == "Caribbean" ~ "Caribbean",
      
      subregion == "Northern America" ~ "North America",
      
      subregion %in% c(
        "Central America",
        "South America"
      ) ~ "South & Central America",
      
      subregion %in% c(
        "Western Europe",
        "Northern Europe",
        "Southern Europe"
      ) ~ "EU & West Europe",
      
      subregion %in% c(
        "Eastern Europe",
        "Central Asia"
      ) ~ "East Europe & Central Asia",
      
      subregion == "Eastern Asia" ~ "East Asia",
      
      subregion == "South-Eastern Asia" ~ "Southeast Asia",
      
      subregion == "Southern Asia" ~ "South Asia",
      
      subregion == "Western Asia" ~ "Middle East",
      
      subregion == "Eastern Africa" ~ "Eastern Africa",
      
      subregion == "Middle Africa" ~ "Central Africa",
      
      subregion == "Western Africa" ~ "Western Africa",
      
      subregion == "Northern Africa" ~ "Northern Africa",
      
      subregion == "Southern Africa" ~ "Southern Africa",
      
      subregion %in% c(
        "Australia and New Zealand",
        "Melanesia",
        "Micronesia",
        "Polynesia"
      ) ~ "Pacific",
      
      TRUE ~ NA_character_
    )
  )

dbt_regions_sf <- world %>%
  filter(!is.na(DBT_Region)) %>%
  group_by(DBT_Region) %>%
  summarise() %>%
  st_make_valid()

dbt_regions_sf <- dbt_regions_sf %>%
  st_make_valid() %>%
  st_wrap_dateline(options = c("WRAPDATELINE=YES"))


###################  APP ######################
custom_value_box <- function(title, value) {
  div(class = "value-box",
      div(class = "value-box-title", title),
      div(class = "value-box-value", value)
  )
}

ui <- fluidPage(
  
  # Custom CSS for styling
  tags$head(
    tags$style(HTML("

      body {
        background: #f8f9fb;
      }
      
      /* Hero section */
      
      .hero {
      text-align: center;
      padding: 60px 40px;
      margin: 30px auto 40px auto;
      background: white;
      border: 3px solid #600475;
      border-radius: 24px;
      max-width: 1200px;
      box-shadow: 0 2px 12px rgba(0,0,0,0.06);
      }
      
      .hero-title {
      font-size: 3rem;
      font-weight: 700;
      color: #1f2937;
      margin-bottom: 15px;
      }
      
      .hero-subtitle {
      font-size: 1.5rem;
      line-height: 1.7;
      color: #6b7280;
      max-width: 900px;
      margin: 0 auto;
      }
      
      
      /* Analysis containers */
      
      .analysis-card {
      background: white;
      border: 3px solid #600475;
      border-radius: 24px;
      padding: 30px;
      margin: 0 auto 30px auto;
      max-width: 1200px;
      box-shadow: 0 2px 12px rgba(0,0,0,0.06);
      }
      
      .section-title {
      font-size: 2.5rem;
      font-weight: 600;
      color: #1f2937;
      margin-bottom: 10px;
      padding-left: 15px;
      border-left: 5px solid #600475;
      }
      
      .section-description {
      color: #6b7280;
      font-size: 1.5rem;
      line-height: 1.6;
      margin-bottom: 25px;
      }
      
      .subsection-title {
      font-size: 1.8rem;
      font-weight: 600;
      color: #1f2937;
      margin: 25px 0 15px 0;
      padding-left: 12px;
      border-left: 4px solid #600475;
      }
      
      /* Inputs */
      
      .control-section {
      margin-bottom: 25px;
      }
      
      .value-box {
      background: white;
      border: 3px solid #600475;
      border-radius: 16px;
      padding: 20px 25px;
      text-align: center;
      box-shadow: 0 2px 12px rgba(0,0,0,0.06);
      }

      .value-box-title {
      font-size: 1.5rem;
      color: #6b7280;
      margin-bottom: 8px;
      }

      .value-box-value {
      font-size: 2.2rem;
      font-weight: 700;
      color: #012169;
      } 

      /* Footer section styles */
      
      .footer-section {
        margin-top: 50px;
        padding-top: 30px;
        border-top: 3px solid #012169;
      }
      
      .footer-content {
        color: #666;
        font-size: 0.9em;
        line-height: 1.6;
      }
      
      .footer-heading {
        color: #012169;
        font-weight: 600;
        margin-bottom: 15px;
      }
      "))
  ),
  
  div(
    class = "hero",
    h1(class = "hero-title",
       "UK Export Potential"
    ),
    
    p(
      class = "hero-subtitle",
      "The aim of this dashboard is show UK Export Potential of agrifood products."
    )
  ),
  
  div( ### Title and description ####
       class = "analysis-card",
       h2(class = "section-title",
          "UK Export potential"),
       p(class = "section-description",
         "The Map shows the UK export potential based on regional sub-group."),
         
       div(style = "width: 300px; margin-bottom: 15px;",
           
           fluidRow(
             column(
               12,
               sliderInput(
                 "year",
                 "Year",
                 min = 2024,
                 max = 2025,
                 value = 2025,
                 step = 1,
                 sep = ""
               )
             ),
             
             column(
               12,
               radioButtons(
                 inputId = "currency",
                 label = "Select Currency:",
                 choices = c(
                   "USD ($)" = "USD",
                   "GBP (£)" = "GBP"
                 ),
                 selected = "GBP",
                 inline = TRUE
               )
             )
           )#close fluid
 
       ),
           
       leafletOutput("export_map" ,width = "100%" ,height = "700px"),
       
       br(),
       
       tabItem(
         tabName = "trading_blocs",
         
         p(style = "font-size: 16px;",
           "Most the UK's agrifood export potential can be found in the EU."),
         br(),
         
         fluidRow(
           box(
             width = 3,
             sliderInput(
               "bloc_year",
               "Year",
               min = min(Combined_Exports$Year),
               max = max(Combined_Exports$Year),
               value = max(Combined_Exports$Year),
               step = 1,
               sep = ""
             ),
             radioButtons(
               inputId = "Bloc_currency",
               label = "Select Currency:",
               choices = c(
                 "USD ($)" = "USD",
                 "GBP (£)" = "GBP"
               ),
               selected = "GBP",
               inline = TRUE
             )
           )
         ),
         
         fluidRow(
           box(
             width = 12,
             plotlyOutput("bloc_chart", height = "400px")
           )
         )
       )
       ), #close div
  
  div( ### Title and description ####
       class = "analysis-card",
       h2(class = "section-title",
          "Export potential breakdown by country"),
       p(class = "section-description",
         "Select a country from the dropdown to investigate UK export potential."),
       
       fluidRow(
         
         column(
           3,
           sliderInput(
             "country_year",
             "Year",
             min = min(Combined_Exports$Year),
             max = max(Combined_Exports$Year),
             value = max(Combined_Exports$Year),
             step = 1,
             sep = ""
           )
         ),
         
         column(
           3,
           selectInput(
             "country",
             "Select Market",
             choices = sort(unique(Combined_Exports$Market)),
             selected = "Australia"
           )
         ),
         column(
           3,
           radioButtons(
             inputId = "country_currency",
             label = "Select Currency:",
             choices = c(
               "USD ($)" = "USD",
               "GBP (£)" = "GBP"
             ),
             selected = "GBP",
             inline = TRUE
           )
         )
         ),

       plotlyOutput("top_hs2",width = "100%" ,height = "500px"),
       
       downloadButton(
         "download_hs2",
         "Download CSV"
       )

  ), #close Div
  
  div( ### Title and description ####
       class = "analysis-card",
       h2(class = "section-title",
          "Product Code Search"),
       p(class = "section-description",
         "Select a HS2, HS4 or HS6 code "),
       
       fluidRow(
         
         column(
           3,
           sliderInput(
             "product_year",
             "Year",
             min = min(Combined_Exports$Year),
             max = max(Combined_Exports$Year),
             value = max(Combined_Exports$Year),
             step = 1,
             sep = ""
           )
         ),
         
         column(
           3,
           selectInput(
             "product_level",
             "Product Classification",
             choices = c("HS2", "HS4", "HS6"),
             selected = "HS2"
           )
         ),
         
         column(
           3,
           uiOutput("product_code_ui")
         ),
         
         column(
           3,
           radioButtons(
             inputId = "product_currency",
             label = "Select Currency:",
             choices = c(
               "USD ($)" = "USD",
               "GBP (£)" = "GBP"
             ),
             selected = "USD",
             inline = TRUE
           )
         )
       ),
       
       fluidRow(
         
         column(
           3,
           
           selectInput(
             "pivot_rows",
             "Group Rows By",
             choices = c("Market", "HS2", "HS4", "HS6", "Year"),
             selected = "Market",
             multiple = TRUE
           ),
           
           selectInput(
             "pivot_columns",
             "Pivot Columns By",
             choices = c("None", "Market", "HS2", "HS4", "HS6", "Year"),
             selected = "None"
           ),
           
           selectInput(
             "pivot_measure",
             "Value",
             choices = c(
               "Export Potential" = "Export_potential"
             )
           ),
           
           selectInput(
             "pivot_calculation",
             "Calculation",
             choices = c(
               "Sum" = "sum",
               "Average" = "mean"
             )
           ),
           
           downloadButton(
             "download_pivot",
             "Download CSV"
           )
         ),
         
         column(
           9,
           
           DTOutput("product_pivot_table")
           
         )
         
       ),
       
       plotlyOutput(
         "product_country_chart",
         height = "500px"
       ),
       
       downloadButton(
         "download_product_country",
         "Download CSV"
       )

       
  ), #close Div
  
  div( ### Title and description ####
       class = "analysis-card",
       h2(class = "section-title",
          "Export Ratios"),
       p(class = "section-description",
         "Select ratios of export potential by country etc "),
       
       fluidRow(
         
         column(
           3,
           selectInput(
             inputId = "potential_measure",
             label = "Select Export Potential Measure:",
             choices = c(
               "Total Export Potential" = "Export_potential",
               "Static Export Potential" = "Static_export_potential",
               "Dynamic Export Potential" = "Dynamic_export_potential"
             ),
             selected = "ratio_total"
           )
         ),
         
         column(
           3,
           sliderInput(
             "ratio_year",
             "Year",
             min = min(Combined_Exports$Year),
             max = max(Combined_Exports$Year),
             value = max(Combined_Exports$Year),
             step = 1,
             sep = ""
           )
         )
       ),#clode fluid row
       
       plotlyOutput("ratio_scatter",height = "600px")
       
  ) #close Div
  
) #close UI

server <- function(input, output, session) {
  
  ############ MAP TAP ####################
  
  map_filtered <- reactive({
    
    req(input$year, input$currency)
    
    exchange_rate <- case_when(
      as.character(input$year) == "2024" ~ USD_2024,
      as.character(input$year) == "2025" ~ USD_2025,
      TRUE ~ 1
    )
    
    Map_data %>%
      filter(Year == input$year) %>%
      mutate(
        export_potential = if (input$currency == "GBP") {
          export_potential / exchange_rate
        } else {
          export_potential
        }
      )
    
    
  })
  
  map_data <- reactive({
    
    dbt_regions_sf %>%
      left_join(
        map_filtered(),
        by = c("DBT_Region" = "Sub-region")
      )
  })
  
  output$export_map <- renderLeaflet({
    
    leaflet(dbt_regions_sf) %>%
      addTiles()%>%
      setView(
        lng = 10,
        lat = 40,
        zoom = 2.2
      )
    
  })
  
  observe({
    
    df <- map_data()
    
    currency_symbol <- if (input$currency == "GBP") "£" else "$"
    
    pal <- colorNumeric(
      palette = "YlOrRd",
      domain = log10(df$export_potential + 1),
      na.color = "#F0F0F0"
    )
    
    leafletProxy("export_map", data = df) %>%
      clearShapes() %>%
      clearControls() %>%
      addPolygons(
        fillColor = ~pal(log10(export_potential + 1)),
        fillOpacity = 0.8,
        color = "white",
        weight = 1,
        popup = ~paste0(
          "<b>", DBT_Region, "</b><br>",
          "Export Potential: ", currency_symbol,
          scales::comma(round(export_potential)),
          " million"
        )
      ) %>%
      addLegend(
        position = "bottomright",
        pal = pal,
        values = ~log10(export_potential + 1),
        title = paste0("Export Potential (", currency_symbol, "m)")
      )
    
  })
  
  #############  BLOC ####################
  
  bloc_data <- reactive({
    
    Combined_Exports %>%
      mutate(
        Trading_Bloc = case_when(
          Market %in% eu_countries ~ "EU",
          Market %in% CPTPP_countries ~ "CPTPP",
          Market %in% GCC_countries ~ "GCC",
          Market %in% MERCOSUR_countries ~ "MERCOSUR",
          Market %in% ASEAN_countries ~ "ASEAN",
          Market %in% EFTA_countries ~ "EFTA",
          Market %in% USMCA_countries ~ "USMCA",
          Market %in% RCEP_countries ~ "RCEP",
          Market %in% African_Continental_Free_Trade_Area ~ "AfCFTA",
          TRUE ~ "Other"
        )
      ) %>%
      filter(Year == input$bloc_year) %>%
      mutate(Value = case_when(
          input$Bloc_currency == "GBP" & Year == 2024 ~ Export_potential / USD_2024,
          input$Bloc_currency == "GBP" & Year == 2025 ~ Export_potential / USD_2025,
          TRUE ~ Export_potential)) %>%
      group_by(Trading_Bloc) %>%
      summarise(
        Value = sum(Value, na.rm = TRUE),
        .groups = "drop"
      )%>%
      arrange(desc(Value))
    
  })
  
  group_colors <- c(
    "EU" = "#12436D",
    "GCC" = "#28A197",
    "MERCOSUR" = "#801650",
    "CPTPP" = "#F46A25",
    "ASEAN" = "#3D3D3D",
    "EFTA" = "#A285D1",
    "USMCA" = "#2B8CC4",
    "RCEP" = "#76B7B2",
    "AfCFTA" = "#49B090",
    "Other" = "#B1B4B6"
  )
  
  
  output$bloc_chart <- renderPlotly({
    
    plot_data <- bloc_data() %>%
      arrange(desc(Value))
    
    currency_symbol <- if (input$Bloc_currency == "GBP") "£" else "$"
    
    plot_ly(
      data = plot_data,
      x = ~Value,
      y = ~reorder(Trading_Bloc, Value),
      type = "bar",
      orientation = "h",
      color = ~Trading_Bloc,
      colors = group_colors,
      hovertemplate = paste(
        "<b>%{y}</b><br>",
        "Export Potential: ", currency_symbol,"%{x:,.0f}m",
        "<extra></extra>"
      )
    ) %>%
      layout(
        title = list(
          text = "UK Agrifood Export Potential by Trading Bloc"
        ),
        xaxis = list(
          title = paste0("Export Potential (", currency_symbol, "m)"),
          separatethousands = TRUE
        ),
        yaxis = list(
          title = ""
        ),
        showlegend = FALSE,
        margin = list(
          l = 100,
          r = 20,
          t = 50,
          b = 50
        ),
        plot_bgcolor = "white",
        paper_bgcolor = "white"
      )
    
  })
  
  #################### By Country #########################
  
  country_data <- reactive({
    
    Combined_Exports %>%
      filter(
        Market == input$country,
        Year == input$country_year
      ) %>%
      mutate(Value = case_when(
          input$country_currency == "GBP" & Year == 2024 ~ Export_potential / USD_2024,
          input$country_currency == "GBP" & Year == 2025 ~ Export_potential / USD_2025,
          TRUE ~ Export_potential
        )) %>%
      group_by(HS2) %>%
      summarise(
        Export_Potential = sum(Value, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      arrange(desc(Export_Potential))
    
  })
  
  output$top_hs2 <- renderPlotly({
    
    plot_data <- country_data()
    
    currency_symbol <- if (input$country_currency == "GBP") "£" else "$"
    
    plot_ly(
      data = plot_data,
      type = "treemap",
      labels = ~HS2,
      values = ~Export_Potential,
      parents = "",
      texttemplate = paste0(
        "<b>%{label}</b><br>",
        currency_symbol,"%{value:.1f}m<br>",
        "%{percentRoot:.1%}"),
      marker = list(
        colors = ~Export_Potential,
        colorscale = list(
          c(0, "#D8E6F3"),
          c(1, "#12436D")
        )
      ),
      hovertemplate = paste0(
        "<b>HS2 Code:</b> %{label}<br>",
        "<b>Export Potential:</b> ",
        currency_symbol,"%{value:,.0f}m<br>",
        "<b>Share:</b> %{percentRoot:.1%}",
        "<extra></extra>"
      )
    ) %>%
      layout(
        title = paste(
          "HS2 Export Opportunities -",
          input$country
        ),
        margin = list(
          l = 20,
          r = 20,
          t = 60,
          b = 20
        ),
        paper_bgcolor = "white"
      )
    
  })

  output$download_hs2 <- downloadHandler(
    
    filename = function() {
      paste0(
        "top_hs2_",
        input$country,
        ".csv"
      )
    },
    
    content = function(file) {
      
      write.csv(
        country_data(),
        file,
        row.names = FALSE
      )
      
    }
    
  )
  ################## Product Code Search ######################
  
  output$product_code_ui <- renderUI({
    
    codes <- Combined_Exports %>%
      filter(!is.na(.data[[input$product_level]])) %>%
      pull(.data[[input$product_level]]) %>%
      unique() %>%
      sort()
    
    selectInput(
      "product_code",
      "Product Code",
      choices = codes,
      selected = codes[1]
    )
    
  })
  
  pivot_data <- reactive({
    
    req(input$pivot_rows)
    req(input$product_year)
    req(input$product_currency)
    
    data <- Combined_Exports %>%
      
      filter(
        Year == input$product_year
      ) %>%
      
      mutate(
        Value = case_when(
          input$product_currency == "GBP" & Year == 2024 ~
            Export_potential / USD_2024,
          
          input$product_currency == "GBP" & Year == 2025 ~
            Export_potential / USD_2025,
          
          TRUE ~ Export_potential
        )
      )
    
    # Determine grouping variables
    rows <- input$pivot_rows
    
    columns <- if (input$pivot_columns == "None") {
      character(0)
    } else {
      input$pivot_columns
    }
    
    groups <- unique(c(rows, columns))
    
    # Aggregate
    if (input$pivot_calculation == "sum") {
      
      data <- data %>%
        group_by(across(all_of(groups))) %>%
        summarise(
          Export_Potential = sum(Value, na.rm = TRUE),
          .groups = "drop"
        )
      
    } else {
      
      data <- data %>%
        group_by(across(all_of(groups))) %>%
        summarise(
          Export_Potential = mean(Value, na.rm = TRUE),
          .groups = "drop"
        )
      
    }
    
    # Pivot into columns if selected
    if (length(columns) > 0) {
      
      data <- data %>%
        pivot_wider(
          names_from = all_of(columns),
          values_from = Export_Potential,
          values_fill = 0
        )
      
    }
    
    data
    
  })
  
  output$product_pivot_table <- renderDT({
    
    datatable(
      pivot_data(),
      
      extensions = "Buttons",
      
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        dom = "Bfrtip",
        buttons = c("copy", "csv", "excel")
      ),
      
      rownames = FALSE,
      
      filter = "top"
      
    )
    
  })
  
  output$download_pivot <- downloadHandler(
    
    filename = function() {
      
      paste0(
        "export_potential_pivot_",
        input$product_year,
        "_",
        input$product_currency,
        ".csv"
      )
      
    },
    
    content = function(file) {
      
      write.csv(
        pivot_data(),
        file,
        row.names = FALSE
      )
      
    }
    
  )
  
  ############### Ratios ##################
  
  Ratio_data <- reactive({
    
    req(input$potential_measure)
    req(input$ratio_year)
    
    Combined_Exports %>%
      filter(Year == input$ratio_year) %>%
      group_by(Market,HS2) %>%
      summarise(
        Actual_total = sum(Actual_exports, na.rm = TRUE),
        Potential_total = sum(
          .data[[input$potential_measure]],
          na.rm = TRUE
        ),
        .groups = "drop")%>%
      group_by(Market) %>%
      summarise(
        Actual_total = sum(Actual_total),
        Potential_total = sum(Potential_total),
        .groups = "drop"
      ) %>%
      mutate(
        Ratio_total = 100 * Actual_total /
          na_if(Potential_total, 0)
      )
    
  })
  
  output$ratio_scatter <- renderPlotly({
    
    measure_label <- switch(
      input$potential_measure,
      "Export_potential" = "Total Export Potential",
      "Static_export_potential" = "Static Export Potential",
      "Dynamic_export_potential" = "Dynamic Export Potential"
    )
    
    plot_ly(
      data = Ratio_data(),
      x = ~Potential_total,
      y = ~Ratio_total,
      type = "scatter",
      mode = "markers",
      text = ~paste0(
        "Country: ", Market,
        "<br>", measure_label, ": $", round(Potential_total, 1),
        "<br>Actual Exports: $", round(Actual_total, 1),
        "<br>Ratio: ", round(Ratio_total, 1), "%"
      ),
      hoverinfo = "text",
      marker = list(
        size = 10,
        color = "#12436D",
        opacity = 0.7
      )
    ) %>%
      layout(
        title = paste("UK Agrifood", measure_label, "by Country"),
        xaxis = list(
          title = paste0(measure_label, " ($ thousand)"),
          tickformat = ","
        ),
        yaxis = list(
          title = paste0("Actual Exports / ", measure_label, " (%)"),
          ticksuffix = "%"
        ),
        margin = list(t = 50, l = 80, r = 20, b = 70)
      )
    
  })
  
}

shinyApp(ui = ui, server = server)