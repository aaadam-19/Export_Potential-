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

################## Countries and Blocs ######################

trade_blocs <- list(
  "EU" = eu_countries,
  "CPTPP" = CPTPP_countries,
  "GCC" = GCC_countries,
  "MERCOSUR" = MERCOSUR_countries,
  "ASEAN" = ASEAN_countries,
  "EFTA" = EFTA_countries,
  "USMCA" = USMCA_countries,
  "RCEP" = RCEP_countries,
  "AfCFTA" = African_Continental_Free_Trade_Area
)

# Countries available in your dataset
countries <- Combined_Exports %>%
  filter(!is.na(Market)) %>%
  distinct(Market) %>%
  pull(Market) %>%
  sort()

# Combine countries and blocs into one dropdown
market_choices <- c(
  "Countries" = list(countries),
  "Trading Blocs" = list(names(trade_blocs))
)

# Map display labels to actual dataset columns
product_fields <- c(
  "HS2" = "HS2",
  "HS4" = "HS4",
  "HS6" = "HS6",
  "Sub-sector" = "Sub-sector"
)

measure_fields <- c(
  "Actual exports" = "Actual_exports",
  "Export potential" = "Export_potential",
  "Static Export potential" = "Static_export_potential",
  "Dynamic export potential" = "Dynamic_export_potential"
  )

# These two are calculated, not read directly from a column:
# Utilisation = Actual exports / Export potential
# Market share = Market export potential / global export potential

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
       
       ################## Product Pivot Explorer UI ######################
       
       fluidRow(
         
         column(
           3,
           
           selectInput(
             "product_year",
             "Year",
             choices = sort(unique(Combined_Exports$Year)),
             selected = max(Combined_Exports$Year)
           ),
           
           radioButtons(
             "product_currency",
             "Currency",
             choices = c("USD", "GBP"),
             selected = "USD",
             inline = TRUE
           ),
           
           selectInput(
             "product_level",
             "Product Classification",
             choices = product_fields
           ),
           
           uiOutput("product_code_ui"),
           
           selectizeInput(
             "selected_markets",
             "Countries and Blocs",
             choices = market_choices,
             selected = NULL,
             multiple = TRUE,
             options = list(
               placeholder = "Select countries or trading blocs"
             )
           ),

           selectInput(
             "pivot_measure",
             "Measure",
             choices = c(
               measure_fields,
               "Utilisation (%)" = "utilisation",
               "Market share of global potential (%)" = "market_share"
             ),
             selected = "Export_potential"
           ),
           
           selectInput(
             "pivot_rows",
             "Pivot Rows",
             choices = c(
               product_fields,
               "Country" = "Market",
               "Countries and Blocs" = "Market_Group"
             ),
             selected = "HS2"
           ),
           
           selectInput(
             "pivot_columns",
             "Pivot Columns",
             choices = c(
               "None" = "None",
               product_fields,
               "Country" = "Market",
               "Countries and Blocs" = "Market_Group"
             ),
             selected = "Market_Group"
           ),
           
           selectInput(
             "pivot_calculation",
             "Aggregation",
             choices = c(
               "Sum" = "sum",
               "Average" = "mean"
             ),
             selected = "sum"
           ),
           
           selectInput(
             "pivot_chart_type",
             "Chart Type",
             choices = c(
               "Bar chart" = "bar",
               "Grouped bar chart" = "grouped",
               "Scatter plot" = "scatter"
             )
           ),
           
           checkboxInput(
             "pivot_group_products",
             "Combine selected products into one group",
             value = FALSE
           ),
           
           downloadButton(
             "download_pivot",
             "Download Data (CSV)"
           ),
           
           br(), br(),
           
           downloadButton(
             "download_pivot_chart",
             "Download Chart (PNG)"
           )
         ),
         
         column(
           9,
           
           tabsetPanel(
             tabPanel(
               "Pivot Table",
               DTOutput("product_pivot_table")
             ),
             
             tabPanel(
               "Chart",
               plotlyOutput(
                 "product_pivot_chart",
                 height = "550px"
               )
             )
           )
         )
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

  ################## Product Code Search SERVER ######################
  
  # Helper: safely calculate ratios
  safe_divide <- function(numerator, denominator) {
    ifelse(
      is.na(denominator) | denominator == 0,
      NA_real_,
      numerator / denominator
    )
  }
  
  
  # Helper: convert USD to GBP
  convert_currency <- function(value, year, currency) {
    
    if (currency == "USD") {
      return(value)
    }
    
    dplyr::case_when(
      year == 2024 ~ value / USD_2024,
      year == 2025 ~ value / USD_2025,
      TRUE ~ NA_real_
    )
  }
  
  
  # 1. Product code selection
  output$product_code_ui <- renderUI({
    
    req(input$product_level)
    
    codes <- Combined_Exports %>%
      filter(!is.na(.data[[input$product_level]])) %>%
      pull(.data[[input$product_level]]) %>%
      as.character() %>%
      unique() %>%
      sort()
    
    selectizeInput(
      "product_code",
      "Select Product Codes",
      choices = codes,
      selected = character(0),
      multiple = TRUE,
      options = list(
        placeholder = "All products",
        plugins = list("remove_button")
      )
    )
    
  })
  
  
  # 2. Base data: filter by year and product
  # Keep an identifier so overlapping blocs cannot cause
  # accidental double-counting.
  pivot_base <- reactive({
    
    req(
      input$product_year,
      input$product_level
    )
    
    data <- Combined_Exports %>%
      filter(Year == input$product_year) %>%
      mutate(
        .pivot_row_id = row_number()
      )
    
    if (length(input$product_code) > 0) {
      
      data <- data %>%
        filter(
          as.character(.data[[input$product_level]]) %in%
            input$product_code
        )
      
    }
    
    data
    
  })
  
  
  # 3. Global totals
  # Calculated before market filtering and bloc expansion.
  pivot_global <- reactive({
    
    data <- pivot_base()
    
    data
    
  })
  
  
  # 4. Filter countries and create comparison groups
  pivot_filtered <- reactive({
    
    req(input$product_currency)
    
    data <- pivot_base()
    
    # Expand each selected country or bloc into a comparison group
    if (length(input$selected_markets) > 0) {
      
      market_groups <- lapply(
        input$selected_markets,
        function(selection) {
          
          member_countries <- if (
            selection %in% names(trade_blocs)
          ) {
            trade_blocs[[selection]]
          } else {
            selection
          }
          
          data %>%
            filter(Market %in% member_countries) %>%
            mutate(
              Market_Group = selection
            )
          
        }
      )
      
      data <- bind_rows(market_groups)
      
    } else {
      
      # No selection means all countries individually
      data <- data %>%
        mutate(
          Market_Group = as.character(Market)
        )
      
    }
    
    # Convert all monetary measures
    for (column in unname(measure_fields)) {
      
      data[[column]] <- convert_currency(
        data[[column]],
        data$Year,
        input$product_currency
      )
      
    }
    
    data
    
  })
  
  
  # 5. Prepare monetary measures
  pivot_measures <- reactive({
    
    req(input$pivot_measure)
    
    data <- pivot_filtered()
    
    if (input$pivot_measure %in% unname(measure_fields)) {
      
      data <- data %>%
        mutate(
          Pivot_Value = .data[[input$pivot_measure]]
        )
      
    } else {
      
      data <- data %>%
        mutate(
          Pivot_Value = Export_potential
        )
      
    }
    
    data
    
  })
  
  
  # 6. Aggregate pivot data
  pivot_aggregated <- reactive({
    
    req(
      input$pivot_rows,
      input$pivot_columns,
      input$pivot_measure,
      input$pivot_calculation
    )
    
    data <- pivot_measures()
    
    rows <- input$pivot_rows
    
    columns <- if (input$pivot_columns == "None") {
      character(0)
    } else {
      input$pivot_columns
    }
    
    groups <- unique(c(rows, columns))
    
    # Combine selected product codes into one group
    if (
      isTRUE(input$pivot_group_products) &&
      length(input$product_code) > 0
    ) {
      
      data <- data %>%
        mutate(
          Product_Group = "Selected Products"
        )
      
      groups[groups == input$product_level] <- "Product_Group"
      groups <- unique(groups)
      
    }
    
    # Remove duplicated underlying observations when
    # Market_Group is not being used for comparison.
    if (!"Market_Group" %in% groups) {
      
      data <- data %>%
        distinct(.pivot_row_id, .keep_all = TRUE)
      
    }
    
    # Monetary measures
    if (input$pivot_measure %in% unname(measure_fields)) {
      
      if (input$pivot_calculation == "sum") {
        
        result <- data %>%
          group_by(across(all_of(groups))) %>%
          summarise(
            Value = sum(Pivot_Value, na.rm = TRUE),
            .groups = "drop"
          )
        
      } else {
        
        result <- data %>%
          group_by(across(all_of(groups))) %>%
          summarise(
            Value = mean(Pivot_Value, na.rm = TRUE),
            .groups = "drop"
          )
        
      }
      
    } else if (input$pivot_measure == "utilisation") {
      
      # Calculate ratio of aggregated totals
      result <- data %>%
        group_by(across(all_of(groups))) %>%
        summarise(
          Actual_Total = sum(
            Actual_exports,
            na.rm = TRUE
          ),
          Potential_Total = sum(
            Export_potential,
            na.rm = TRUE
          ),
          .groups = "drop"
        ) %>%
        mutate(
          Value = 100 * safe_divide(
            Actual_Total,
            Potential_Total
          )
        ) %>%
        select(all_of(groups), Value)
      
    } else if (input$pivot_measure == "market_share") {
      
      # Global denominator is calculated before selecting markets.
      global_data <- pivot_global()
      
      # Identify product dimensions used in the pivot
      product_groups <- intersect(
        groups,
        unname(product_fields)
      )
      
      if (
        isTRUE(input$pivot_group_products) &&
        "Product_Group" %in% groups
      ) {
        
        global_data <- global_data %>%
          mutate(
            Product_Group = "Selected Products"
          )
        
        product_groups <- unique(
          c(product_groups, "Product_Group")
        )
        
      }
      
      # Calculate global potential by product grouping
      if (length(product_groups) > 0) {
        
        global_totals <- global_data %>%
          group_by(across(all_of(product_groups))) %>%
          summarise(
            Global_Total = sum(
              Export_potential,
              na.rm = TRUE
            ),
            .groups = "drop"
          )
        
        result <- data %>%
          group_by(across(all_of(groups))) %>%
          summarise(
            Market_Total = sum(
              Export_potential,
              na.rm = TRUE
            ),
            .groups = "drop"
          ) %>%
          left_join(
            global_totals,
            by = product_groups
          ) %>%
          mutate(
            Value = 100 * safe_divide(
              Market_Total,
              Global_Total
            )
          ) %>%
          select(all_of(groups), Value)
        
      } else {
        
        global_total <- sum(
          global_data$Export_potential,
          na.rm = TRUE
        )
        
        result <- data %>%
          group_by(across(all_of(groups))) %>%
          summarise(
            Market_Total = sum(
              Export_potential,
              na.rm = TRUE
            ),
            .groups = "drop"
          ) %>%
          mutate(
            Value = 100 * safe_divide(
              Market_Total,
              global_total
            )
          ) %>%
          select(all_of(groups), Value)
        
      }
      
    }
    
    result
    
  })
  
  
  # 7. Create pivot table
  pivot_data <- reactive({
    
    req(input$pivot_columns)
    
    data <- pivot_aggregated()
    
    column_name <- input$pivot_columns
    
    if (
      isTRUE(input$pivot_group_products) &&
      length(input$product_code) > 0 &&
      column_name == input$product_level
    ) {
      column_name <- "Product_Group"
    }
    
    if (column_name != "None") {
      
      data <- data %>%
        pivot_wider(
          names_from = all_of(column_name),
          values_from = Value,
          values_fill = 0
        )
      
    }
    
    data %>%
      select(-any_of(".pivot_row_id"))
    
  })
  
  
  # 8. Render pivot table
  output$product_pivot_table <- renderDT({
    
    data <- pivot_data()
    
    numeric_columns <- names(data)[
      vapply(data, is.numeric, logical(1))
    ]
    
    table <- datatable(
      data,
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
    
    if (length(numeric_columns) > 0) {
      
      table <- table %>%
        formatRound(
          columns = numeric_columns,
          digits = 2
        )
      
    }
    
    table
    
  })
  
  ################## Pivot Chart ######################
  
  # 9. Prepare chart data
  pivot_chart_data <- reactive({
    
    data <- pivot_aggregated()
    
    req(nrow(data) > 0)
    
    # Identify grouping columns
    grouping_columns <- setdiff(
      names(data),
      "Value"
    )
    
    req(length(grouping_columns) > 0)
    
    # Combine grouping columns into readable labels
    data <- data %>%
      mutate(
        Chart_Label = apply(
          select(., all_of(grouping_columns)),
          1,
          paste,
          collapse = " | "
        )
      ) %>%
      arrange(desc(Value))
    
    data
    
  })
  
  
  # 10. Generate chart
  pivot_chart <- reactive({
    
    plot_data <- pivot_chart_data()
    
    currency_symbol <- if (
      input$product_currency == "GBP"
    ) "£" else "$"
    
    # Identify percentage measures
    percentage_measure <- input$pivot_measure %in% c(
      "utilisation",
      "market_share"
    )
    
    # Axis title
    x_title <- if (percentage_measure) {
      
      "Percentage (%)"
      
    } else {
      
      paste0(
        input$pivot_measure,
        " (",
        currency_symbol,
        "m)"
      )
      
    }
    
    # Hover formatting
    hover_text <- if (percentage_measure) {
      
      paste0(
        "<b>%{y}</b><br>",
        "Value: %{x:,.1f}%",
        "<extra></extra>"
      )
      
    } else {
      
      paste0(
        "<b>%{y}</b><br>",
        "Value: ",
        currency_symbol,
        "%{x:,.0f}m",
        "<extra></extra>"
      )
      
    }
    
    plot_ly(
      data = plot_data,
      x = ~Value,
      y = ~reorder(Chart_Label, Value),
      type = "bar",
      orientation = "h",
      color = ~Chart_Label,
      colors = group_colors,
      hovertemplate = hover_text
    ) %>%
      layout(
        title = list(
          text = paste0(
            input$pivot_measure,
            " by ",
            input$pivot_rows
          )
        ),
        
        xaxis = list(
          title = x_title,
          separatethousands = TRUE,
          showgrid = TRUE,
          gridcolor = "#EEEEEE",
          zeroline = FALSE
        ),
        
        yaxis = list(
          title = "",
          automargin = TRUE
        ),
        
        showlegend = FALSE,
        
        margin = list(
          l = 150,
          r = 20,
          t = 60,
          b = 60
        ),
        
        plot_bgcolor = "white",
        paper_bgcolor = "white"
      )
    
  })
  
  
  output$product_pivot_chart <- renderPlotly({
    
    pivot_chart()
    
  })

  # 11. Download pivot data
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
  
  
  # 12. Download chart
  output$download_pivot_chart <- downloadHandler(
    
    filename = function() {
      
      paste0(
        "export_potential_chart_",
        input$product_year,
        ".png"
      )
      
    },
    
    content = function(file) {
      
      plotly::save_image(
        pivot_chart(),
        file = file,
        width = 1200,
        height = 700
      )
      
    }
    
  )
  
  ################## END Product Code Search ######################
  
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