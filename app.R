library(shiny)
library(shinydashboard)
library(ggplot2)
library(dplyr)
library(leaflet)
library(DT)
library(plotly)

# ---------------- DATA ----------------
data <- data.frame(
  area = c("Whitefield","Indiranagar","BTM","Yelahanka","Electronic City",
           "Marathahalli","Koramangala","Jayanagar","HSR Layout","Hebbal",
           "Malleshwaram","Rajajinagar","Banashankari","Kengeri","KR Puram",
           "MG Road","Shivajinagar","Basavanagudi","Bellandur","Sarjapur",
           "Nagawara","Hoskote"),

  AQI = c(120,90,150,80,110,130,95,100,105,115,85,92,108,70,125,140,135,88,145,132,98,75),
  traffic = c(60,40,80,30,70,65,50,45,55,68,35,42,58,25,75,85,78,38,82,77,52,28),
  water = c(200,180,220,150,210,230,190,175,205,215,160,170,195,140,225,240,235,165,245,232,198,155),
  energy = c(300,280,320,250,310,330,290,275,305,315,260,270,295,240,325,340,335,265,345,332,298,255)
)

# ---------------- UI ----------------

ui <- dashboardPage(

skin = "blue",

dashboardHeader(
title = "🌍 Smart City Monitoring Dashboard"
),

dashboardSidebar(

sidebarMenu(

menuItem("Dashboard",tabName="home",icon=icon("dashboard")),

menuItem("AQI Analysis",tabName="aqi",icon=icon("smog")),

menuItem("Traffic",tabName="traffic",icon=icon("traffic-light")),

menuItem("Water Usage",tabName="water",icon=icon("tint")),

menuItem("Energy",tabName="energy",icon=icon("bolt")),

menuItem("Comparison",tabName="compare",icon=icon("chart-line")),

menuItem("City Map",tabName="map",icon=icon("map-marked-alt"))

),

br(),

selectInput(
  "area",
  "🔍 Search Area",
  choices = data$area,
  selected = "Whitefield"
)

),

dashboardBody(

tags$head(

tags$style(HTML("

body{
background:#edf2f7;
font-family:'Segoe UI';
}

.content-wrapper{
background:#edf2f7;
}

.main-header .logo{
background:#0b5ed7 !important;
color:white !important;
font-size:20px;
font-weight:bold;
}

.main-header .navbar{
background:#0b5ed7 !important;
}

.skin-blue .main-sidebar{
background:#1f2937 !important;
}

.skin-blue .sidebar-menu>li>a{
color:white;
font-size:15px;
}

.skin-blue .sidebar-menu>li.active>a{
background:#198754 !important;
color:white;
}

.box{

border-radius:18px;

box-shadow:0 6px 18px rgba(0,0,0,0.18);

border:none;

}

.small-box{

border-radius:18px;

box-shadow:0 6px 15px rgba(0,0,0,0.2);

}

h2{

font-weight:bold;

text-align:center;

color:#0b5ed7;

}

"))

),

div(

style="

background:linear-gradient(90deg,#0b5ed7,#198754);

padding:20px;

border-radius:15px;

margin-bottom:20px;

color:white;

text-align:center;

",

h2(style="color:white;",
"🌆 Smart City Interactive Dashboard"),

h4("Real-Time AQI | Traffic | Water | Energy Analytics")

),

tabItems(

tabItem(

tabName="home",

fluidRow(

valueBoxOutput("aqiBox",width=3),

valueBoxOutput("trafficBox",width=3),

valueBoxOutput("waterBox",width=3),

valueBoxOutput("energyBox",width=3)

)

),

tabItem(

tabName="aqi",

box(

width=12,

title="Air Quality Index",

status="primary",

solidHeader=TRUE,

plotlyOutput("aqiPlot",height="600px")

)

),

tabItem(

tabName="traffic",

box(

width=12,

title="Traffic Density",

status="warning",

solidHeader=TRUE,

plotlyOutput("trafficPlot",height="600px")

)

),

tabItem(

tabName="water",

box(

width=12,

title="Water Consumption",

status="info",

solidHeader=TRUE,

plotlyOutput("waterPlot",height="600px")

)

),

tabItem(

tabName="energy",

box(

width=12,

title="Energy Consumption",

status="success",

solidHeader=TRUE,

plotlyOutput("energyPlot",height="600px")

)

),

tabItem(

tabName="compare",

box(

width=12,

title="City Comparison",

status="primary",

solidHeader=TRUE,

plotlyOutput("comparePlot",height="600px")

)

),

tabItem(

tabName="map",

fluidRow(

box(

width=7,

title="City Map",

status="primary",

solidHeader=TRUE,

leafletOutput("map",height=600)

),

box(

width=5,

title="Area Details",

status="success",

solidHeader=TRUE,

DTOutput("table")

)

)

)

),

br(),

div(

style="text-align:center;
font-size:15px;
color:gray;",

"© 2026 Smart City Dashboard | Developed using R Shiny"

)

)

)
# ---------------- SERVER ----------------

server <- function(input, output) {

  filtered_data <- reactive({
    df <- data[tolower(data$area) == tolower(input$area), ]
    if (nrow(df) == 0) return(NULL)
    df
  })

  # ---------------- VALUE BOXES ----------------

  output$aqiBox <- renderValueBox({
    df <- filtered_data()
    if (is.null(df)) return(NULL)

    valueBox(
      value = df$AQI,
      subtitle = "Air Quality Index",
      icon = icon("smog"),
      color = "red"
    )
  })

  output$trafficBox <- renderValueBox({
    df <- filtered_data()
    if (is.null(df)) return(NULL)

    valueBox(
      value = df$traffic,
      subtitle = "Traffic Density",
      icon = icon("traffic-light"),
      color = "yellow"
    )
  })

  output$waterBox <- renderValueBox({
    df <- filtered_data()
    if (is.null(df)) return(NULL)

    valueBox(
      value = df$water,
      subtitle = "Water Consumption",
      icon = icon("tint"),
      color = "aqua"
    )
  })

  output$energyBox <- renderValueBox({
    df <- filtered_data()
    if (is.null(df)) return(NULL)

    valueBox(
      value = df$energy,
      subtitle = "Energy Usage",
      icon = icon("bolt"),
      color = "green"
    )
  })

  # ---------------- COMMON PLOT ----------------

  create_plot <- function(metric, title) {

    p <- ggplot(
      data,
      aes(
        x = reorder(area, .data[[metric]]),
        y = .data[[metric]]
      )
    ) +

      geom_col(
        aes(fill = area == input$area),
        width = 0.7
      ) +

      coord_flip() +

      scale_fill_manual(
        values = c("#90CAF9", "#0D6EFD")
      ) +

      labs(
        title = title,
        x = "",
        y = ""
      ) +

      theme_minimal(base_size = 15) +

      theme(

        plot.title = element_text(
          size = 18,
          face = "bold",
          hjust = 0.5
        ),

        axis.text.y = element_text(face = "bold"),

        legend.position = "none",

        panel.grid.major.y = element_blank(),

        panel.grid.minor = element_blank()

      )

    ggplotly(p)
  }

  output$aqiPlot <- renderPlotly({
    create_plot("AQI", "Air Quality Index Across Bengaluru")
  })

  output$trafficPlot <- renderPlotly({
    create_plot("traffic", "Traffic Density Across Bengaluru")
  })

  output$waterPlot <- renderPlotly({
    create_plot("water", "Water Consumption Across Bengaluru")
  })

  output$energyPlot <- renderPlotly({
    create_plot("energy", "Energy Usage Across Bengaluru")
  })

  # ---------------- COMPARISON ----------------

  output$comparePlot <- renderPlotly({

    p <- ggplot(

      data,

      aes(

        x = area,

        y = AQI,

        fill = AQI

      )

    ) +

      geom_col() +

      scale_fill_gradient(
        low = "#81C784",
        high = "#D32F2F"
      ) +

      labs(
        title = "AQI Comparison of Bengaluru Areas",
        x = "",
        y = "AQI"
      ) +

      theme_minimal(base_size = 15) +

      theme(

        plot.title = element_text(
          face = "bold",
          hjust = 0.5
        ),

        axis.text.x = element_text(
          angle = 45,
          hjust = 1
        )

      )

    ggplotly(p)

  })
    # ---------------- MAP ----------------

  getColor <- function(aqi) {
    if (aqi <= 50) {
      "green"
    } else if (aqi <= 100) {
      "yellow"
    } else if (aqi <= 150) {
      "orange"
    } else {
      "red"
    }
  }

  output$map <- renderLeaflet({

    leaflet(data) %>%

      addProviderTiles(providers$CartoDB.Positron) %>%

      addCircleMarkers(

        lng = c(77.7499,77.6412,77.6101,77.5963,77.6770,
                77.6974,77.6245,77.5938,77.6476,77.5970,
                77.5690,77.5541,77.5468,77.4850,77.6950,
                77.6065,77.6033,77.5738,77.6784,77.6830,
                77.6200,77.7981),

        lat = c(12.9698,12.9719,12.9166,13.1007,12.8399,
                12.9592,12.9352,12.9250,12.9116,13.0358,
                13.0035,12.9916,12.9255,12.9141,13.0048,
                12.9756,12.9896,12.9416,12.9304,12.9000,
                13.0452,13.0707),

        radius = data$traffic / 2,

        color = sapply(data$AQI, getColor),

        fillOpacity = 0.8,

        stroke = FALSE,

        popup = paste0(

          "<h4>", data$area, "</h4>",

          "<b>🌫 AQI :</b> ", data$AQI,

          "<br><b>🚗 Traffic :</b> ", data$traffic,

          "<br><b>💧 Water :</b> ", data$water,

          "<br><b>⚡ Energy :</b> ", data$energy

        )

      )

  })

  # ---------------- TABLE ----------------

  output$table <- renderDT({

    df <- filtered_data()

    if (is.null(df)) {

      return(

        datatable(

          data.frame(Message = "Area not found"),

          options = list(dom = "t")

        )

      )

    }

    datatable(

      df,

      rownames = FALSE,

      options = list(

        pageLength = 10,

        autoWidth = TRUE,

        searching = TRUE,

        scrollX = TRUE,

        lengthChange = FALSE

      )

    )

  })

}

# ---------------- RUN APP ----------------

shinyApp(ui = ui, server = server)