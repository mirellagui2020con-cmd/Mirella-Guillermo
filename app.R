#################################################
# UNCP - FACULTAD DE ECONOMÍA
# =============================================
# *** Econometría I
# *** Alumna. Guillermo Quispe Mirella
# =============================================

## Limpiar entorno
rm(list = ls())

# 1. INSTALAR Y CARGAR PAQUETES ----------------------------

library(gapminder)
library(flexdashboard)
library(shiny)
library(plotly)
library(tidyverse)
library(DT)
library(readxl)
library(ggthemes)

# 2. LIMPIEZA DE DATOS -------------------------------------

data <- gapminder %>% 
  filter(year >= 1960) %>% 
  mutate(
    gdp_total = gdpPercap * pop,
    continent = as.factor(continent)
  )

# 3. TABLA TOP PIB -----------------------------------------

top_gdp <- data %>%
  group_by(year) %>%
  slice_max(order_by = gdpPercap, n = 10)

# 4. DASHBOARD ---------------------------------------------

midashboard <- fluidPage(
  
  # ===== ESTILO GENERAL =====
  tags$head(
    tags$style(HTML("
      body {
        background-color: white;
      }
      
      .well {
        background-color: #FFF6FB;
        border-radius: 12px;
      }
      
      .tab-content {
        background-color: white;
        padding: 15px;
        border-radius: 10px;
      }
      
      h1, h2, h3 {
        color: #6D597A;
        font-weight: bold;
      }
    "))
  ),
  
  titlePanel("Mi Dashboard Gapminder - R"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      selectInput(
        "continent",
        "Selecciona Continente:",
        choices = levels(data$continent),
        selected = "Europe"
      ),
      
      sliderInput(
        "year",
        "Año:",
        min = 1952,
        max = 2007,
        value = 2007,
        step = 5,
        sep = "",
        animate = TRUE
      )
    ),
    
    mainPanel(
      
      tabsetPanel(
        
        # ==================================================
        # TAB 1
        # ==================================================
        
        tabPanel(
          "Resumen",
          
          dataTableOutput("table_summary"),
          
          br(),
          
          plotlyOutput("plot_gdp_life")
        ),
        
        # ==================================================
        # TAB 2
        # ==================================================
        
        tabPanel(
          "Comparación países",
          
          plotlyOutput("plot_country")
        ),
        
        # ==================================================
        # TAB 3
        # ==================================================
        
        tabPanel(
          "Top PIB per cápita",
          
          dataTableOutput("top_gdp_table")
        )
      )
    )
  )
)

# ==========================================================
# SERVER
# ==========================================================

server <- function(input, output) {
  
  # DATOS FILTRADOS
  filtered_data <- reactive({
    
    data %>%
      filter(
        continent == input$continent,
        year == input$year
      )
  })
  
  # =======================================================
  # PRIMER GRÁFICO
  # GRÁFICO DE LÍNEAS
  # =======================================================
  
  output$plot_gdp_life <- renderPlotly({
    
    # Datos promedio por año
    plot_data <- data %>%
      filter(continent == input$continent) %>%
      group_by(year) %>%
      summarise(
        lifeExp_prom = mean(lifeExp),
        pop_prom = mean(pop / 1000000)
      )
    
    gg <- ggplot(
      plot_data,
      aes(
        x = year,
        y = lifeExp_prom,
        text = paste(
          "Año:", year,
          "<br>Esperanza de Vida:", round(lifeExp_prom,1),
          "<br>Población promedio:", round(pop_prom,1), "millones"
        )
      )
    ) +
      
      geom_line(
        color = "#A0C4FF",
        size = 2
      ) +
      
      geom_point(
        color = "#FFAFCC",
        size = 3
      ) +
      
      labs(
        title = paste("Evolución de Esperanza de Vida -", input$continent),
        x = "Año",
        y = "Esperanza de Vida"
      ) +
      
      theme_minimal(base_size = 14) +
      
      theme(
        plot.background = element_rect(fill = "white"),
        panel.background = element_rect(fill = "white"),
        
        plot.title = element_text(
          hjust = 0.5,
          face = "bold",
          color = "#6D597A"
        )
      )
    
    ggplotly(gg, tooltip = "text")
  })
  
  # =======================================================
  # TABLA RESUMEN
  # =======================================================
  
  output$table_summary <- renderDataTable({
    
    filtered_data() %>%
      select(country, gdpPercap, lifeExp, pop) %>%
      arrange(desc(gdpPercap))
  })
  
  # =======================================================
  # SEGUNDO GRÁFICO
  # BARRAS PASTEL
  # =======================================================
  
  output$plot_country <- renderPlotly({
    
    plot_data <- filtered_data() %>%
      arrange(desc(lifeExp)) %>%
      slice(1:10)
    
    gg <- ggplot(
      plot_data,
      aes(
        x = reorder(country, lifeExp),
        y = lifeExp,
        fill = lifeExp
      )
    ) +
      
      geom_col() +
      coord_flip() +
      
      scale_fill_gradient(
        low = "#B5EAD7",
        high = "#C7CEEA"
      ) +
      
      labs(
        title = paste("Top 10 Esperanza de Vida -", input$continent),
        x = "País",
        y = "Esperanza de Vida"
      ) +
      
      theme_minimal(base_size = 14) +
      
      theme(
        legend.position = "none",
        
        plot.background = element_rect(fill = "white"),
        panel.background = element_rect(fill = "white"),
        
        plot.title = element_text(
          hjust = 0.5,
          face = "bold",
          color = "#6D597A"
        )
      )
    
    ggplotly(gg)
  })
  
  # =======================================================
  # TABLA TOP PIB
  # =======================================================
  
  output$top_gdp_table <- renderDataTable({
    
    top_gdp %>%
      filter(year == input$year)
  })
}

# ==========================================================
# EJECUTAR APP
# ==========================================================

shinyApp(midashboard, server)
