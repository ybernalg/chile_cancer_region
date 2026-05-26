library(shiny)
library(dplyr)
library(ggplot2)
library(sf)
library(chilemapas)
library(viridis)

casos_region_cancer <- readRDS("casos_region_cancer.rds")

casos_region_cancer <- casos_region_cancer %>%
  mutate(
    AÑO = as.character(AÑO),
    SEXO = as.character(SEXO),
    RANGO_EDAD = as.character(RANGO_EDAD),
    codigo_region = as.character(codigo_region),
    codigo_cancer = as.character(codigo_cancer),
    etiqueta_cancer = as.character(etiqueta_cancer),
    region = as.character(region)
  )

mapa <- chilemapas::generar_regiones() %>%
  mutate(codigo_region = as.character(codigo_region))

codigos <- casos_region_cancer %>%
  group_by(codigo_cancer, etiqueta_cancer) %>%
  summarise(total = sum(casos), .groups = "drop") %>%
  arrange(desc(total)) %>%
  mutate(opcion = paste0(codigo_cancer, " - ", etiqueta_cancer))

choices_codigos <- setNames(codigos$codigo_cancer, codigos$opcion)

anios <- sort(as.character(unique(casos_region_cancer$AÑO)))
choices_anios <- c("Todos los años" = "todos", setNames(anios, anios))


sexos <- sort(unique(casos_region_cancer$SEXO))
choices_sexos <- c("Todos los sexos" = "todos", setNames(sexos, sexos))

rangos_edad <- c("menor_18", "18_35", "36_50", "51_o_mas")
rangos_edad <- rangos_edad[rangos_edad %in% unique(casos_region_cancer$RANGO_EDAD)]

choices_rangos_edad <- c("Todos los rangos" = "todos", setNames(rangos_edad, rangos_edad))

ui <- fluidPage(
  tags$div(
    style = "margin-bottom: 20px;",
    tags$h2("Casos de cáncer por región"),
    tags$p(
      "Visualización interactiva de casos de cáncer por región, año, sexo y rango de edad, ",
      "con base en datos GRD (FONASA)."
    )
  ),
  
  
  sidebarLayout(
    sidebarPanel(
      selectInput(
        inputId = "codigo",
        label = "Seleccione tipo de cáncer",
        choices = choices_codigos
      ),
      
      selectInput(
        inputId = "anio",
        label = "Seleccione año",
        choices = choices_anios,
        selected = "todos"
      ),
      
      selectInput(
        inputId = "sexo",
        label = "Seleccione sexo",
        choices = choices_sexos,
        selected = "todos"
      ),
      
      selectInput(
        inputId = "rango_edad",
        label = "Seleccione rango de edad",
        choices = choices_rangos_edad,
        selected = "todos"
      ),
      
      br(),
      downloadButton("descargar_pdf", "Descargar mapa en PDF"),
      br(), br(),
      downloadButton("descargar_csv", "Descargar tabla en CSV")
    ),
    
    mainPanel(
      plotOutput("mapa_cancer", height = "700px"),
      tableOutput("tabla_cancer")
    )
  ),
  tags$hr(),
  tags$div(
    style = "text-align: center; color: #555; font-size: 14px; margin-top: 20px; margin-bottom: 20px;",
    "Yanara A. Bernal, EU, MSc, PhD"
  )
)

server <- function(input, output, session) {
  
  datos_filtrados <- reactive({
    datos <- casos_region_cancer %>%
      filter(codigo_cancer == input$codigo)
    
    if (input$anio != "todos") {
      datos <- datos %>%
        filter(AÑO == input$anio)
    }
    
    if (input$sexo != "todos") {
      datos <- datos %>%
        filter(SEXO == input$sexo)
    }
    
    if (input$rango_edad != "todos") {
      datos <- datos %>%
        filter(RANGO_EDAD == input$rango_edad)
    }
    
    datos %>%
      group_by(region, codigo_region, codigo_cancer, etiqueta_cancer) %>%
      summarise(casos = sum(casos), .groups = "drop")
  })
  
  grafico_mapa <- reactive({
    casos_mapa <- datos_filtrados()
    
    mapa_casos <- mapa %>%
      left_join(casos_mapa, by = "codigo_region")
    
    ggplot(mapa_casos) +
      geom_sf(aes(fill = casos), color = "white", linewidth = 0.2) +
      scale_fill_viridis_c(option = "plasma", na.value = "grey90") +
      theme_minimal() +
      labs(
        title = paste("Casos de cáncer", input$codigo, "por región"),
        subtitle = paste(unique(casos_mapa$etiqueta_cancer), collapse = ", "),
        fill = "Casos"
      )
  })
  
  output$mapa_cancer <- renderPlot({
    grafico_mapa()
  })
  
  output$tabla_cancer <- renderTable({
    datos_filtrados() %>%
      arrange(desc(casos)) %>%
      select(region, codigo_cancer, etiqueta_cancer, casos)
  })
  
  output$descargar_pdf <- downloadHandler(
    filename = function() {
      paste0("mapa_cancer_", input$codigo, "_", input$anio, "_", input$sexo, "_", input$rango_edad, ".pdf")
    },
    content = function(file) {
      ggsave(
        filename = file,
        plot = grafico_mapa(),
        device = "pdf",
        width = 8,
        height = 10
      )
    }
  )
  
  output$descargar_csv <- downloadHandler(
    filename = function() {
      paste0("tabla_cancer_", input$codigo, "_", input$anio, "_", input$sexo, "_", input$rango_edad, ".csv")
    },
    content = function(file) {
      tabla <- datos_filtrados() %>%
        arrange(desc(casos)) %>%
        select(region, codigo_cancer, etiqueta_cancer, casos)
      
      write.csv(tabla, file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
}

shinyApp(ui, server)
