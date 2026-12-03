# ============================================================
# 1. PAQUETES
# ============================================================

library(shiny)
library(bslib)
library(readxl)
library(dplyr)
library(sf)
library(leaflet)
library(ggplot2)
library(plotly)
library(DT)


# ============================================================
# 2. LECTURA Y PREPARACIÓN DE LOS DATOS
# ============================================================

# Leer cada archivo y agregar la fecha correspondiente
agosto <- read_excel(
  "datos/temperatura_2026-08-17.xlsx",
  skip = 3
) |>
  mutate(fecha = as.Date("2026-08-17"))

septiembre <- read_excel(
  "datos/temperatura_2026-09-08.xlsx",
  skip = 3
) |>
  mutate(fecha = as.Date("2026-09-08"))

octubre <- read_excel(
  "datos/temperatura_2026-10-10.xlsx",
  skip = 3
) |>
  mutate(fecha = as.Date("2026-10-10"))

# Unir los registros de las tres fechas
temperatura <- bind_rows(agosto, septiembre, octubre)

# Crear los puntos de las estaciones
# Se asume que las coordenadas originales están en WGS84.
estaciones <- temperatura |>
  filter(
    !is.na(Longitud),
    !is.na(Latitud)
  ) |>
  st_as_sf(
    coords = c("Longitud", "Latitud"),
    crs = 4326,
    remove = FALSE
  )

# Obtener las opciones disponibles para los filtros
fechas_disponibles <- sort(unique(estaciones$fecha))

regiones_disponibles <- sort(
  unique(na.omit(estaciones$`Región Climática`))
)

# Escala de colores común para todas las fechas y regiones
colores_temperatura <- colorNumeric(
  palette = "YlOrRd",
  domain = estaciones$`Temperatura Máxima (°C)`,
  na.color = "transparent"
)


# ============================================================
# 3. INTERFAZ
# ============================================================

ui <- page_sidebar(
  
  title = "Temperaturas en estaciones meteorológicas de Costa Rica",
  fillable = FALSE,
  # Controles de la barra lateral
  sidebar = sidebar(
    
    selectInput(
      inputId = "fecha",
      label = "Seleccioná una fecha:",
      choices = fechas_disponibles
    ),
    
    selectInput(
      inputId = "region",
      label = "Seleccioná una región climática:",
      choices = c("Todas", regiones_disponibles)
    )
  ),
  
  # Indicador de estaciones seleccionadas
  value_box(
    title = "Estaciones disponibles",
    value = textOutput("numero_estaciones")
  ),
  
  # Tabla
  card(
    card_header("Datos de temperatura por estación"),
    card_body(
      DTOutput("tabla_temperatura")
    )
  ),
  
  # Gráfico
  card(
    card_header("Relación entre temperatura mínima y máxima"),
    card_body(
      plotlyOutput("grafico_temperatura", height = "400px")
    )
  ),
  
  # Mapa
  card(
    card_header("Temperatura máxima por estación"),
    card_body(
      leafletOutput("mapa_temperatura", height = "500px")
    )
  ),
  
  # Fuente visible en la aplicación
  p(
    "Fuente: Instituto Meteorológico Nacional (IMN).",
    "Datos proporcionados por el IMN para las fechas indicadas;",
    "los registros son preliminares."
  )
)


# ============================================================
# 4. LÓGICA DE LA APLICACIÓN
# ============================================================

server <- function(input, output, session) {
  
  # Filtrar los datos según la fecha y la región seleccionadas
  datos_filtrados <- reactive({
    
    datos <- estaciones |>
      filter(fecha == as.Date(input$fecha))
    
    if (input$region != "Todas") {
      datos <- datos |>
        filter(`Región Climática` == input$region)
    }
    
    datos
  })
  
  
  # ----------------------------------------------------------
  # 4.1 Número de estaciones
  # ----------------------------------------------------------
  
  output$numero_estaciones <- renderText({
    nrow(datos_filtrados())
  })
  
  
  # ----------------------------------------------------------
  # 4.2 Tabla interactiva
  # ----------------------------------------------------------
  
  output$tabla_temperatura <- DT::renderDT({
    
    datos_tabla <- datos_filtrados() |>
      sf::st_drop_geometry() |>
      dplyr::select(
        Estación,
        `Región Climática`,
        `Temperatura Máxima (°C)`,
        `Temperatura Mínima (°C)`
      ) |>
      as.data.frame()
    
    validate(
      need(
        nrow(datos_tabla) > 0,
        "No hay datos para la selección realizada."
      )
    )
    
    DT::datatable(
      datos_tabla,
      rownames = FALSE,
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        language = list(
          search = "Buscar:",
          lengthMenu = "Mostrar _MENU_ registros",
          info = "Mostrando _START_ a _END_ de _TOTAL_ registros",
          infoEmpty = "No hay registros disponibles",
          infoFiltered = "(filtrado de _MAX_ registros)",
          zeroRecords = "No se encontraron registros",
          paginate = list(
            previous = "Anterior",
            `next` = "Siguiente"
          )
        )
      )
    ) |>
      DT::formatRound(
        columns = c(
          "Temperatura Máxima (°C)",
          "Temperatura Mínima (°C)"
        ),
        digits = 1,
        dec.mark = ",",
        mark = "."
      )
  })
  
  
  # ----------------------------------------------------------
  # 4.3 Gráfico interactivo de dispersión
  # ----------------------------------------------------------
  
  output$grafico_temperatura <- renderPlotly({
    
    datos_grafico <- datos_filtrados() |>
      sf::st_drop_geometry() |>
      filter(
        !is.na(`Temperatura Mínima (°C)`),
        !is.na(`Temperatura Máxima (°C)`)
      )
    
    validate(
      need(
        nrow(datos_grafico) > 0,
        "No hay temperaturas disponibles para la selección realizada."
      )
    )
    
    grafico <- ggplot(
      datos_grafico,
      aes(
        x = `Temperatura Mínima (°C)`,
        y = `Temperatura Máxima (°C)`,
        text = paste(
          "Estación:", Estación,
          "<br>Región:", `Región Climática`,
          "<br>Temperatura mínima:",
          `Temperatura Mínima (°C)`, "°C",
          "<br>Temperatura máxima:",
          `Temperatura Máxima (°C)`, "°C"
        )
      )
    ) +
      geom_point(
        color = "steelblue",
        size = 2,
        alpha = 0.8
      ) +
      labs(
        x = "Temperatura mínima (°C)",
        y = "Temperatura máxima (°C)"
      ) +
      theme_minimal()
    
    ggplotly(grafico, tooltip = "text") |>
      config(
        displaylogo = FALSE,
        locale = "es"
      )
  })
  
  
  # ----------------------------------------------------------
  # 4.4 Mapa interactivo
  # ----------------------------------------------------------
  
  output$mapa_temperatura <- renderLeaflet({
    
    datos_mapa <- datos_filtrados() |>
      filter(!is.na(`Temperatura Máxima (°C)`))
    
    validate(
      need(
        nrow(datos_mapa) > 0,
        "No hay temperaturas disponibles para la selección realizada."
      )
    )
    
    leaflet(datos_mapa) |>
      addProviderTiles(
        providers$OpenStreetMap,
        group = "OpenStreetMap"
      ) |>
      addProviderTiles(
        providers$Esri.WorldImagery,
        group = "Imagen satelital"
      ) |>
      addCircleMarkers(
        color = ~colores_temperatura(`Temperatura Máxima (°C)`),
        fillOpacity = 0.8,
        radius = 5,
        stroke = FALSE,
        label = ~paste(
          "Estación:", Estación,
          "| Temperatura máxima:",
          `Temperatura Máxima (°C)`, "°C"
        )
      ) |>
      addLayersControl(
        baseGroups = c("OpenStreetMap", "Imagen satelital")
      ) |>
      addLegend(
        pal = colores_temperatura,
        values = estaciones$`Temperatura Máxima (°C)`,
        title = "Temperatura máxima (°C)"
      ) |>
      addScaleBar(position = "bottomleft")
  })
  
}


# ============================================================
# 5. INICIAR LA APLICACIÓN
# ============================================================

shinyApp(ui = ui, server = server)