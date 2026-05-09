library(shiny)
library(httr)
library(readxl)
library(dplyr)
library(sf)
library(tmap)

tmap::tmap_mode("view")

datos_raw <- readxl::read_xlsx("Datos_Jacarandas.xlsx")

kobo_token <- "3ee5b7864a001fc54a3f1d88a49a9fbe81e0aaab"

datos <- datos_raw %>%
  dplyr::select(
    estudiante = `Nombre del estudiante`,
    lat = `Ubicación del árbol_latitude`,
    lon = `Ubicación del árbol_longitude`,
    foto = `Foto del árbol_URL`,
    floracion = `Selecciona el estado de floración`,
    pct_flores = `Indica el % de copa con flores (0–100)`,
    hojas_cat = `Cantidad de hojas`,
    pct_hojas = `Indica % de copa con hojas (0–100)`,
    altura_m = `Indicar la altura aproximada (m)`,
    diametro_cm = `Mide el diametro a la altura de tu pecho`,
    estado_arbol = `Estado general del árbol`
  ) %>%
  dplyr::mutate(
    id = dplyr::row_number(),
    lat = as.numeric(lat),
    lon = as.numeric(lon)
  )

ui <- fluidPage(
  
  titlePanel("Registros de Árboles de Jacaranda"),
  
  tabsetPanel(
    
    tabPanel(
      "Navegador de registros",
      br(),
      
      fluidRow(
        column(4, actionButton("anterior", "← Anterior")),
        column(4, h4(textOutput("contador"), align = "center")),
        column(4, actionButton("siguiente", "Siguiente →", style = "float:right;"))
      ),
      
      hr(),
      
      uiOutput("registro_ui"),
      
      hr(),
      
      fluidRow(
        column(4, actionButton("anterior_abajo", "← Anterior")),
        column(4, h4(textOutput("contador_abajo"), align = "center")),
        column(4, actionButton("siguiente_abajo", "Siguiente →", style = "float:right;"))
      )
    ),
    
    tabPanel(
      "Mapa de registros",
      br(),
      tmapOutput("mapa", height = "750px")
    )
  )
)

server <- function(input, output, session) {
  
  indice <- reactiveVal(1)
  n <- nrow(datos)
  
  avanzar <- function(paso) {
    nuevo <- indice() + paso
    if (nuevo < 1) nuevo <- n
    if (nuevo > n) nuevo <- 1
    indice(nuevo)
  }
  
  observeEvent(input$anterior, avanzar(-1))
  observeEvent(input$siguiente, avanzar(1))
  observeEvent(input$anterior_abajo, avanzar(-1))
  observeEvent(input$siguiente_abajo, avanzar(1))
  
  output$contador <- renderText({
    paste("Registro", indice(), "de", n)
  })
  
  output$contador_abajo <- renderText({
    paste("Registro", indice(), "de", n)
  })
  
  registro_actual <- reactive({
    datos[indice(), ]
  })
  
  output$tabla_registro <- renderTable({
    r <- registro_actual()
    
    data.frame(
      Campo = c(
        "Estudiante",
        "Latitud",
        "Longitud",
        "Floración",
        "% copa con flores",
        "Cantidad de hojas",
        "% copa con hojas",
        "Altura aproximada (m)",
        "Diámetro a la altura del pecho",
        "Estado general"
      ),
      Valor = c(
        r$estudiante,
        r$lat,
        r$lon,
        r$floracion,
        r$pct_flores,
        r$hojas_cat,
        r$pct_hojas,
        r$altura_m,
        r$diametro_cm,
        r$estado_arbol
      )
    )
  }, striped = TRUE, bordered = TRUE, spacing = "m")
  
  output$registro_ui <- renderUI({
    tagList(
      h2(paste("Registro", indice(), "de", n)),
      tableOutput("tabla_registro"),
      h3("Foto del árbol"),
      imageOutput("foto_arbol", height = "auto")
    )
  })
  
  output$foto_arbol <- renderImage({
    
    r <- registro_actual()
    
    if (is.na(r$foto) || r$foto == "") {
      return(list(
        src = "",
        alt = "Sin foto disponible"
      ))
    }
    
    archivo <- tempfile(fileext = ".jpg")
    
    res <- httr::GET(
      r$foto,
      httr::add_headers(
        Authorization = paste("Token", kobo_token)
      )
    )
    
    if (httr::status_code(res) != 200) {
      return(list(
        src = "",
        alt = "No se pudo descargar la imagen"
      ))
    }
    
    writeBin(httr::content(res, "raw"), archivo)
    
    list(
      src = archivo,
      contentType = "image/jpeg",
      width = "100%",
      alt = "Foto del árbol"
    )
    
  }, deleteFile = TRUE)
  
  output$mapa <- renderTmap({
    
    datos_mapa <- datos %>%
      dplyr::filter(!is.na(lat), !is.na(lon))
    
    arboles_sf <- sf::st_as_sf(
      datos_mapa,
      coords = c("lon", "lat"),
      crs = 4326,
      remove = FALSE
    )
    
    tmap::tm_shape(arboles_sf) +
      tmap::tm_dots(
        size = 0.3, fill ="red",
        popup.vars = c(
          "Estudiante" = "estudiante",
          "Floración" = "floracion",
          "% flores" = "pct_flores",
          "Cantidad de hojas" = "hojas_cat",
          "% hojas" = "pct_hojas",
          "Altura (m)" = "altura_m",
          "Diámetro" = "diametro_cm",
          "Estado" = "estado_arbol",
          "Foto" = "foto"
        )
      ) +
      tmap::tm_basemap("OpenStreetMap")
  })
}

shinyApp(ui, server)