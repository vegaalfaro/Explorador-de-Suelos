library(shiny)
library(dplyr)
library(tidyr)
library(ggplot2)
library(DT)
library(bslib)

# Actualización 2026-12-02: base 2016-2026
#   - Nombres de columna en minúscula (como salen del script de análisis)
#   - Tercer nivel: distrito oficial (antes "localidad")
#   - SAT_ACIDEZ ya viene en %: ya no se multiplica por 100
#   - Unidades en cmol(+)/L y mg/L
#   - La tabla muestra n, media y mediana
#   - Se muestra la fecha de corte de la base
#   - Se quitaron las credenciales de rsconnect de este archivo

# -----------------------------
# Cargar datos
# -----------------------------

# Archivos generados en la sección 9 del script de análisis
datos_suelos_clean <- readRDS("datos_suelos_clean.rds") %>%
  filter(!is.na(provincia), !is.na(canton), !is.na(anio)) %>%
  mutate(distrito = if_else(is.na(distrito), "Sin distrito asignado", distrito))

fecha_corte <- if (file.exists("fecha_corte.rds")) readRDS("fecha_corte.rds") else NA

# -----------------------------
# Unidades de variables
# -----------------------------

unidades <- c(
  pH = "pH",
  Acidez = "Acidez (cmol(+)/L)",
  Ca = "Ca (cmol(+)/L)",
  Mg = "Mg (cmol(+)/L)",
  K = "K (cmol(+)/L)",
  CICE = "CICE (cmol(+)/L)",
  P = "P (mg/L)",
  Cu = "Cu (mg/L)",
  Fe = "Fe (mg/L)",
  Mn = "Mn (mg/L)",
  Zn = "Zn (mg/L)",
  SAT_ACIDEZ = "Sat. acidez (%)"
)

vars <- names(unidades)

# Mínimo de muestras por año para dibujar un punto en la tendencia
n_min_punto <- 5

# -----------------------------
# USER INTERFACE
# -----------------------------

ui <- fluidPage(

  theme = bslib::bs_theme(version = 4, bootswatch = "minty"),

  titlePanel("Explorador de Suelos - Laboratorio de Análisis Agronómicos TEC"),

  sidebarLayout(

    sidebarPanel(

      h3("Filtros geográficos"),

      selectInput("provincia", "Provincia:", choices = NULL),
      selectInput("canton",    "Cantón:",    choices = NULL),
      selectInput("distrito",  "Distrito:",  choices = NULL),

      hr(),

      h3("Tendencia temporal"),

      selectInput("variable", "Variable:",
                  choices = setNames(vars, unidades)),

      checkboxInput("por_canton", "Ver tendencia por cantón", value = FALSE),

      actionButton("ver_tendencia", "Mostrar tendencia", class = "btn-success"),

      hr(),

      helpText(
        if (!is.na(fecha_corte)) paste("Base actualizada al", fecha_corte) else NULL
      )
    ),

    mainPanel(

      h3("Promedios de suelo"),

      textOutput("n_muestras"),

      DTOutput("tabla_promedios"),

      br(),

      plotOutput("grafico_tendencia", height = "450px"),

      helpText(
        "Nota: las tendencias temporales son descriptivas y no corresponden a",
        "muestreos repetidos en los mismos sitios. Los puntos con menos de",
        n_min_punto, "muestras en el año no se muestran.",
        "La mayor parte de la variación ocurre dentro de cada distrito:",
        "estos promedios no sustituyen el análisis de suelo de cada finca."
      )
    )
  )
)

# -----------------------------
# SERVER
# -----------------------------

server <- function(input, output, session) {

  # Provincias
  observe({
    updateSelectInput(
      session, "provincia",
      choices = c("Todos", sort(unique(datos_suelos_clean$provincia))),
      selected = "Todos"
    )
  })

  # Cantones
  observeEvent(input$provincia, {
    df <- datos_suelos_clean
    if (input$provincia != "Todos") df <- df %>% filter(provincia == input$provincia)

    updateSelectInput(
      session, "canton",
      choices = c("Todos", sort(unique(df$canton))),
      selected = "Todos"
    )
  })

  # Distritos
  observeEvent(input$canton, {
    df <- datos_suelos_clean
    if (input$provincia != "Todos") df <- df %>% filter(provincia == input$provincia)
    if (input$canton != "Todos")    df <- df %>% filter(canton == input$canton)

    updateSelectInput(
      session, "distrito",
      choices = c("Todos", sort(unique(df$distrito))),
      selected = "Todos"
    )
  })

  # -----------------------------
  # Dataset filtrado
  # -----------------------------

  datos_filtrados <- reactive({

    req(input$provincia, input$canton, input$distrito)

    df <- datos_suelos_clean
    if (input$provincia != "Todos") df <- df %>% filter(provincia == input$provincia)
    if (input$canton != "Todos")    df <- df %>% filter(canton == input$canton)
    if (input$distrito != "Todos")  df <- df %>% filter(distrito == input$distrito)

    df
  })

  output$n_muestras <- renderText({
    paste("Muestras en la selección:", nrow(datos_filtrados()))
  })

  # -----------------------------
  # Promedios generales
  # -----------------------------

  promedios <- reactive({

    datos_filtrados() %>%
      select(all_of(vars)) %>%
      pivot_longer(everything(), names_to = "Variable", values_to = "valor") %>%
      filter(!is.na(valor)) %>%
      group_by(Variable) %>%
      summarise(
        n = n(),
        Media = round(mean(valor), 2),
        Mediana = round(median(valor), 2),
        .groups = "drop"
      ) %>%
      mutate(Variable = factor(Variable, levels = vars)) %>%
      arrange(Variable) %>%
      mutate(Variable = unname(unidades[as.character(Variable)]))
  })

  output$tabla_promedios <- renderDT({
    datatable(promedios(), options = list(pageLength = 15, dom = "t"), rownames = FALSE)
  })

  # -----------------------------
  # Gráfico de tendencia
  # -----------------------------

  output$grafico_tendencia <- renderPlot({

    req(input$ver_tendencia)

    v <- isolate(input$variable)
    agrupar <- if (isolate(input$por_canton)) c("anio", "canton") else "anio"

    df <- isolate(datos_filtrados()) %>%
      filter(!is.na(.data[[v]])) %>%
      group_by(across(all_of(agrupar))) %>%
      summarise(valor = mean(.data[[v]]), n = n(), .groups = "drop") %>%
      filter(n >= n_min_punto)

    if (nrow(df) == 0) {
      plot.new()
      text(0.5, 0.5, "No hay suficientes datos para esta selección")
      return(invisible())
    }

    if (isolate(input$por_canton)) {

      subtitulo <- if (isolate(input$provincia) != "Todos") {
        paste("Provincia de", isolate(input$provincia))
      } else {
        "Todas las provincias"
      }

      ggplot(df, aes(anio, valor, color = canton, group = canton)) +
        geom_line(linewidth = 1.1) +
        geom_point(size = 2.5) +
        scale_x_continuous(breaks = unique(df$anio)) +
        theme_minimal(base_size = 13) +
        labs(
          title = paste("Tendencia anual de", unidades[[v]], "por cantón"),
          subtitle = subtitulo,
          x = "Año", y = unidades[[v]], color = "Cantón"
        )

    } else {

      ggplot(df, aes(anio, valor)) +
        geom_line(linewidth = 1.3, color = "darkgreen") +
        geom_point(aes(size = n), color = "darkgreen") +
        scale_size_continuous(name = "Muestras", range = c(2, 6)) +
        scale_x_continuous(breaks = unique(df$anio)) +
        theme_minimal(base_size = 13) +
        labs(title = paste("Tendencia de", unidades[[v]]),
             x = "Año", y = unidades[[v]])
    }
  })
}

# -----------------------------
# RUN APP
# -----------------------------

shinyApp(ui = ui, server = server)

# -----------------------------
# PUBLISH APP
# -----------------------------

# Las credenciales NO van en este archivo. Configurarlas una sola vez en la
# consola (no en el script) con el token nuevo de shinyapps.io:
# rsconnect::setAccountInfo(name = "avega", token = "...", secret = "...")

# Subir los tres archivos: app.R, datos_suelos_clean.rds, fecha_corte.rds
# rsconnect::deployApp(appName = "suelosCR")

# Si se traba:
# rsconnect::terminateApp("suelosCR")
