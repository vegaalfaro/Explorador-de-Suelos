# Explorador de Suelos (app Shiny)

Copie aquí su `app.R` (o `ui.R` y `server.R`) y los archivos que use la app (por ejemplo `www/`).

La app debe leer `datos_app.csv` desde esta misma carpeta, con una ruta relativa:

```r
datos <- readr::read_csv("datos_app.csv")
```

Así funciona igual en su computadora, en shinyapps.io y para cualquier persona que clone el repositorio. `R/01_depuracion.R` genera este archivo.

## Publicar en shinyapps.io

```r
rsconnect::deployApp("app", appName = "suelosCR")
```

La carpeta `rsconnect/` que se crea al publicar está excluida de GitHub.
