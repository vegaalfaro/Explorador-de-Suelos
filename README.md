# Explorador de Suelos

Código y datos del artículo:

> Vega-Alfaro, A., Rojas-Valerio, S., Murillo-Moya, M., Fallas-Chinchilla, G., & Esquivel-Segura, E. (2026). La fertilidad de los suelos agrícolas varía principalmente a escala local: evidencia de una década de análisis del Laboratorio de Análisis Agronómicos del TEC. *Agronomía Costarricense* (en revisión).

Incluye la base histórica de análisis químicos de suelo del Laboratorio de Análisis Agronómicos (LAA) del Instituto Tecnológico de Costa Rica (2016–2026), el script con todos los análisis del artículo y la aplicación Shiny **Explorador de Suelos**.

- Aplicación en línea: https://avega.shinyapps.io/suelosCR/
- DOI del código y los datos: [agregar DOI de Zenodo]

## Estructura

```
Explorador-de-Suelos/
├── analisis/
│   └── suelos_analisis.R      Todos los análisis del artículo, en el orden del manuscrito
├── app/
│   ├── app.R                  Aplicación Shiny
│   ├── datos_suelos_clean.rds Base depurada (la genera el script de análisis)
│   └── fecha_corte.rds
├── datos/
│   ├── base_suelos_LAA_2016_2026.csv   Base completa: 6 022 muestras
│   ├── diccionario_variables.csv       Descripción y unidades de cada columna
│   ├── limpieza/revision_limpieza.xlsx Registro de la limpieza: base cruda (6 603) a base (6 022)
│   └── cantones_cr.geojson             Límites cantonales del IGN (para los mapas)
└── resultados/
    ├── tablas/                Cuadros y números que cita el manuscrito
    └── figuras/               Figuras del manuscrito y mapas suplementarios
```

## Cómo reproducir el análisis

1. Clone o descargue este repositorio y abra `Explorador-de-Suelos.Rproj` en RStudio.
2. Instale los paquetes con `renv::restore()`. Se necesita R 4.2 o superior (lee los textos en UTF-8).
3. Ejecute:

```r
source("analisis/suelos_analisis.R")
```

El script tarda menos de un minuto. Guarda las tablas en `resultados/tablas/`, las figuras en `resultados/figuras/` y actualiza la base de la app en `app/`.

| Sección del script | Resultado en el manuscrito |
|---|---|
| 1. Importar y revisar distritos | Métodos: asignación de distritos |
| 2. Depuración de atípicos | Métodos: 239 de 6 022 registros excluidos |
| 3. Cobertura | Figura 1 y texto de Resultados |
| 4. Estadística descriptiva | Cuadro 1 y Cuadro S1 |
| 5. Correlaciones de Spearman | Figura 2 |
| 6. PCA | Figura 3 |
| 7. Modelos mixtos | Figura 4 y Cuadro S2 |
| 8. Mapas por cantón | Figura 1 y Figuras S1–S12 |
| 9. Exportar base para la app | `app/` |

## Ejecutar la aplicación localmente

```r
shiny::runApp("app")
```

## Licencia

- Código: MIT (ver `LICENSE`).
- Datos: CC BY 4.0. Si los usa, cite el artículo y el DOI de este repositorio.

## Contacto

Andrey Vega-Alfaro, Escuela de Ingeniería en Agronomía, Instituto Tecnológico de Costa Rica. a.vega@itcr.ac.cr
