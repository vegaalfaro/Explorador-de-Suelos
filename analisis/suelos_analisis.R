# ____________________________________________________________________________
# Análisis de Datos Históricos de Suelo
# Laboratorio de Análisis Agronómicos TEC San Carlos
# Ing. Agr. Andrey Alonso Vega, PhD Ing. For. Edwin Segura Esquivel, PhD
#_____________________________________________________________________________

# Fecha Inicio 2025-11-20
# Actualizacion 2026-01-20, 2026-03-05, 2026-10-14
# Actualizacion 2026-12-02: base nueva 2016-2026 (base_suelos_LAA_2016_2026.xlsx)
#   - Tercer nivel jerárquico: distrito oficial (antes "localidad" en texto libre)
#   - Nombres de columna en minúscula (como vienen en la base nueva)
#   - SAT_ACIDEZ ya viene en % (no multiplicar por 100)
#   - Unidades: cmol(+)/L y mg/L (Olsen modificado / KCl)
#   - Mapas con promedios por cantón (antes se pintaba una muestra por polígono)
#   - PCA unido por id de fila (antes bind_cols desalineaba filas)
#   - Cada sección produce los números que pide el manuscrito
# Actualizacion 2026-12-10: versión para GitHub
#   - Se ejecuta desde suelosCR.Rproj (rutas relativas a la raíz del repositorio)
#   - Lee la base pública en CSV (datos/base_suelos_LAA_2016_2026.csv)
#   - Tablas en resultados/tablas, figuras en resultados/figuras
#   - Si falta la capa de cantones, se omiten los mapas y la sección 9 sí corre
#   - Exporta la base de la app directo a app/
#   - normalizar() usa stringi: mismo resultado en cualquier sistema operativo
#   - Sin dependencia de janitor para los nombres de la capa de cantones
#   - "N/A" en lugar_anotado se trata como faltante (antes contaba como "combinado")

# Estructura (sigue el orden del manuscrito):
#   0. Configuración
#   1. Importar y revisar distritos
#   2. Depuración de atípicos (|z| > 3,6)
#   3. Cobertura (Figura 1, texto de Resultados)
#   4. Estadística descriptiva (Cuadro 1)
#   5. Correlaciones de Spearman (Figura 2)
#   6. PCA (Figura 3)
#   7. Modelos mixtos: descomposición de la varianza (Figura 4, Cuadro S2)
#   8. Mapas por cantón (Figuras S1-S12)
#   9. Exportar base para la app Shiny

# Librerías ####

library(readr)
library(writexl)
library(dplyr)
library(tidyr)
library(purrr)
library(stringr)
library(ggplot2)
library(Hmisc)      # rcorr: significancia de correlaciones
library(GGally)     # ggpairs
library(factoextra) # gráficos de PCA
library(ggpubr)     # figura compuesta
library(lme4)       # modelos mixtos
library(sf)         # mapas

# Evitar conflicto de nombres entre Hmisc y dplyr
summarize <- dplyr::summarize
src       <- dplyr::src

#______________________________________________________________________________
# 0. Configuración y Carpintería ####
#______________________________________________________________________________

archivo_base <- "datos/base_suelos_LAA_2016_2026.csv"

# Fecha de corte de la base. Se reporta en Métodos: "registros ingresados
# hasta el ..." La app muestra la base viva; el paper describe esta versión.
fecha_corte <- "2026-11-30"   # AJUSTAR a la fecha real de la base

# Período analizado
anios <- 2016:2026

# Umbral de atípicos (desviaciones estándar)
umbral_z <- 3.6

# Mínimo de muestras para pintar un cantón en los mapas
n_min_mapa <- 10

# Mínimo de muestras por grupo en los modelos mixtos (sección 7).
# Con la base 2016-2026 hay muchos cantones con 1-5 muestras. 
n_min_canton_modelo   <- 10
n_min_distrito_modelo <- 5

# Entradas combinadas ("Quesada/Florencia", "Fortuna, El Tanque").
# TRUE: se usan con el distrito asignado. FALSE: quedan sin distrito
# (siguen en descriptivos y PCA, no se usan en los modelos mixtos).
usar_combinados <- TRUE

# Variables
vars       <- c("pH", "Acidez", "Ca", "Mg", "K", "Cu", "Mn", "Fe", "Zn", "P",
                "CICE", "SAT_ACIDEZ")
vars_log   <- c("K", "P", "Fe", "Mn", "Cu", "Zn")              # z sobre log10
vars_z     <- c("pH", "Acidez", "Ca", "Mg", "K", "CICE")       # z clásico
vars_pca   <- c("pH", "Acidez", "CICE", "Ca", "Mg", "K", "P", "Fe", "Mn", "Zn", "Cu")
vars_log1p <- c("Acidez", "CICE", "Ca", "Mg", "K")             # log(1+x) antes del PCA

unidades <- c(
  pH = "pH", Acidez = "Acidez (cmol(+)/L)", Ca = "Ca (cmol(+)/L)",
  Mg = "Mg (cmol(+)/L)", K = "K (cmol(+)/L)", Cu = "Cu (mg/L)",
  Mn = "Mn (mg/L)", Fe = "Fe (mg/L)", Zn = "Zn (mg/L)",
  P = "P (mg/L)", CICE = "CICE (cmol(+)/L)", SAT_ACIDEZ = "Sat. acidez (%)"
)

# Niveles críticos generales para Costa Rica (Bertsch, 1987).
# sentido "menor": limitante si el valor está por debajo del nivel.
# sentido "mayor": limitante si el valor está por encima (acidez, saturación).
niveles_criticos <- tribble(
  ~variable,    ~nivel, ~sentido,
  "pH",          5.5,   "menor",
  "Acidez",      0.5,   "mayor",
  "Ca",          4,     "menor",
  "Mg",          1,     "menor",
  "K",           0.2,   "menor",
  "CICE",        5,     "menor",
  "P",           10,    "menor",
  "Zn",          3,     "menor",
  "Cu",          1,     "menor",
  "Fe",          10,    "menor",
  "Mn",          5,     "menor",
  "SAT_ACIDEZ",  10,    "mayor"
)

# Crear directorios
dir.create("resultados/tablas",   recursive = TRUE, showWarnings = FALSE)
dir.create("resultados/figuras", recursive = TRUE, showWarnings = FALSE)

# Normalizar textos para comparar nombres (minúscula, sin tildes ni espacios extra)
normalizar <- function(x) {
  x |>
    # stringi quita las tildes igual en Windows, Mac y Linux
    # (iconv con TRANSLIT da resultados distintos según el sistema operativo)
    stringi::stri_trans_general("Latin-ASCII") |>
    tolower() |>
    str_squish()
}

#______________________________________________________________________________
# 1. Importar y revisar distritos ####
#______________________________________________________________________________

datos_suelos <- read_csv(archivo_base, na = "", show_col_types = FALSE) |>
  mutate(
    # "NR" y "N/A" significan no registrado: se tratan como dato faltante.
    # (Antes "N/A" contaba como lugar "combinado" por la barra.)
    across(c(localidad, lugar_anotado),
           ~ if_else(normalizar(.x) %in% c("nr", "n/a", "na", ""), NA_character_, .x)),
    id = row_number()
  ) |>
  filter(anio %in% anios)

# 1.1 Correcciones puntuales de distrito ####
# Casos detectados el 2026-12-02 donde el lugar anotado es un distrito oficial
# del mismo cantón pero quedó sin asignar o en otro distrito.
# Lo ideal es corregirlo en el script de limpieza; mientras tanto se corrige aquí.
correcciones_distrito <- tribble(
  ~canton,       ~lugar_anotado, ~distrito_nuevo,
  "San Carlos",  "Cutris",       "Cutris",
  "San Carlos",  "Pocosol",      "Pocosol",
  "Pococí",      "Cariari",      "Cariari",
  "Pococí",      "La Rita",      "Rita"
)

datos_suelos <- datos_suelos |>
  left_join(correcciones_distrito, by = c("canton", "lugar_anotado")) |>
  mutate(
    corregido = !is.na(distrito_nuevo) & (is.na(distrito) | distrito != distrito_nuevo),
    distrito  = coalesce(distrito_nuevo, distrito)
  ) |>
  select(-distrito_nuevo)

# 1.2 Origen del distrito ####
# Para reportar en Métodos cómo se asignó el distrito a cada muestra:
#   exacto      : el lugar anotado es el nombre del distrito (sin contar tildes)
#   aproximado  : difiere en 1-3 letras (error de digitación: Monterrrey)
#   combinado   : se anotaron dos lugares ("Quesada/Florencia")
#   diccionario : poblado asignado a su distrito (Pavón -> El Amparo)
#   sin asignar : no se pudo asignar distrito
datos_suelos <- datos_suelos |>
  mutate(
    a = normalizar(lugar_anotado),
    b = normalizar(distrito),
    dist_letras = map2_dbl(a, b, ~ if (is.na(.x) || is.na(.y)) NA else adist(.x, .y)[1, 1]),
    origen_distrito = case_when(
      is.na(distrito)                    ~ "sin asignar",
      str_detect(lugar_anotado, "[/,]")  ~ "combinado",
      a == b                             ~ "exacto",
      dist_letras <= 3                   ~ "aproximado",
      corregido                          ~ "corrección manual",
      TRUE                               ~ "diccionario"
    )
  ) |>
  select(-a, -b, -dist_letras)

if (!usar_combinados) {
  datos_suelos <- datos_suelos |>
    mutate(distrito = if_else(origen_distrito == "combinado", NA_character_, distrito))
}

# Tabla para Métodos: cómo se asignó el distrito
tabla_origen_distrito <- datos_suelos |>
  count(origen_distrito) |>
  mutate(porcentaje = round(100 * n / sum(n), 1)) |>
  arrange(desc(n))

tabla_origen_distrito

# Para revisar con alguien que conozca la zona: cada lugar anotado y el
# distrito asignado (excepto los exactos)
revisar_distritos <- datos_suelos |>
  filter(origen_distrito != "exacto") |>
  count(provincia, canton, lugar_anotado, distrito, origen_distrito,
        name = "n_muestras") |>
  arrange(origen_distrito, canton, desc(n_muestras))

write_xlsx(
  list(origen = tabla_origen_distrito, revisar = revisar_distritos),
  "resultados/tablas/revision_distritos.xlsx"
)

#______________________________________________________________________________
# 2. Depuración de atípicos ####
#______________________________________________________________________________

# Criterios (Métodos):
# (i)  z sobre log10(x + 0,01) para K, P, Fe, Mn, Cu, Zn
# (ii) z clásico para pH, Acidez, Ca, Mg, K, CICE
# SAT_ACIDEZ no se depura por z: es un índice derivado y acotado (0-100 %).
# Se excluyen las muestras con |z| > 3,6 en cualquiera de los dos criterios.

z <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)

datos_suelos <- datos_suelos |>
  mutate(
    across(all_of(vars_log), ~ z(log10(.x + 0.01)), .names = "zlog_{.col}"),
    across(all_of(vars_z),   ~ z(.x),               .names = "z_{.col}")
  ) |>
  mutate(
    atipico_log = if_any(starts_with("zlog_"), ~ abs(.x) > umbral_z),
    atipico_z   = if_any(starts_with("z_"),    ~ abs(.x) > umbral_z),
    # Un NA en z (dato faltante) no cuenta como atípico
    atipico     = coalesce(atipico_log, FALSE) | coalesce(atipico_z, FALSE),
    # Saturación fuera de 0-100 % se considera inválida
    SAT_ACIDEZ  = if_else(SAT_ACIDEZ < 0 | SAT_ACIDEZ > 100, NA_real_, SAT_ACIDEZ)
  ) |>
  select(-starts_with("zlog_"), -starts_with("z_"))

# Comparar con la columna atipico_z36 que trae la base (debería coincidir
# si se corre con todos los años; si cambia "anios", cambian las medias y los z)
table(script = datos_suelos$atipico, base = datos_suelos$atipico_z36)

datos_suelos_clean <- datos_suelos |>
  filter(!atipico)

# Números para Métodos y Resultados
depuracion <- tibble(
  n_inicial   = nrow(datos_suelos),
  n_excluidos = sum(datos_suelos$atipico),
  pct_excluido = round(100 * mean(datos_suelos$atipico), 1),
  n_depurado  = nrow(datos_suelos_clean),
  atipicos_por_criterio_log = sum(datos_suelos$atipico_log, na.rm = TRUE),
  atipicos_por_criterio_z   = sum(datos_suelos$atipico_z,   na.rm = TRUE)
)

depuracion

#______________________________________________________________________________
# 3. Cobertura ####
#______________________________________________________________________________

resumen_cobertura <- function(d) {
  d |>
    summarize(
      n_muestras   = n(),
      n_provincias = n_distinct(provincia),
      n_cantones   = n_distinct(canton, na.rm = TRUE),
      n_distritos  = n_distinct(paste(canton, distrito)[!is.na(distrito)]),
      sin_distrito = sum(is.na(distrito))
    )
}

# Antes y después de depurar (texto de Resultados)
cobertura <- bind_rows(
  inicial  = resumen_cobertura(datos_suelos),
  depurado = resumen_cobertura(datos_suelos_clean),
  .id = "base"
)

cobertura

# Muestras por provincia y cantón
resumen_canton <- datos_suelos |>
  group_by(provincia, canton) |>
  summarize(
    n_distritos = n_distinct(distrito, na.rm = TRUE),
    n_muestras  = n(),
    .groups = "drop"
  ) |>
  mutate(pct = round(100 * n_muestras / sum(n_muestras), 1)) |>
  arrange(desc(n_muestras))

resumen_canton

# Cobertura por año. muestras y cantones representados.
cobertura_anual <- datos_suelos_clean |>
  group_by(anio) |>
  summarize(
    n_muestras = n(),
    n_cantones = n_distinct(canton, na.rm = TRUE),
    pct_san_carlos = round(100 * mean(canton == "San Carlos", na.rm = TRUE), 1),
    .groups = "drop"
  )

cobertura_anual

write_xlsx(
  list(cobertura = cobertura, depuracion = depuracion,
       por_canton = resumen_canton, por_anio = cobertura_anual),
  "resultados/tablas/cobertura.xlsx"
)

#______________________________________________________________________________
# 4. Estadística descriptiva (Cuadro 1) ####
#______________________________________________________________________________

cuadro1 <- datos_suelos_clean |>
  select(all_of(vars)) |>
  pivot_longer(everything(), names_to = "variable", values_to = "valor") |>
  filter(!is.na(valor)) |>
  group_by(variable) |>
  summarize(
    n       = n(),
    media   = mean(valor),
    ic_inf  = media - qt(0.975, n - 1) * sd(valor) / sqrt(n),
    ic_sup  = media + qt(0.975, n - 1) * sd(valor) / sqrt(n),
    mediana = median(valor),
    p10     = quantile(valor, 0.10),
    p90     = quantile(valor, 0.90),
    .groups = "drop"
  ) |>
  left_join(niveles_criticos, by = "variable") |>
  left_join(
    # % de muestras en condición limitante
    datos_suelos_clean |>
      select(all_of(vars)) |>
      pivot_longer(everything(), names_to = "variable", values_to = "valor") |>
      filter(!is.na(valor)) |>
      left_join(niveles_criticos, by = "variable") |>
      group_by(variable) |>
      summarize(
        pct_limitante = 100 * mean(if_else(sentido == "menor", valor < nivel, valor > nivel)),
        .groups = "drop"
      ),
    by = "variable"
  ) |>
  mutate(variable = factor(variable, levels = vars)) |>
  arrange(variable)

# Versión para publicar
cuadro1_pub <- cuadro1 |>
  transmute(
    Variable   = unidades[as.character(variable)],
    n,
    Media      = round(media, 2),
    `IC 95%`   = paste0(round(ic_inf, 2), "–", round(ic_sup, 2)),
    Mediana    = round(mediana, 2),
    `P10–P90`  = paste0(round(p10, 2), "–", round(p90, 2)),
    `Nivel crítico` = paste(if_else(sentido == "menor", "<", ">"), nivel),
    `% limitante`   = round(pct_limitante, 1)
  )

cuadro1_pub

write_xlsx(cuadro1_pub, "resultados/tablas/cuadro1_descriptivo.xlsx")

# Promedios por provincia y cantón (tabla anexo)
resumen_pub <- datos_suelos_clean |>
  group_by(provincia, canton) |>
  summarize(
    n = n(),
    across(all_of(vars), list(
      media = ~ mean(.x, na.rm = TRUE),
      me    = ~ qt(0.975, sum(!is.na(.x)) - 1) * sd(.x, na.rm = TRUE) /
        sqrt(sum(!is.na(.x)))
    )),
    .groups = "drop"
  )

# Formato "media ± margen" (el margen no se calcula con n < 2)
for (v in vars) {
  resumen_pub[[v]] <- if_else(
    is.na(resumen_pub[[paste0(v, "_me")]]),
    as.character(round(resumen_pub[[paste0(v, "_media")]], 2)),
    paste0(round(resumen_pub[[paste0(v, "_media")]], 2), " ± ",
           round(resumen_pub[[paste0(v, "_me")]], 2))
  )
}

resumen_pub <- resumen_pub |>
  select(provincia, canton, n, all_of(vars)) |>
  arrange(provincia, desc(n))

write_xlsx(resumen_pub, "resultados/tablas/resumen_pub_canton.xlsx")

#______________________________________________________________________________
# 5. Correlaciones de Spearman (Figura 2) ####
#______________________________________________________________________________

suelo_sel <- datos_suelos_clean |>
  select(all_of(vars_pca))

# Coeficientes y significancia
rc <- rcorr(as.matrix(suelo_sel), type = "spearman")

tabla_rho <- round(rc$r, 2)
tabla_p   <- round(rc$P, 4)

# Pares citados en el texto de Resultados (revisar que sigan siendo ciertos)
pares_texto <- tribble(
  ~v1,      ~v2,
  "Ca",     "Mg",
  "Ca",     "CICE",
  "Mg",     "CICE",
  "pH",     "Ca",
  "pH",     "Mg",
  "pH",     "CICE",
  "pH",     "Acidez",
  "pH",     "Mn",
  "Acidez", "Mn",
  "P",      "K",
  "P",      "Zn"
) |>
  mutate(
    rho = map2_dbl(v1, v2, ~ tabla_rho[.x, .y]),
    p   = map2_dbl(v1, v2, ~ tabla_p[.x, .y])
  )

pares_texto

write_xlsx(
  list(rho = as.data.frame(tabla_rho) |> tibble::rownames_to_column("variable"),
       p   = as.data.frame(tabla_p)   |> tibble::rownames_to_column("variable"),
       pares_texto = pares_texto),
  "resultados/tablas/correlaciones_spearman.xlsx"
)

# Correlograma
fig2 <- ggpairs(
  suelo_sel,
  lower = list(continuous = wrap("smooth_loess", se = FALSE, colour = "grey40",
                                 alpha = 0.3, size = 0.3)),
  diag  = list(continuous = "densityDiag"),
  upper = list(continuous = wrap("cor", method = "spearman", size = 3))
) +
  theme_test() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

ggsave("resultados/figuras/correlograma.png", fig2, width = 36, height = 24, units = "cm", dpi = 600)

#______________________________________________________________________________
# 6. PCA (Figura 3) ####
#______________________________________________________________________________

# Observaciones completas; se guarda el id para unir los scores sin desalinear
datos_pca <- datos_suelos_clean |>
  select(id, all_of(vars_pca)) |>
  drop_na() |>
  mutate(across(all_of(vars_log1p), log1p))

pca_core <- prcomp(
  datos_pca |> select(all_of(vars_pca)),
  center = TRUE,
  scale. = TRUE
)

# Varianza explicada (Resultados: Dim1, Dim2)
summary(pca_core)
get_eigenvalue(pca_core)

# Cargas
round(pca_core$rotation[, 1:3], 3)

# Contribuciones (%) a Dim1 y Dim2, para el texto
contribuciones <- get_pca_var(pca_core)$contrib[, 1:3] |>
  round(1) |>
  as.data.frame() |>
  tibble::rownames_to_column("variable") |>
  arrange(desc(Dim.1))

contribuciones

write_xlsx(
  list(varianza = get_eigenvalue(pca_core) |> tibble::rownames_to_column("dim"),
       contribuciones = contribuciones),
  "resultados/tablas/pca.xlsx"
)

# Scores unidos por id
pca_scores <- as_tibble(pca_core$x[, 1:3]) |>
  mutate(id = datos_pca$id)

# Figura 3
pc1_pc2 <- fviz_pca_var(
  pca_core, axes = c(1, 2), col.var = "cos2",
  gradient.cols = c("darkorchid4", "gold", "darkorange"), repel = TRUE
) +
  ggtitle("") + labs(color = expression(cos^2)) + theme_test()

dim1 <- fviz_contrib(pca_core, choice = "var", axes = 1) +
  theme_test() + labs(title = "", y = "Contribución (%)", x = NULL)

dim2 <- fviz_contrib(pca_core, choice = "var", axes = 2) +
  theme_test() + labs(title = "", y = "Contribución (%)", x = NULL)

fig3 <- ggarrange(
  pc1_pc2,
  ggarrange(dim1, dim2, ncol = 1, labels = c("B", "C")),
  ncol = 2, labels = "A", widths = c(1.3, 1)
)

ggsave("resultados/figuras/figura3_pca.png", fig3, width = 10, height = 6, units = "in", dpi = 600)

#______________________________________________________________________________
# 7. Modelos mixtos: descomposición de la varianza (Figura 4) ####
#______________________________________________________________________________

# Modelo (Ecuación 1):
#   y = mu + provincia + cantón(provincia) + distrito(cantón) + error
# El error es la variación dentro de distrito.
# Se usan solo muestras con distrito asignado.

datos_mod_todos <- datos_suelos_clean |>
  filter(!is.na(canton), !is.na(distrito))

# Modelo principal: cantones con >= n_min_canton_modelo muestras y
# distritos con >= n_min_distrito_modelo muestras
cantones_ok <- datos_mod_todos |>
  count(canton) |>
  filter(n >= n_min_canton_modelo) |>
  pull(canton)

datos_mod <- datos_mod_todos |>
  filter(canton %in% cantones_ok) |>
  group_by(canton, distrito) |>
  filter(n() >= n_min_distrito_modelo) |>
  ungroup()

# Números para Métodos: cuánto queda en el modelo principal
base_modelo <- tibble(
  base = c("con distrito", "modelo principal"),
  n_muestras   = c(nrow(datos_mod_todos), nrow(datos_mod)),
  n_provincias = c(n_distinct(datos_mod_todos$provincia), n_distinct(datos_mod$provincia)),
  n_cantones   = c(n_distinct(datos_mod_todos$canton), n_distinct(datos_mod$canton)),
  n_distritos  = c(n_distinct(paste(datos_mod_todos$canton, datos_mod_todos$distrito)),
                   n_distinct(paste(datos_mod$canton, datos_mod$distrito)))
)

base_modelo

descomponer <- function(variable, data, transformar = FALSE, con_anio = FALSE) {
  d <- data
  if (transformar) d[[variable]] <- log10(d[[variable]] + 0.01)
  
  efectos <- "(1 | provincia) + (1 | provincia:canton) + (1 | provincia:canton:distrito)"
  if (con_anio) efectos <- paste(efectos, "+ (1 | anio)")
  
  mod <- lmer(as.formula(paste(variable, "~", efectos)), data = d, REML = TRUE,
              control = lmerControl(optimizer = "bobyqa"))
  
  as.data.frame(VarCorr(mod)) |>
    transmute(
      nivel = recode(grp,
                     "provincia" = "Provincia",
                     "provincia:canton" = "Cantón",
                     "provincia:canton:distrito" = "Distrito",
                     "anio" = "Año",
                     "Residual" = "Residual"),
      varianza = vcov,
      pct = 100 * vcov / sum(vcov)
    ) |>
    mutate(variable = variable, singular = isSingular(mod))
}

# 7.1 Modelo principal ####
tabla_var <- map_dfr(vars, descomponer, data = datos_mod)

orden_niveles <- c("Provincia", "Cantón", "Distrito", "Año", "Residual")

tabla_var_ancha <- tabla_var |>
  mutate(nivel = factor(nivel, levels = orden_niveles)) |>
  select(variable, nivel, pct) |>
  pivot_wider(names_from = variable, values_from = pct) |>
  arrange(nivel) |>
  mutate(across(-nivel, ~ round(.x, 1)))

tabla_var_ancha

# Variables con algún componente estimado en cero (ajuste singular)
tabla_var |> filter(singular) |> distinct(variable)

# ¿Qué variables tienen menos residual que la suma de los niveles geográficos?
# (en la versión anterior solo Mg cumplía esto)
tabla_var |>
  group_by(variable) |>
  summarize(
    residual    = pct[nivel == "Residual"],
    geografico  = sum(pct[nivel != "Residual"]),
    residual_menor = residual < geografico,
    .groups = "drop"
  )

# 7.2 Sensibilidad: variables asimétricas en log10 ####
tabla_var_log <- map_dfr(vars_log, descomponer, data = datos_mod, transformar = TRUE)

# 7.3 Sensibilidad: año como efecto aleatorio ####
tabla_var_anio <- map_dfr(vars, descomponer, data = datos_mod, con_anio = TRUE)

# 7.4 Sensibilidad: todos los cantones y distritos (sin mínimos) ####
# Muestra cuánto cambian los componentes por los grupos con pocas muestras
tabla_var_todos <- map_dfr(vars, descomponer, data = datos_mod_todos)


# Cuadro S2: residual en cada versión
cuadro_s2 <- bind_rows(
  principal     = tabla_var,
  log10         = tabla_var_log,
  con_anio      = tabla_var_anio,
  sin_minimos   = tabla_var_todos,
  .id = "modelo"
) |>
  filter(nivel %in% c("Residual", "Año")) |>
  mutate(columna = paste(modelo, nivel, sep = "_")) |>
  select(variable, columna, pct) |>
  pivot_wider(names_from = columna, values_from = pct) |>
  mutate(across(-variable, ~ round(.x, 1)))

cuadro_s2

write_xlsx(
  list(base_modelo = base_modelo,
       principal = tabla_var_ancha,
       principal_largo = tabla_var,
       log10 = tabla_var_log,
       con_anio = tabla_var_anio,
       sin_minimos = tabla_var_todos,
       cuadro_s2 = cuadro_s2),
  "resultados/tablas/descomposicion_varianza.xlsx"
)

# Figura 4
colores <- c("Provincia" = "#66C2A5", "Cantón" = "#FC8D62",
             "Distrito" = "#8DA0CB", "Residual" = "white")

fig4 <- tabla_var |>
  mutate(
    nivel    = factor(nivel, levels = c("Provincia", "Cantón", "Distrito", "Residual")),
    variable = factor(variable, levels = vars)
  ) |>
  ggplot(aes(variable, pct / 100, fill = nivel)) +
  geom_col(width = 0.8, color = "grey20") +
  scale_fill_manual(values = colores) +
  scale_y_continuous(labels = scales::percent_format()) +
  labs(x = NULL, y = "Varianza explicada (%)", fill = NULL) +
  theme_classic(base_size = 14) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "top")

ggsave("resultados/figuras/figura4_varianza.png", fig4, width = 10, height = 6, units = "in", dpi = 600)

#______________________________________________________________________________
# 8. Mapas por cantón (Figura 1 y Figuras S1-S12) ####
#______________________________________________________________________________

# Requiere "datos/cantones_cr.geojson" (límites cantonales del IGN,
# descargados del servicio WFS del SNIT).
# Para mapas por distrito: en el WFS del IGN buscar la capa de límite
# distrital con bwk_client$getFeatureTypes(pretty = TRUE) y descargarla igual.

if (file.exists("datos/cantones_cr.geojson")) {
  
  cantones <- st_read("datos/cantones_cr.geojson", quiet = TRUE)
  # Nombres de columna en minúscula y sin tildes ("CANTÓN" -> "canton")
  names(cantones) <- normalizar(names(cantones))
  # La capa del IGN trae "canton" (nombre); se compara normalizado
  cantones <- cantones |>
    mutate(clave = normalizar(canton))
  
  # Promedios por cantón con la base depurada
  promedios_canton <- datos_suelos_clean |>
    filter(!is.na(canton)) |>
    group_by(canton) |>
    summarize(
      n_muestras = n(),
      across(all_of(vars), ~ mean(.x, na.rm = TRUE)),
      .groups = "drop"
    ) |>
    mutate(clave = normalizar(canton))
  
  # Cantones de la base que no se encontraron en la capa (debe dar 0 filas)
  anti_join(promedios_canton, st_drop_geometry(cantones), by = "clave")
  
  mapa <- cantones |>
    select(clave, geometry) |>
    left_join(promedios_canton, by = "clave")
  
  # Figura 1: cobertura (todas las muestras, antes de depurar)
  muestras_canton <- datos_suelos |>
    filter(!is.na(canton)) |>
    count(canton, name = "n_total") |>
    mutate(clave = normalizar(canton)) |>
    select(-canton)
  
  fig1 <- cantones |>
    left_join(muestras_canton, by = "clave") |>
    ggplot(aes(fill = log10(n_total + 1))) +
    geom_sf(color = "gray95", linewidth = 0.1) +
    scale_fill_gradient(
      low = "#e3f2fd", high = "#0d47a1", na.value = "grey80",
      name = "N° muestras",
      breaks = log10(c(1, 10, 100, 1000) + 1),
      labels = c("1", "10", "100", "1000")
    ) +
    theme_minimal()
  
  ggsave("resultados/figuras/figura1_cobertura.png", fig1, width = 18, height = 12, units = "cm", dpi = 600)
  
  # Paletas por grupo de variables
  gris_na <- "grey80"
  paletas <- list(
    reaccion = scale_fill_gradient(low = "#f7fbff", high = "#08306b", na.value = gris_na),
    bases    = scale_fill_gradient(low = "#f7fcf5", high = "#00441b", na.value = gris_na),
    micro    = scale_fill_gradient(low = "#ffffcc", high = "#800026", na.value = gris_na),
    fosforo  = scale_fill_gradient(low = "#fcfbfd", high = "#3f007d", na.value = gris_na),
    indices  = scale_fill_gradient(low = "#fff5eb", high = "#7f2704", na.value = gris_na)
  )
  
  grupo_paleta <- c(pH = "reaccion", Acidez = "reaccion", Ca = "bases", Mg = "bases",
                    K = "bases", CICE = "bases", Fe = "micro", Mn = "micro",
                    Cu = "micro", Zn = "micro", P = "fosforo", SAT_ACIDEZ = "indices")
  
  mapa_suelo <- function(v) {
    p <- ggplot() +
      # Sin muestras
      geom_sf(data = mapa, fill = "grey92", color = "white", linewidth = 0.1) +
      # Con muestras, pero menos de n_min_mapa
      geom_sf(data = filter(mapa, n_muestras < n_min_mapa),
              fill = "grey65", color = "white", linewidth = 0.1) +
      # Con suficientes muestras: color según el promedio
      geom_sf(data = filter(mapa, n_muestras >= n_min_mapa),
              aes(fill = .data[[v]]), color = "white", linewidth = 0.1) +
      paletas[[grupo_paleta[[v]]]] +
   #   coord_sf(xlim = c(-85.95, -83.3), ylim = c(9.75, 11.25)) +
      labs(fill = unidades[[v]],
           caption = paste0("Gris oscuro: menos de ", n_min_mapa,
                            " muestras. Gris claro: sin muestras.")) +
      theme_test()
    ggsave(paste0("resultados/figuras/mapa_", v, ".png"), p, width = 7, height = 6, units = "in", dpi = 600)    
  }
  
  # Hacer y guardar los 12 mapas
  mapas <- map(vars, mapa_suelo)
  
} else {
  warning("No se encontró datos/cantones_cr.geojson: se omiten los mapas.")
}


#______________________________________________________________________________
# 9. Exportar base para la app Shiny ####
#______________________________________________________________________________

datos_app <- datos_suelos_clean |>
  select(anio, mes, provincia, canton, distrito, localidad, all_of(vars))

saveRDS(datos_app, "app/datos_suelos_clean.rds")

# Guardar también la fecha de corte para mostrarla en la app
saveRDS(fecha_corte, "app/fecha_corte.rds")

# Versiones de R y de los paquetes usados (material suplementario)
writeLines(capture.output(sessionInfo()), "resultados/sessionInfo.txt")