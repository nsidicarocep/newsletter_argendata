# ==============================================================================
# Construcción de tabla larga: empleo, empresas y masa salarial
# Fuente: SRT - Serie histórica según sector económico CIIU Rev.4 (6 dígitos)
# Hojas utilizadas:
#   - Cuadro 7.1: Personas trabajadoras cubiertas  -> empleo
#   - Cuadro 7.2: Parte empleadora asegurada       -> empresas
#   - Cuadro 7.3: Masa salarial                    -> masa_salarial
# Salida: tibble con columnas fecha | rama_de_actividad | empleo | empresas | masa_salarial
# ==============================================================================

library(tidyverse)
library(readxl)
library(janitor)
library(lubridate)
library(scales)
library(ggrepel)
library(svglite)
library(showtext)
library(ggtext)  # agregar al inicio
options(OutDec = ",")
setwd('C:/Users/nlsid/OneDrive/Documentos/Fundar/')
# ==============================================================================
# CONFIGURACIÓN DE FUENTE
# ==============================================================================

# Registrar la fuente (apuntando al archivo .ttf descargado)
font_add(
  family  = "Aktiv",
  regular = r'(newsletter_argendata/graficos_argendata\AktivGrotesk-Regular.ttf)',
  italic = r'(newsletter_argendata/graficos_argendata\AktivGrotesk-Medium.ttf)',
  bold    = r'(newsletter_argendata/graficos_argendata\AktivGrotesk-Bold.ttf)'
)

# Activar showtext y fijar resolución (clave para que ggsave no descalibre tamaños)
showtext_auto()
showtext_opts(dpi = 300)

ruta_archivo <- "monitores/monitor-empresas/raw/Serie_historica_Segun_Sector_de_actividad_economica_CIIUrev4_6Digitos - UP.xlsx"

# Carpeta de salida (opcional, para exportar la tabla a CSV)
#outstub_graf <- "redes_argendata/output/graficos"
#outstub_tab <- "redes_argendata/output/tablas"

# Hojas a leer y el nombre de la variable que producen
hojas_a_leer <- tribble(
  ~hoja,         ~variable,
  "Cuadro 7.1",  "empleo",
  "Cuadro 7.2",  "empresas",
  "Cuadro 7.3",  "masa_salarial"
)

# ==============================================================================
# FUNCIÓN DE LECTURA
# ==============================================================================
# Lee una hoja del Excel y devuelve un tibble largo con:
# sector | codigo | descripcion | fecha | <variable>
# ------------------------------------------------------------------------------

leer_cuadro_6digitos <- function(ruta, hoja, nombre_variable) {
  
  datos_raw <- read_excel(ruta, sheet = hoja, col_names = FALSE)
  
  # Fila 5 contiene las fechas a partir de la columna 4
  fechas <- datos_raw[5, -c(1:3)] |>
    unlist() |>
    as.numeric() |>
    excel_numeric_to_date()
  
  # Detectar el fin de los datos (antes de notas o "Sin datos")
  fila_fin <- which(
    datos_raw[[1]] == "Sin datos " |
      str_detect(datos_raw[[1]], "^\\*|^Fuente|^Nota")
  ) |>
    min(na.rm = TRUE) - 1
  
  if (is.infinite(fila_fin)) fila_fin <- nrow(datos_raw)
  
  filas_datos <- 6:fila_fin
  
  # Renombrar columnas
  df <- datos_raw[filas_datos, ] |>
    set_names(c("sector_temp", "codigo", "descripcion", as.character(fechas)))
  
  # Propagar nombre del sector hacia abajo (las celdas combinadas quedan vacías)
  df <- df |>
    mutate(
      sector = if_else(sector_temp == "" | is.na(sector_temp),
                       NA_character_, sector_temp)
    ) |>
    fill(sector, .direction = "down") |>
    select(-sector_temp) |>
    filter(!is.na(codigo))
  
  # Pasar las columnas de fechas a numérico y pivotear a largo
  df_largo <- df |>
    mutate(across(-c(codigo, descripcion, sector), as.numeric)) |>
    pivot_longer(
      cols      = -c(codigo, descripcion, sector),
      names_to  = "fecha",
      values_to = nombre_variable
    ) |>
    mutate(
      fecha  = as.Date(fecha),
      codigo = as.character(codigo)
    ) |>
    filter(!is.na(fecha))
  
  return(df_largo)
}

# ==============================================================================
# LECTURA DE LAS TRES HOJAS
# ==============================================================================

df_empleo        <- leer_cuadro_6digitos(ruta_archivo, "Cuadro 7.1", "empleo")
df_empresas      <- leer_cuadro_6digitos(ruta_archivo, "Cuadro 7.2", "empresas")
df_masa_salarial <- leer_cuadro_6digitos(ruta_archivo, "Cuadro 7.3", "masa_salarial")

# ==============================================================================
# UNIÓN EN TABLA LARGA FINAL
# ==============================================================================
# Se hace full_join por (codigo, descripcion, sector, fecha) para conservar
# todas las combinaciones aunque alguna variable falte en alguna rama.
# ------------------------------------------------------------------------------

claves <- c("codigo", "descripcion", "sector", "fecha")

df_tabla_larga <- df_empleo |>
  full_join(df_empresas,      by = claves) |>
  full_join(df_masa_salarial, by = claves) |>
  # Renombrar el código de 6 dígitos como "rama_de_actividad"
  rename(rama_de_actividad = codigo) |>
  # Estructura final solicitada
  select(fecha, rama_de_actividad, empleo, empresas, masa_salarial,
         descripcion, sector) |>   # descripcion y sector quedan como columnas auxiliares
  arrange(fecha, rama_de_actividad)

# Filtrar datos
df_tabla_largo <- df_tabla_larga %>%
  filter(descripcion %in% c('Enseñanza inicial, jardín de infantes y primaria',
                            'Guarderías y jardines maternales'))

# Etiquetas para el final de cada serie
etiquetas_finales <- df_tabla_largo |>
  group_by(descripcion) |>
  filter(fecha == max(fecha)) |>
  ungroup() |>
  mutate(label = case_when(
    descripcion == "Enseñanza inicial, jardín de infantes y primaria" ~ "Enseñanza inicial,\njardín y primaria",
    descripcion == "Guarderías y jardines maternales" ~ "Guarderías y\njardines maternales"
  ))

# ==============================================================================
# GRÁFICO
# ==============================================================================

grafico <- ggplot(df_tabla_largo, aes(x = fecha, y = empresas, color = descripcion)) +
  geom_line(linewidth = 0.9) +
  #geom_point(size = 0.8, alpha = 0.6) +
  # Etiquetas directas al final de cada línea
  geom_text_repel(
    data = etiquetas_finales,
    aes(label = label),
    family             = "Aktiv",      # fuente personalizada
    nudge_x            = 140,
    hjust              = 0,
    direction          = "y",
    segment.color      = "transparent",
    #segment.size       = 0,
    #segment.linetype   = "none",
    min.segment.length = 0,
    size               = 4,
    fontface           = "italic",
    lineheight         = 0.9
  ) +
  scale_color_manual(values = c(
    "Enseñanza inicial, jardín de infantes y primaria" = "#E07B5C",
    "Guarderías y jardines maternales" = "#2A9D8F"
  )) +
  scale_y_continuous(
    limits = c(0, 4000),
    expand = expansion(mult = c(0, 0.05)),
    labels = label_number(big.mark = ".", decimal.mark = ",")
  ) +
  scale_x_date(
    expand      = expansion(mult = c(0, 0.14)),
    breaks      = seq(min(df_tabla_largo$fecha), max(df_tabla_largo$fecha), length.out = 5),
    date_labels = "%Y"
  ) +
  xlab('') +
  ylab('') +
  # base_family aplica la fuente a TODOS los textos del theme
  theme_classic(base_size = 12, base_family = "Aktiv") +
  theme(
    text               = element_text(color = "black"),
    legend.position    = "none",
    legend.title = element_blank(),
    legend.text        = element_markdown(family = "Aktiv", size = 11),
    plot.title         = element_text(family = "Aktiv", face = "bold", size = 14, color = "black", margin = margin(b = 4)),
    plot.subtitle      = element_text(family = "Aktiv", size = 10, color = "black", margin = margin(b = 12)),
    plot.caption       = element_text(family = "Aktiv", size = 8,  color = "black", hjust = 1),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_blank(),
    #axis.ticks         = element_blank(),
    legend.box.spacing = unit(0, "pt"),
    plot.margin = margin(t = 5, r = 15, b = 5, l = -18.5, unit = "pt"),
    legend.margin      = margin(t = 0, b = 0),
    axis.title.y       = element_text(family = "Aktiv", margin = margin(r = 8), color = "black"),
    axis.text.x        = element_text(family = "Aktiv", margin = margin(t = 10), size = 11),
    axis.text.y        = element_text(family = "Aktiv", margin = margin(r = 10), size = 11),
    #plot.margin        = margin(t = 10, r = 80, b = 10, l = 10)  # espacio a la derecha
  )

grafico

# ==============================================================================
# EXPORTAR
# ==============================================================================
#write_csv(df_tabla_largo, file.path(outstub_tab, 'evolucion_jardines.csv'))

ggsave(
  filename = file.path( "newsletter_argendata/graficos_argendata/evolucion_jardines.svg"),
  plot     = grafico,
  device   = svglite,
  bg       = "white",
  width    = 10,
  height   = 5.5
)

ggsave(
  filename = file.path("newsletter_argendata/graficos_argendata/evolucion_jardines.png"),
  plot     = grafico,
  device   = "png",
  bg       = "white",
  width    = 10,
  height   = 5.5,
  dpi      = 300
)

