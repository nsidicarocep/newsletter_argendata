# ============================================================================
# Empalme VAB por sector: Argendata (1900-2022) + INDEC Cuadro 3 (2023-2025)
# ----------------------------------------------------------------------------
# Las dos series son conceptualmente la misma (VAB a precios de 2004) y de
# hecho coinciden en niveles en el solape 2004-2022. Se ancla el empalme en
# 2022 del CSV y se proyecta hacia adelante (2023-2025) aplicando las
# variaciones interanuales del Cuadro 3 del INDEC, sector por sector.
# ============================================================================

library(tidyverse)
library(readxl)

raw_dir <- file.path("newsletter_argendata", "raw")
outstub <- 'newsletter_argendata/input'
path_csv   <- file.path(raw_dir, "vab_por_sector_argendata.csv")
path_indec <- file.path(raw_dir, "sh_VBP_VAB_03_26.xls")

# ---------------------------------------------------------------------------
# 1. CSV Argendata (ya está en formato largo y a precios 2004)
# ---------------------------------------------------------------------------
vab_argendata <- read_csv(path_csv, show_col_types = FALSE)

# ---------------------------------------------------------------------------
# 2. Cuadro 3 del INDEC: VAB a precios de 2004, anuales 2004-2025
# ---------------------------------------------------------------------------
# Estructura del cuadro:
#   - Columna 1: nombre de la rama.
#   - Por cada año hay un bloque de 6 columnas: 4 trimestres + Total + separador.
#   - El año 2004 empieza en la columna 2; la columna "Total" del año k
#     (k = 0..21 -> 2004..2025) está en la posición  2 + k*6 + 4  =  6 + k*6.
#   - Los nombres de los sectores están en las filas 9, 16, 17, 20, 45, 49,
#     50, 51, 54, 57, 61, 64, 65, 68, 71, 75 (base 1).

anios <- 2004:2025
cols_total <- 6 + (seq_along(anios) - 1) * 6   # columnas con el total anual

indec_raw <- read_excel(
  path_indec,
  sheet     = "Cuadro 3",
  col_names = FALSE,
  skip      = 0
)

# Mapeo sectores INDEC -> letras Argendata (algunas son sumas)
sectores_map <- tribble(
  ~letra, ~letra_desc,                              ~filas_indec,
  "A",    "Agro",                                   list(9L),
  "B",    "Pesca",                                  list(16L),
  "C",    "Petróleo y minería",                     list(17L),
  "D",    "Industria manufacturera",                list(20L),
  "E",    "Electricidad, gas y agua",               list(45L),
  "F",    "Construcción",                           list(49L),
  "G",    "Comercio",                               list(50L),
  "H",    "Hoteles y restaurantes",                 list(51L),
  "I",    "Transporte y comunicaciones",            list(54L),
  "J",    "Finanzas",                               list(57L),
  "K",    "Act. inmobiliarias y empresariales",     list(61L),
  "L",    "Adm. pública y defensa",                 list(64L),
  "M",    "Enseñanza",                              list(65L), 
  "N",    "Salud",                                  list(68L),
  "O",    "Ss. comunitarios",                       list(71L),
  "P",    "S. doméstico",                           list(75L)
)

# Extraer una fila del cuadro como vector numérico de los 22 totales anuales
extraer_totales <- function(fila) {
  as.numeric(unlist(indec_raw[fila, cols_total]))
}

# Construir el INDEC en formato largo: para cada letra, sumar las filas que correspondan
vab_indec <- sectores_map %>%
  mutate(
    serie = map(filas_indec, function(filas) {
      # suma de filas, manteniendo la dimensión de años
      mat <- vapply(filas, extraer_totales, numeric(length(anios)))
      tibble(anio = anios, vab_indec = rowSums(as.matrix(mat)))
    })
  ) %>%
  select(letra, letra_desc, serie) %>%
  unnest(serie)

vab_indec <- vab_indec %>% 
  mutate(letra = case_when(letra %in% c('G','H') ~'GH',
                           letra %in% c('M','N','O','P') ~ 'Z',
                           TRUE ~letra),
         letra_desc = case_when(letra == 'GH' ~ 'Comercio, hoteles y restaurantes',
                                letra == 'Z' ~ 'Otros servicios',
                                TRUE ~ letra_desc)) %>% 
  group_by(letra,letra_desc,anio) %>% 
  summarize(vab_indec = sum(vab_indec))
# ---------------------------------------------------------------------------
# 3. Empalme hacia adelante: ancla en 2022 del CSV, variaciones del INDEC
# ---------------------------------------------------------------------------
# Para cada sector:
#   vab_empalme[t] = vab_csv[t]                                       si t <= 2022
#   vab_empalme[t] = vab_csv[2022] * prod( indec[s]/indec[s-1] )      si t  > 2022
#                                            s = 2023..t
# Operativamente: encadenar (1 + var) desde 2022 para los años nuevos.

# Base 2022 del CSV
base_2022 <- vab_argendata %>%
  filter(anio == 2022) %>%
  select(letra, vab_2022 = vab)

# Variaciones del INDEC y serie proyectada 2023-2025
vab_proyectado <- vab_indec %>%
  arrange(letra, anio) %>%
  group_by(letra) %>%
  mutate(var = vab_indec / lag(vab_indec)) %>%
  ungroup() %>%
  filter(anio > 2022) %>%
  left_join(base_2022, by = "letra") %>%
  group_by(letra) %>%
  mutate(vab = vab_2022 * cumprod(var)) %>%
  ungroup() %>%
  select(anio, letra_desc, vab, letra)

# ---------------------------------------------------------------------------
# 4. Serie larga final (1900-2025)
# ---------------------------------------------------------------------------
vab_empalmado <- bind_rows(vab_argendata, vab_proyectado) %>%
  arrange(anio, letra)

# Chequeos rápidos
stopifnot(
  # 2022 coincide exactamente con el CSV
  all.equal(
    vab_empalmado %>% filter(anio == 2022) %>% arrange(letra) %>% pull(vab),
    vab_argendata %>% filter(anio == 2022) %>% arrange(letra) %>% pull(vab)
  ),
  # Cobertura completa
  min(vab_empalmado$anio) == 1900,
  max(vab_empalmado$anio) == 2025,
  n_distinct(vab_empalmado$letra) == 12
)

# Total anual del VAB (para mirar la serie agregada)
vab_total <- vab_empalmado %>%
  group_by(anio) %>%
  summarise(vab = sum(vab), .groups = "drop")

# Resultado
vab_empalmado

# Guardar resultado 
write_csv(vab_empalmado,file.path(outstub,'vab_empalmado_1900_2025.csv'))
