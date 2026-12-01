# ==============================================================================
# NEWSLETTER CRECIMIENTO · GRÁFICO 1 (El dato)
# Variación acumulada del PIB per cápita desde 1975, Argentina y países seleccionados
# Fuente: Argendata (Fundar) con base en Banco Mundial y OCDE (USD constantes de 2015)
# ==============================================================================
# Correr con el directorio de trabajo en la carpeta que contiene newsletter_argendata/
# (igual que el resto de los scripts del repo).
# ==============================================================================

library(tidyverse)
library(scales)
library(ggrepel)
library(svglite)
library(showtext)

options(OutDec = ",")

# ------------------------------------------------------------------------------
# Tipografía Aktiv (la del resto de los gráficos del newsletter)
# ------------------------------------------------------------------------------
dir_fuentes <- file.path("newsletter_argendata", "graficos_argendata")
font_add(
  family  = "Aktiv",
  regular = file.path(dir_fuentes, "AktivGrotesk-Regular.ttf"),
  italic  = file.path(dir_fuentes, "AktivGrotesk-Medium.ttf"),
  bold    = file.path(dir_fuentes, "AktivGrotesk-Bold.ttf")
)
showtext_auto()
showtext_opts(dpi = 300)

# ------------------------------------------------------------------------------
# Paleta Fundar / Argendata
# ------------------------------------------------------------------------------
fundar_colors <- c(
  rosa_palido  = "#ffc2c0", rosa_medio = "#f7afb3", coral        = "#d15573",
  celeste      = "#9cccd8", azul       = "#6c9ed0", azul_oscuro  = "#3d6b9e",
  borgoña      = "#8a3a52", lila       = "#b89bc7", violeta      = "#9275a8",
  gris_azulado = "#8a9aab", verde_agua = "#7ab8ae", durazno      = "#f5b88c",
  mostaza      = "#e8c468"
)
fundar_pal <- function(...) {
  cols <- c(...)
  if (length(cols) == 0) return(fundar_colors)
  if (is.numeric(cols)) return(unname(fundar_colors[cols]))
  unname(fundar_colors[cols])
}

# ------------------------------------------------------------------------------
# Helpers de formato (decimal coma, miles punto)
# ------------------------------------------------------------------------------
fmt_num <- label_number(big.mark = ".", decimal.mark = ",", accuracy = 0.1)
fmt_pct <- label_percent(big.mark = ".", decimal.mark = ",", accuracy = 0.1)
fmt_pct0 <- label_percent(big.mark = ".", decimal.mark = ",", accuracy = 1)

# ------------------------------------------------------------------------------
# Theme Argendata
# ------------------------------------------------------------------------------
theme_argendata <- function(base_size = 12, base_family = "Aktiv") {
  theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 2, margin = margin(b = 4)),
      plot.subtitle    = element_text(color = "grey40", size = base_size - 2, margin = margin(b = 12)),
      plot.caption     = element_text(color = "grey50", size = base_size - 4, hjust = 1),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.background  = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA),
      panel.grid.minor = element_blank(),
      legend.position  = "bottom"
    )
}

# ==============================================================================
# PATHS  (NO usar dir.create: las carpetas ya existen en el repo)
# ==============================================================================
instub       <- file.path("newsletter_argendata", "raw", "crecimiento")
outstub_tab  <- file.path("newsletter_argendata", "output", "crecimiento", "tablas")
outstub_plot <- file.path("newsletter_argendata", "output", "crecimiento", "graficos")

# ==============================================================================
# METADATA
# ==============================================================================
meta <- list(
  tema         = "Crecimiento: PIB per cápita desde 1975, Argentina y países seleccionados",
  fuente       = "Argendata (Fundar) con base en cuentas nacionales del Banco Mundial y la OCDE",
  fuente_url   = "https://argendata.fund.ar/topico/crecimiento/",
  archivos_raw = c("crecimiento/pib_pc_cambio_1975.csv"),
  script       = "g1_pib_pc_cambio_1975_paises.R",
  sheets_label = "Gráficos crecimiento",
  sheets_url   = "<completar link al sheet>"
)

slug <- "g1_pib_pc_cambio_1975_paises"

# Países a mostrar (editar acá). Argentina siempre va resaltada.
paises_sel <- c("Argentina", "Singapur", "Uruguay", "Estados Unidos",
                "Alemania", "Brasil", "Mundo")

# ==============================================================================
# LECTURA Y TRANSFORMACIÓN
# ==============================================================================
datos <- read_csv(file.path(instub, "pib_pc_cambio_1975.csv"), show_col_types = FALSE)

tabla_final <- datos |>
  filter(geonombreFundar %in% paises_sel) |>
  select(geocodigoFundar, pais = geonombreFundar, anio, pib_pc, cambio_relativo) |>
  arrange(pais, anio)

anio_ult <- tabla_final |> filter(pais == "Argentina") |> pull(anio) |> max()
var_arg  <- tabla_final |> filter(pais == "Argentina", anio == anio_ult) |> pull(cambio_relativo)

etiquetas_fin <- tabla_final |>
  group_by(pais) |>
  filter(anio == max(anio)) |>
  ungroup() |>
  mutate(label = paste0(pais, " ", fmt_pct0(cambio_relativo)))

colores <- c(
  "Argentina"      = fundar_pal("coral"),
  "Mundo"          = fundar_pal("azul_oscuro"),
  "Singapur"       = "grey70",
  "Uruguay"        = fundar_pal("celeste"),
  "Estados Unidos" = fundar_pal("azul"),
  "Alemania"       = fundar_pal("gris_azulado"),
  "Brasil"         = fundar_pal("verde_agua")
)

# ==============================================================================
# GRÁFICO
# ==============================================================================
grafico <- ggplot(tabla_final, aes(x = anio, y = cambio_relativo, color = pais)) +
  geom_hline(yintercept = 0, color = "grey60", linewidth = 0.3) +
  geom_line(data = filter(tabla_final, pais != "Argentina"), linewidth = 0.8) +
  geom_line(data = filter(tabla_final, pais == "Argentina"), linewidth = 1.4) +
  geom_text_repel(
    data = etiquetas_fin, aes(label = label),
    family = "Aktiv", nudge_x = 1.5, hjust = 0, direction = "y",
    segment.color = NA, size = 3.3, fontface = "bold", min.segment.length = Inf
  ) +
  scale_x_continuous(breaks = seq(1975, anio_ult, by = 10),
                     expand = expansion(mult = c(0.01, 0.24))) +
  scale_y_continuous(labels = fmt_pct0) +
  scale_color_manual(values = colores) +
  coord_cartesian(clip = "off") +
  labs(
    title    = paste0("Desde 1975, el PIB per cápita argentino creció ",
                      fmt_pct0(var_arg), ", menos que el de sus pares"),
    subtitle = paste0("Variación acumulada del PIB per cápita respecto de 1975 (en %), 1975-",
                      anio_ult, ". USD constantes de 2015"),
    x = NULL, y = NULL,
    caption  = paste0("Fuente: ", meta$fuente)
  ) +
  theme_argendata() +
  theme(legend.position = "none", panel.grid.major.x = element_blank())

grafico

# ==============================================================================
# EXPORTAR
# ==============================================================================
write_csv(tabla_final, file.path(outstub_tab, paste0(slug, ".csv")))

ggsave(file.path(outstub_plot, paste0(slug, ".png")), grafico,
       device = "png", bg = "white", width = 10, height = 6, dpi = 300)
ggsave(file.path(outstub_plot, paste0(slug, ".svg")), grafico,
       device = svglite, bg = "white", width = 10, height = 6)

# ==============================================================================
# FILA PARA EL README
# ==============================================================================
cat(sprintf(
  "| %s | %s | [Link](%s) | %s | %s | `%s` | [%s](%s) |\n",
  meta$tema, meta$fuente, meta$fuente_url, format(Sys.Date()),
  paste(sprintf("`%s`", meta$archivos_raw), collapse = ", "),
  meta$script, meta$sheets_label, meta$sheets_url
))
