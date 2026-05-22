# Generar grafico de evolucion del VAB de los sectores de servicios

library(tidyverse)
library(readxl)
library(janitor)
library(lubridate)
library(scales)
library(ggrepel)
library(svglite)
library(showtext)
options(OutDec = ",")
# setwd('C:/Users/nlsid/OneDrive/Documentos/Fundar/')

# Cargar fuente 
font_add(
  family  = "Aktiv",
  regular = r'(newsletter_argendata/graficos_argendata\AktivGrotesk-Regular.ttf)',
  italic  = r'(newsletter_argendata/graficos_argendata\AktivGrotesk-Medium.ttf)',
  bold    = r'(newsletter_argendata/graficos_argendata\AktivGrotesk-Bold.ttf)'
)

# Activar showtext y fijar resolución
showtext_auto()
showtext_opts(dpi = 300)

# Rutas de archivos 
instub <- 'newsletter_argendata/input'
outstub <- 'newsletter_argendata/output'

# Cargar datos 
data <- read_csv(file.path(instub, 'vab_empalmado_1900_2025.csv'))

# ---------------------------------------------------------------------------
# Identificar los 5 principales sectores de servicios según valor en 2025
# ---------------------------------------------------------------------------
# Los sectores de servicios corresponden a las letras G en adelante (CIIU)
sectores_servicios <- c("GH", "I", "J", "K", "L", "Z")

top5_servicios <- data %>% 
  filter(anio == 2025, letra %in% sectores_servicios) %>% 
  slice_max(vab, n = 5) %>% 
  pull(letra)

# ---------------------------------------------------------------------------
# Resumir/renombrar los nombres de los sectores (editar a gusto)
# ---------------------------------------------------------------------------
nombres_cortos <- c(
  "Comercio, hoteles y restaurantes"   = "Comercio, hoteles y restaurantes",
  "Act. inmobiliarias y empresariales" = "Act. inmobiliarias y empresariales",
  "Otros servicios"                    = "Otros servicios",
  "Transporte y comunicaciones"        = "Transporte y comunicaciones",
  "Adm. pública y defensa"             = "Adm. pública y defensa",
  "Finanzas"                           = "Finanzas"
)

# ---------------------------------------------------------------------------
# Preparar dataset para el grafico
# ---------------------------------------------------------------------------
df_tabla_largo <- data %>% 
  filter(letra %in% top5_servicios) %>% 
  mutate(descripcion = recode(letra_desc, !!!nombres_cortos)) %>% 
  select(anio, descripcion, vab)

# Etiquetas finales (último año) para geom_text_repel
etiquetas_finales <- df_tabla_largo %>% 
  group_by(descripcion) %>% 
  filter(anio == max(anio)) %>% 
  ungroup() %>% 
  mutate(label = descripcion)

# Grafico 
df_tabla_largo <- df_tabla_largo %>% 
  mutate(anio = lubridate::ymd(paste0(anio,'-01-01')))

grafico <- ggplot(df_tabla_largo, aes(x = anio, y = vab, color = descripcion)) +
  geom_line(linewidth = 0.9) +
  # Etiquetas directas al final de cada línea
  geom_text_repel(
    data = etiquetas_finales,
    aes(label = label),
    family             = "Aktiv",
    nudge_x            = 365 * 2,        # ~2 años a la derecha (escala de fecha)
    hjust              = 0,              # alineadas a la izquierda del punto
    direction          = "y",
    segment.color      = "transparent",
    min.segment.length = 0,
    box.padding        = 0.6,            # más separación vertical entre etiquetas
    size               = 3,
    fontface           = "italic",
    lineheight         = 0.9
  ) +
  scale_color_manual(values = c(
    "Comercio, hoteles y restaurantes"   = "#E07B5C",
    "Act. inmobiliarias y empresariales" = "#2A9D8F",
    "Otros servicios"                    = "#264653",
    "Transporte y comunicaciones"        = "#E9C46A",
    "Adm. pública y defensa"             = "#8D6A9F"
  )) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.05)),
    labels = label_number(big.mark = ".", decimal.mark = ",")
  ) +
  scale_x_date(
    expand      = expansion(mult = c(0, 0.30)),
    breaks      = seq(min(df_tabla_largo$anio), max(df_tabla_largo$anio), length.out = 5),
    date_labels = "%Y"
  )  +
  coord_cartesian(clip = "off") +        # permite dibujar fuera del panel
  xlab('') +
  ylab('') +
  theme_classic(base_size = 12, base_family = "Aktiv") +
  theme(
    text               = element_text(color = "black"),
    legend.position    = "none",
    legend.text        = element_text(family = "Aktiv", size = 10, color = "black"),
    plot.title         = element_text(family = "Aktiv", face = "bold", size = 14, color = "black", margin = margin(b = 4)),
    plot.subtitle      = element_text(family = "Aktiv", size = 10, color = "black", margin = margin(b = 12)),
    plot.caption       = element_text(family = "Aktiv", size = 8,  color = "black", hjust = 1),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_blank(),
    axis.ticks         = element_blank(),
    axis.title.y       = element_text(family = "Aktiv", margin = margin(r = 8), color = "black"),
    axis.text.x        = element_text(family = "Aktiv", margin = margin(t = 10), size = 11),
    axis.text.y        = element_text(family = "Aktiv", margin = margin(r = 10), size = 11),
    plot.margin        = margin(t = 10, r = 80, b = 10, l = 10)  # espacio a la derecha
  )

grafico <- ggplot(df_tabla_largo, aes(x = anio, y = vab, color = descripcion)) +
  geom_line(linewidth = 0.9) +
  # Etiquetas directas al final de cada línea
  geom_text_repel(
    data = etiquetas_finales,
    aes(label = label),
    family             = "Aktiv",
    nudge_x            = 21000,        # 3 años de desplazamiento
    hjust              = 0,              # IMPORTANTE: anclar por la izquierda
    direction          = "y",
    segment.color      = "transparent",
    min.segment.length = 0,
    box.padding        = 0.6,
    size               = 3.7,
    fontface           = "italic",
    lineheight         = 0.9
  ) +
  scale_color_manual(values = c(
    "Comercio, hoteles y restaurantes"   = "#ffc2c0",
    "Act. inmobiliarias y empresariales" = "#9cccd8",
    "Otros servicios"                    = "#6c9ed0",
    "Transporte y comunicaciones"        = "#f7afb3",
    "Adm. pública y defensa"             = "#d15573"
  )) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.05)),
    labels = label_number(big.mark = ".", decimal.mark = ",")
  ) +
  scale_x_date(
    expand      = expansion(mult = c(0, 0.27)),
    breaks      = seq(min(df_tabla_largo$anio), max(df_tabla_largo$anio), length.out = 5),
    date_labels = "%Y"
  )  +
  coord_cartesian(clip = "off") +        # permite dibujar fuera del panel
  xlab('') +
  ylab('') +
  theme_classic(base_size = 12, base_family = "Aktiv") +
  theme(
    text               = element_text(color = "black"),
    legend.position    = "none",
    legend.text        = element_text(family = "Aktiv", size = 10, color = "black"),
    plot.title         = element_text(family = "Aktiv", face = "bold", size = 14, color = "black", margin = margin(b = 4)),
    plot.subtitle      = element_text(family = "Aktiv", size = 10, color = "black", margin = margin(b = 12)),
    plot.caption       = element_text(family = "Aktiv", size = 8,  color = "black", hjust = 1),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_blank(),
    axis.ticks         = element_blank(),
    axis.title.y       = element_text(family = "Aktiv", margin = margin(r = 8), color = "black"),
    axis.text.x        = element_text(family = "Aktiv", margin = margin(t = 10), size = 11),
    axis.text.y        = element_text(family = "Aktiv", margin = margin(r = 10), size = 11),
    #plot.margin        = margin(t = 10, r = 80, b = 10, l = 10)  # espacio a la derecha
  )
grafico

# Exportar grafico 
ggsave(
  filename = file.path(outstub, "grafico2.png"),
  plot     = grafico,
  device   = "png",
  bg       = "white",
  width    = 10,
  height   = 5.5,
  dpi      = 300
)
