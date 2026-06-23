# Generar grafico de evolucion del peso de servicios en el VAB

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

# Agrupar servicios y bienes 
data <- data %>% 
  mutate(tipo = if_else(letra %in% c('A','B','C','D','E','F'),'Bienes','Servicios')) %>% 
  group_by(anio,tipo) %>% 
  summarize(vab = sum(vab)) %>% 
  ungroup() %>% 
  group_by(anio) %>% 
  mutate(prop_vab = vab/sum(vab))

# Grafico 
data <- data %>% 
  mutate(anio = lubridate::ymd(paste0(anio,'-01-01')))

# Etiquetas finales (último año) para geom_text_repel
etiquetas_finales <- data %>% 
  group_by(tipo) %>% 
  filter(anio == max(anio)) %>% 
  ungroup() %>% 
  mutate(label = tipo)

grafico <- ggplot(data, aes(x = anio, y = prop_vab, fill = tipo)) +
  geom_area() + #linewidth = 0.9
  # Etiquetas directas al final de cada línea
  # geom_text_repel(
  #   data = etiquetas_finales,
  #   aes(label = label),
  #   family             = "Aktiv",
  #   nudge_x            = 1000,        # 3 años de desplazamiento
  #   hjust              = 0,              # IMPORTANTE: anclar por la izquierda
  #   direction          = "y",
  #   segment.color      = "transparent",
  #   min.segment.length = 0,
  #   box.padding        = 0.6,
  #   size               = 3.7,
  #   fontface           = "italic",
  #   lineheight         = 0.9
  # ) +
  scale_fill_manual(
    values = c(
      "Bienes" = "#9cccd8",
      #"Otros servicios"                    = "#6c9ed0",
      "Servicios"             = "#d15573"
    ),
    labels = c(
      "Bienes"    = "<span style='color:#9cccd8'>**Bienes**</span>",
      "Servicios" = "<span style='color:#d15573'>**Servicios**</span>"
    )
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.05)),
    labels = scales::percent_format()
    #labels = label_number(big.mark = ".", decimal.mark = ",")
  ) +
  scale_x_date(
    expand      = expansion(mult = c(0, 0.05)),
    breaks      = seq(min(data$anio), max(data$anio), length.out = 5),
    date_labels = "%Y"
  )  +
  # Lineas de eje dibujadas a mano, acotadas al rango real de los datos
  annotate("segment",
           x = min(data$anio), xend = max(data$anio),
           y = 0, yend = 0,
           color = "black", linewidth = 0.5) +          # eje X
  annotate("segment",
           x = min(data$anio), xend = min(data$anio),
           y = 0, yend = 1,
           color = "black", linewidth = 0.5) +          # eje Y
  coord_cartesian(clip = "off") +        # permite dibujar fuera del panel
  xlab('') +
  ylab('') +
  theme_classic(base_size = 12, base_family = "Aktiv") +
  theme(
    text               = element_text(color = "black"),
    legend.position    = "right",
    legend.title = element_blank(),
    legend.text        = element_markdown(family = "Aktiv", size = 11),
    plot.title         = element_text(family = "Aktiv", face = "bold", size = 14, color = "black", margin = margin(b = 4)),
    plot.subtitle      = element_text(family = "Aktiv", size = 10, color = "black", margin = margin(b = 12)),
    plot.caption       = element_text(family = "Aktiv", size = 8,  color = "black", hjust = 1),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_blank(),
    axis.ticks         = element_blank(),
    axis.line          = element_blank(),   # se reemplazan por los annotate
    legend.box.spacing = unit(0, "pt"),
    plot.margin = margin(t = 5, r = 15, b = 5, l = -18.5, unit = "pt"),
    legend.margin      = margin(t = 0, b = 0),
    axis.title.y       = element_text(family = "Aktiv", margin = margin(r = 8), color = "black"),
    axis.text.x        = element_text(family = "Aktiv", margin = margin(t = 10), size = 11),
    axis.text.y        = element_text(family = "Aktiv", margin = margin(r = 10), size = 11),
    #plot.margin        = margin(t = 10, r = 80, b = 10, l = 10)  # espacio a la derecha
  )
grafico

# Exportar grafico 
ggsave(
  filename = file.path(outstub, "grafico1.png"),
  plot     = grafico,
  device   = "png",
  bg       = "white",
  width    = 10,
  height   = 5.5,
  dpi      = 300
)

# Exportar grafico 
ggsave(
  filename = file.path('redes_argendata/output/graficos', "peso_servicios_historico.svg"),
  plot     = grafico,
  bg       = "white",
  width    = 10,
  height   = 5.5,
  dpi      = 300
)
