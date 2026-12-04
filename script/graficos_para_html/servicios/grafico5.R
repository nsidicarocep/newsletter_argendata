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
source('newsletter_argendata/utils/paleta_fundar.R')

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
data <- read_csv(file.path(instub, 'exportacion_sbc.csv'))

# Etiquetas finales (último año) para geom_text_repel
# Grafico 
df_tabla_largo <- data %>% 
  mutate(fecha = lubridate::ymd(paste0(anio,'-01-01')))
df_tabla_largo <- df_tabla_largo %>% 
  mutate(descripcion = if_else(descripcion == 'SSI', 'Software',descripcion),
         descripcion = if_else(str_detect(descripcion,'Ss. arquitectura, ingeniería'),'Ss. arquitectura y ingeniería',descripcion)) %>% 
  filter(descripcion != 'Propiedad intelectual')
etiquetas_finales <- df_tabla_largo %>% 
  group_by(descripcion) %>% 
  filter(fecha == max(fecha)) %>% 
  ungroup() %>% 
  mutate(label = descripcion)

grafico <- ggplot(df_tabla_largo, 
                  aes(x = fecha, y = exportaciones, color = descripcion)) +
  geom_line(linewidth = 0.9) +
  # Etiquetas directas al final de cada línea
  geom_text_repel(
    data = etiquetas_finales,
    aes(label = label),
    family             = "Aktiv",
    nudge_x            = 300,        # 3 años de desplazamiento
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
    "Software"  = fundar_pal("verde_agua"),
    "I+D"       = fundar_pal("celeste"),
    "Ss. arquitectura y ingeniería"  = fundar_pal("coral"),
    "Servicios profesionales" = fundar_pal('violeta'),
    'Ss. audiovisuales' = fundar_pal('gris_azulado')
  )) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.05)),
    labels = label_number(big.mark = ".", decimal.mark = ","),
    limits = c(0,3500)
  ) +
  scale_x_date(
    expand      = expansion(mult = c(0, 0.35)),
    breaks      = seq(min(df_tabla_largo$fecha), max(df_tabla_largo$fecha), length.out = 5),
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
    plot.margin = margin(t = 5, r = 15, b = 5, l = -18.5, unit = "pt"),
    axis.title.y       = element_text(family = "Aktiv", margin = margin(r = 8), color = "black"),
    axis.text.x        = element_text(family = "Aktiv", margin = margin(t = 10), size = 11),
    axis.text.y        = element_text(family = "Aktiv", margin = margin(r = 10), size = 11),
    #plot.margin        = margin(t = 10, r = 80, b = 10, l = 10)  # espacio a la derecha
  )
grafico

# Exportar grafico 
ggsave(
  filename = file.path(outstub, "grafico5.png"),
  plot     = grafico,
  device   = "png",
  bg       = "white",
  width    = 10,
  height   = 5.5,
  dpi      = 300
)

ggsave(
  filename = file.path(outstub, "grafico5.svg"),
  plot     = grafico,
  device   = "svg",
  bg       = "white",
  width    = 10,
  height   = 5.5,
  dpi      = 300
)

write_csv(df_tabla_largo,file.path(outstub,'g5.csv'))