# Generar grafico para newsletter 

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
  regular = r'(graficos_argendata\AktivGrotesk-Regular.ttf)',
  italic = r'(graficos_argendata\AktivGrotesk-Medium.ttf)',
  bold    = r'(graficos_argendata\AktivGrotesk-Bold.ttf)'
)

# Activar showtext y fijar resolución
showtext_auto()
showtext_opts(dpi = 300)

# Rutas de archivos 
instub <- 'newsletter_argendata/raw'
outstub <- 'newsletter_argendata/output'

# Cargar datos 
data <- read_csv(file.path(instub,'datos_escuelas.csv'))

# Grafico 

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
    legend.position    = "none",
    plot.title         = element_text(family = "Aktiv", face = "bold", size = 14, margin = margin(b = 4)),
    plot.subtitle      = element_text(family = "Aktiv", color = "grey40", size = 10, margin = margin(b = 12)),
    plot.caption       = element_text(family = "Aktiv", color = "grey50", size = 8, hjust = 1),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_blank(),
    axis.ticks         = element_blank(),
    axis.title.y       = element_text(family = "Aktiv", margin = margin(r = 8), color = "grey30"),
    axis.text.x        = element_text(family = "Aktiv",margin = margin(t = 10),size=11),   # separa años del eje X
    axis.text.y        = element_text(family = "Aktiv",margin = margin(r = 10),size=11)    # separa números del eje Y
  )

grafico

# Exportar grafico 
ggsave(
  filename = file.path("graficos_argendata/evolucion_jardines.png"),
  plot     = grafico,
  device   = "png",
  bg       = "white",
  width    = 10,
  height   = 5.5,
  dpi      = 300
)

