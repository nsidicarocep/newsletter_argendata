# ==============================================================================
# NEWSLETTER CRECIMIENTO · GRÁFICO 2 (¿Por qué Argentina creció menos que otras regiones?)
# PIB per cápita de Argentina desde 1975 y variación acumulada por etapa
# Fuente: Argendata (Fundar) con base en Banco Mundial y OCDE (USD constantes de 2015)
# ==============================================================================
# Formato newsletter: el PNG sale SIN título, subtítulo ni fuente. Esos textos van
# en graficos_argendata/crecimiento_g2.html, que arma el recuadro final con el logo.
# Correr con el directorio de trabajo en la carpeta que contiene newsletter_argendata/
# ==============================================================================

library(tidyverse)
library(scales)
library(svglite)
library(showtext)

options(OutDec = ",")
source("newsletter_argendata/utils/paleta_fundar.R")

# Cargar fuente
font_add(
  family  = "Aktiv",
  regular = r'(newsletter_argendata/graficos_argendata\AktivGrotesk-Regular.ttf)',
  italic  = r'(newsletter_argendata/graficos_argendata\AktivGrotesk-Medium.ttf)',
  bold    = r'(newsletter_argendata/graficos_argendata\AktivGrotesk-Bold.ttf)'
)
showtext_auto()
showtext_opts(dpi = 300)

# Rutas de archivos
instub       <- file.path("newsletter_argendata", "raw", "crecimiento")
outstub_tab  <- file.path("newsletter_argendata", "output", "crecimiento", "tablas")
outstub_plot <- file.path("newsletter_argendata", "output", "crecimiento", "graficos")
outstub_html <- file.path("newsletter_argendata", "graficos_argendata")

slug <- "g2_pib_pc_argentina_fases"

fmt_pct <- label_percent(big.mark = ".", decimal.mark = ",", accuracy = 0.1)

# ==============================================================================
# DATOS
# ==============================================================================
datos <- read_csv(file.path(instub, "pib_pc_cambio_1975.csv"), show_col_types = FALSE)

tabla_final <- datos |>
  filter(geonombreFundar == "Argentina") |>
  select(anio, pib_pc) |>
  arrange(anio) |>
  mutate(var_anual = pib_pc / lag(pib_pc) - 1)

anio_ult <- max(tabla_final$anio)

# Fases (editar acá si se quiere otro recorte). Cada fase va de un año base a un año final.
fases <- tribble(
  ~fase,                ~desde, ~hasta,   ~tipo,
  "Década perdida",       1975,   1990,   "caida",
  "Convertibilidad",      1990,   1998,   "expansion",
  "Crisis",               1998,   2002,   "caida",
  "Posconvertibilidad",   2002,   2011,   "expansion",
  "Estancamiento",        2011,   anio_ult, "caida"
) |>
  rowwise() |>
  mutate(
    pc_desde  = tabla_final$pib_pc[tabla_final$anio == desde],
    pc_hasta  = tabla_final$pib_pc[tabla_final$anio == hasta],
    variacion = pc_hasta / pc_desde - 1
  ) |>
  ungroup() |>
  mutate(
    label = paste0(desde, "-", hasta, "\n",
                   ifelse(variacion > 0, "+", ""), fmt_pct(variacion)),
    y_lab = max(tabla_final$pib_pc) * 1.07
  )

# ==============================================================================
# GRÁFICO
# ==============================================================================
grafico <- ggplot(tabla_final, aes(x = anio, y = pib_pc)) +
  geom_rect(
    data = fases, inherit.aes = FALSE,
    aes(xmin = desde, xmax = hasta, ymin = 0, ymax = Inf, fill = tipo),
    alpha = 0.35
  ) +
  geom_line(color = fundar_pal("azul_oscuro"), linewidth = 1.2) +
  geom_text(
    data = fases, inherit.aes = FALSE,
    aes(x = (desde + hasta) / 2, y = y_lab, label = label, color = tipo),
    family = "Aktiv", size = 3.5, lineheight = 0.95, fontface = "italic"
  ) +
  scale_fill_manual(values = c(expansion = fundar_pal("celeste"),
                               caida     = fundar_pal("rosa_palido"))) +
  scale_color_manual(values = c(expansion = fundar_pal("azul_oscuro"),
                                caida     = fundar_pal("coral"))) +
  scale_x_continuous(
    breaks = unique(c(fases$desde, fases$hasta)),
    expand = expansion(mult = c(0, 0.02))
  ) +
  scale_y_continuous(
    labels = label_number(big.mark = ".", decimal.mark = ","),
    limits = c(0, max(tabla_final$pib_pc) * 1.14),
    expand = expansion(mult = c(0, 0))
  ) +
  coord_cartesian(clip = "off") +
  xlab("") +
  ylab("") +
  theme_classic(base_size = 12, base_family = "Aktiv") +
  theme(
    text               = element_text(color = "black"),
    legend.position    = "none",
    panel.grid         = element_blank(),
    axis.ticks         = element_blank(),
    plot.margin        = margin(t = 10, r = 15, b = 5, l = 5, unit = "pt"),
    axis.text.x        = element_text(family = "Aktiv", margin = margin(t = 10), size = 11),
    axis.text.y        = element_text(family = "Aktiv", margin = margin(r = 10), size = 11)
  )

grafico

# ==============================================================================
# EXPORTAR
# ==============================================================================
write_csv(tabla_final, file.path(outstub_tab, paste0(slug, ".csv")))
write_csv(fases |> select(fase, desde, hasta, pc_desde, pc_hasta, variacion),
          file.path(outstub_tab, paste0(slug, "_fases.csv")))

ggsave(file.path(outstub_plot, paste0(slug, ".png")), grafico,
       device = "png", bg = "white", width = 10, height = 5.5, dpi = 300)
ggsave(file.path(outstub_plot, paste0(slug, ".svg")), grafico,
       device = svglite, bg = "white", width = 10, height = 5.5)

# Copia para el HTML de graficos_argendata
ggsave(file.path(outstub_html, "crecimiento_g2.png"), grafico,
       device = "png", bg = "white", width = 10, height = 5.5, dpi = 300)
