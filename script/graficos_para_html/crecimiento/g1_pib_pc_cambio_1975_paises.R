# ==============================================================================
# NEWSLETTER CRECIMIENTO · GRÁFICO 1 (¿Cuánto se alejó Argentina del resto del mundo desde 1975?)
# Variación acumulada del PIB per cápita desde 1975, Argentina y países seleccionados
# Fuente: Argendata (Fundar) con base en Banco Mundial y OCDE (USD constantes de 2015)
# ==============================================================================
# Formato newsletter: el PNG sale SIN título, subtítulo ni fuente. Esos textos van
# en graficos_argendata/crecimiento_g1.html, que arma el recuadro final con el logo.
# Correr con el directorio de trabajo en la carpeta que contiene newsletter_argendata/
# ==============================================================================

library(tidyverse)
library(scales)
library(ggrepel)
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

slug <- "g1_pib_pc_cambio_1975_paises"

fmt_pct0 <- label_percent(big.mark = ".", decimal.mark = ",", accuracy = 1)

# Países a mostrar (editar acá). Argentina siempre va resaltada.
paises_sel <- c("Argentina", "Singapur", "Uruguay", "Estados Unidos",
                "Alemania", "Brasil", "Mundo")

# ==============================================================================
# DATOS
# ==============================================================================
datos <- read_csv(file.path(instub, "pib_pc_cambio_1975.csv"), show_col_types = FALSE)

tabla_final <- datos |>
  filter(geonombreFundar %in% paises_sel) |>
  select(geocodigoFundar, pais = geonombreFundar, anio, pib_pc, cambio_relativo) |>
  arrange(pais, anio)

anio_ult <- tabla_final |> filter(pais == "Argentina") |> pull(anio) |> max()

etiquetas_finales <- tabla_final |>
  group_by(pais) |>
  filter(anio == max(anio)) |>
  ungroup() |>
  mutate(label = paste0(pais, " ", fmt_pct0(cambio_relativo)))

colores <- c(
  "Argentina"      = fundar_pal("coral"),
  "Mundo"          = fundar_pal("azul_oscuro"),
  "Singapur"       = "grey65",
  "Uruguay"        = fundar_pal("celeste"),
  "Estados Unidos" = fundar_pal("azul"),
  "Alemania"       = fundar_pal("gris_azulado"),
  "Brasil"         = fundar_pal("verde_agua")
)

# ==============================================================================
# GRÁFICO
# ==============================================================================
grafico <- ggplot(tabla_final, aes(x = anio, y = cambio_relativo, color = pais)) +
  geom_hline(yintercept = 0, color = "grey70", linewidth = 0.3) +
  geom_line(data = filter(tabla_final, pais != "Argentina"), linewidth = 0.9) +
  geom_line(data = filter(tabla_final, pais == "Argentina"), linewidth = 1.5) +
  geom_text_repel(
    data               = etiquetas_finales,
    aes(label = label),
    family             = "Aktiv",
    nudge_x            = 1.5,
    hjust              = 0,
    direction          = "y",
    segment.color      = "transparent",
    min.segment.length = 0,
    box.padding        = 0.3,
    size               = 3.7,
    fontface           = "italic",
    lineheight         = 0.9
  ) +
  scale_color_manual(values = colores) +
  scale_x_continuous(
    breaks = seq(1975, anio_ult, by = 10),
    expand = expansion(mult = c(0, 0.25))
  ) +
  scale_y_continuous(
    labels = fmt_pct0,
    breaks = seq(0, 6, by = 1),
    expand = expansion(mult = c(0.02, 0.05))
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

ggsave(file.path(outstub_plot, paste0(slug, ".png")), grafico,
       device = "png", bg = "white", width = 10, height = 5.5, dpi = 300)
ggsave(file.path(outstub_plot, paste0(slug, ".svg")), grafico,
       device = svglite, bg = "white", width = 10, height = 5.5)

# Copia para el HTML de graficos_argendata
ggsave(file.path(outstub_html, "crecimiento_g1.png"), grafico,
       device = "png", bg = "white", width = 10, height = 5.5, dpi = 300)
