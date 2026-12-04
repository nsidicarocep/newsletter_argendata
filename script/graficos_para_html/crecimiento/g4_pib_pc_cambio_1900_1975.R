# ==============================================================================
# NEWSLETTER CRECIMIENTO · GRÁFICO 4 (¿Cuándo empezó Argentina a quedarse atrás?)
# Variación acumulada del PIB per cápita 1900-1975, Argentina y países seleccionados
# Fuente: Argendata (Fundar) con base en Maddison Project Database 2023
# ==============================================================================
# Formato newsletter: el PNG sale SIN título, subtítulo ni fuente. Esos textos van
# en graficos_argendata/crecimiento_g4.html, que arma el recuadro final con el logo.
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

slug <- "g4_pib_pc_cambio_1900_1975"

fmt_pct0 <- label_percent(big.mark = ".", decimal.mark = ",", accuracy = 1)

anio_fin   <- 1975
paises_sel <- c("Argentina", "Francia", "Alemania", "Europa Occidental", "Australia",
                "Estados Unidos", "Reino Unido", "Mundo")

# ==============================================================================
# DATOS
# ==============================================================================
datos <- read_csv(file.path(instub, "pib_per_capita_historico_cambio_1900.csv"),
                  show_col_types = FALSE)

tabla_final <- datos |>
  filter(geonombreFundar %in% paises_sel, anio <= anio_fin) |>
  select(geocodigoFundar, pais = geonombreFundar, anio, pib_per_capita, cambio_relativo) |>
  arrange(pais, anio)

# Las series del Mundo y de Europa Occidental son decenales: su último dato
# puede ser anterior a 1975 (se aclara en la etiqueta y en la nota del HTML).
etiquetas_finales <- tabla_final |>
  group_by(pais) |>
  filter(anio == max(anio)) |>
  ungroup() |>
  mutate(label = paste0(pais, " ", fmt_pct0(cambio_relativo),
                        ifelse(anio < anio_fin, paste0(" (", anio, ")"), "")))

colores <- c(
  "Argentina"         = fundar_pal("coral"),
  "Francia"           = fundar_pal("mostaza"),
  "Alemania"          = fundar_pal("rosa_medio"),
  "Europa Occidental" = "grey65",
  "Australia"         = fundar_pal("azul"),
  "Estados Unidos"    = fundar_pal("gris_azulado"),
  "Reino Unido"       = fundar_pal("borgoña"),
  "Mundo"             = fundar_pal("verde_agua")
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
    aes(x = anio_fin, label = label),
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
    breaks = seq(1900, anio_fin, by = 15),
    expand = expansion(mult = c(0, 0.33))
  ) +
  scale_y_continuous(
    labels = fmt_pct0,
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
ggsave(file.path(outstub_html, "crecimiento_g4.png"), grafico,
       device = "png", bg = "white", width = 10, height = 5.5, dpi = 300)
