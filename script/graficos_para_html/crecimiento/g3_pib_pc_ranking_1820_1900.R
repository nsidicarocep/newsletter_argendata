# ==============================================================================
# NEWSLETTER CRECIMIENTO · GRÁFICO 3 (¿Cómo creció Argentina en el siglo XIX?)
# Ranking de crecimiento acumulado del PIB per cápita, 1820-1900
# Fuente: Argendata (Fundar) con base en Maddison Project Database 2023
# ==============================================================================
# Formato newsletter: el PNG sale SIN título, subtítulo ni fuente. Esos textos van
# en graficos_argendata/crecimiento_g3.html, que arma el recuadro final con el logo.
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

slug <- "g3_pib_pc_ranking_1820_1900"

fmt_pct0 <- label_percent(big.mark = ".", decimal.mark = ",", accuracy = 1)

anio_base <- 1820
anio_fin  <- 1900
top_n     <- 15   # cantidad de países a mostrar (Argentina y Mundo se agregan siempre)

# ==============================================================================
# DATOS
# ==============================================================================
datos <- read_csv(file.path(instub, "pib_per_capita_historico_cambio_1820.csv"),
                  show_col_types = FALSE)

# Los agregados regionales de Maddison terminan en "_MPD"; el mundo es WLD.
ranking <- datos |>
  filter(anio == anio_fin, !str_detect(geocodigoFundar, "_MPD$"), geocodigoFundar != "WLD") |>
  transmute(geocodigoFundar, pais = geonombreFundar, pib_pc_fin = pib_per_capita,
            variacion = cambio_relativo,
            tasa_anual = (1 + cambio_relativo)^(1 / (anio_fin - anio_base)) - 1) |>
  arrange(desc(variacion)) |>
  mutate(puesto = row_number(), n_paises = n())

mundo <- datos |>
  filter(anio == anio_fin, geocodigoFundar == "WLD") |>
  transmute(geocodigoFundar, pais = geonombreFundar, pib_pc_fin = pib_per_capita,
            variacion = cambio_relativo,
            tasa_anual = (1 + cambio_relativo)^(1 / (anio_fin - anio_base)) - 1,
            puesto = NA_integer_, n_paises = NA_integer_)

tabla_final <- bind_rows(ranking, mundo)

df <- tabla_final |>
  filter(puesto <= top_n | pais %in% c("Argentina", "Mundo")) |>
  mutate(
    destacado = case_when(pais == "Argentina" ~ "arg", pais == "Mundo" ~ "mundo", TRUE ~ "resto"),
    pais = fct_reorder(pais, variacion)
  )

# ==============================================================================
# GRÁFICO
# ==============================================================================
grafico <- ggplot(df, aes(x = variacion, y = pais, fill = destacado)) +
  geom_col(width = 0.75) +
  geom_text(
    aes(label = fmt_pct0(variacion)),
    family = "Aktiv",
    hjust  = -0.15,
    size   = 3.7,
    color  = "black"
  ) +
  scale_fill_manual(values = c(arg   = fundar_pal("coral"),
                               mundo = fundar_pal("gris_azulado"),
                               resto = "#71b6c6")) +
  scale_x_continuous(
    labels = fmt_pct0,
    expand = expansion(mult = c(0, 0.1))
  ) +
  xlab("") +
  ylab("") +
  theme_classic(base_size = 12, base_family = "Aktiv") +
  theme(
    text               = element_text(color = "black"),
    legend.position    = "none",
    panel.grid         = element_blank(),
    axis.ticks         = element_blank(),
    axis.line.y        = element_blank(),
    plot.margin        = margin(t = 10, r = 15, b = 5, l = 5, unit = "pt"),
    axis.text.x        = element_text(family = "Aktiv", margin = margin(t = 10), size = 11, color = "black"),
    axis.text.y        = element_text(family = "Aktiv", margin = margin(r = 10), size = 11, color = "black")
  )

grafico

# ==============================================================================
# EXPORTAR
# ==============================================================================
write_csv(tabla_final, file.path(outstub_tab, paste0(slug, ".csv")))

ggsave(file.path(outstub_plot, paste0(slug, ".png")), grafico,
       device = "png", bg = "white", width = 10, height = 6.5, dpi = 300)
ggsave(file.path(outstub_plot, paste0(slug, ".svg")), grafico,
       device = svglite, bg = "white", width = 10, height = 6.5)

# Copia para el HTML de graficos_argendata
ggsave(file.path(outstub_html, "crecimiento_g3.png"), grafico,
       device = "png", bg = "white", width = 10, height = 6.5, dpi = 300)
