# ==============================================================================
# NEWSLETTER CRECIMIENTO · GRÁFICO 3 (¿Cómo creció Argentina en el siglo XIX?)
# Ranking de crecimiento acumulado del PIB per cápita, 1820-1900
# Fuente: Argendata (Fundar) con base en Maddison Project Database 2023
# ==============================================================================
# Correr con el directorio de trabajo en la carpeta que contiene newsletter_argendata/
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
  tema         = "Crecimiento: ranking de crecimiento per cápita 1820-1900",
  fuente       = "Argendata (Fundar) con base en Maddison Project Database 2023, University of Groningen",
  fuente_url   = "https://argendata.fund.ar/topico/crecimiento/",
  archivos_raw = c("crecimiento/pib_per_capita_historico_cambio_1820.csv"),
  script       = "g3_pib_pc_ranking_1820_1900.R",
  sheets_label = "Gráficos crecimiento",
  sheets_url   = "<completar link al sheet>"
)

slug <- "g3_pib_pc_ranking_1820_1900"

anio_base <- 1820
anio_fin  <- 1900
top_n     <- 15   # cantidad de países a mostrar (Argentina y Mundo se agregan siempre)

# ==============================================================================
# LECTURA Y TRANSFORMACIÓN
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

puesto_arg <- ranking |> filter(pais == "Argentina") |> pull(puesto)
n_paises   <- nrow(ranking)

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
  geom_col(width = 0.7) +
  geom_text(aes(label = fmt_pct0(variacion)), hjust = -0.15, size = 3.2,
            family = "Aktiv", color = "grey20") +
  scale_fill_manual(values = c(arg = fundar_pal("coral"), mundo = fundar_pal("gris_azulado"),
                               resto = fundar_pal("celeste"))) +
  scale_x_continuous(labels = fmt_pct0, expand = expansion(mult = c(0, 0.12))) +
  labs(
    title    = paste0("Entre ", anio_base, " y ", anio_fin, ", Argentina fue el país n.º ",
                      puesto_arg, " en crecimiento per cápita"),
    subtitle = paste0("Variación acumulada del PIB per cápita, ", anio_base, "-", anio_fin,
                      " (en %). Los ", top_n, " países de mayor crecimiento entre ", n_paises,
                      " con datos, y el mundo"),
    x = NULL, y = NULL,
    caption  = paste0("Fuente: ", meta$fuente, ". PIB en dólares a PPA de 2011")
  ) +
  theme_argendata() +
  theme(legend.position = "none", panel.grid.major.y = element_blank())

grafico

# ==============================================================================
# EXPORTAR
# ==============================================================================
write_csv(tabla_final, file.path(outstub_tab, paste0(slug, ".csv")))

ggsave(file.path(outstub_plot, paste0(slug, ".png")), grafico,
       device = "png", bg = "white", width = 9, height = 6.5, dpi = 300)
ggsave(file.path(outstub_plot, paste0(slug, ".svg")), grafico,
       device = svglite, bg = "white", width = 9, height = 6.5)

# ==============================================================================
# FILA PARA EL README
# ==============================================================================
cat(sprintf(
  "| %s | %s | [Link](%s) | %s | %s | `%s` | [%s](%s) |\n",
  meta$tema, meta$fuente, meta$fuente_url, format(Sys.Date()),
  paste(sprintf("`%s`", meta$archivos_raw), collapse = ", "),
  meta$script, meta$sheets_label, meta$sheets_url
))
