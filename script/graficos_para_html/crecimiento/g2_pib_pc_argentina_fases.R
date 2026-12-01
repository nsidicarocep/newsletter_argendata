# ==============================================================================
# NEWSLETTER CRECIMIENTO · GRÁFICO 2 (¿Por qué Argentina se quedó atrás desde 1975?)
# PIB per cápita de Argentina, 1975-último año: dos expansiones que no se sostuvieron
# Fuente: Argendata (Fundar) con base en Banco Mundial y OCDE (USD constantes de 2015)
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
  tema         = "Crecimiento: PIB per cápita de Argentina desde 1975 (fases)",
  fuente       = "Argendata (Fundar) con base en cuentas nacionales del Banco Mundial y la OCDE",
  fuente_url   = "https://argendata.fund.ar/topico/crecimiento/",
  archivos_raw = c("crecimiento/pib_pc_cambio_1975.csv"),
  script       = "g2_pib_pc_argentina_fases.R",
  sheets_label = "Gráficos crecimiento",
  sheets_url   = "<completar link al sheet>"
)

slug <- "g2_pib_pc_argentina_fases"

# ==============================================================================
# LECTURA Y TRANSFORMACIÓN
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
  ~fase,            ~desde, ~hasta,   ~tipo,
  "Década perdida",   1975,   1990,  "caida",
  "Convertibilidad",  1990,   1998,  "expansion",
  "Crisis",           1998,   2002,  "caida",
  "Posconvertibilidad", 2002, 2011,  "expansion",
  "Estancamiento",    2011, anio_ult, "caida"
) |>
  rowwise() |>
  mutate(
    pc_desde = tabla_final$pib_pc[tabla_final$anio == desde],
    pc_hasta = tabla_final$pib_pc[tabla_final$anio == hasta],
    variacion = pc_hasta / pc_desde - 1
  ) |>
  ungroup() |>
  mutate(
    label = paste0(desde, "-", hasta, "\n",
                   ifelse(variacion > 0, "+", ""), fmt_pct(variacion)),
    y_lab = max(tabla_final$pib_pc) * 1.06
  )

# ==============================================================================
# GRÁFICO
# ==============================================================================
grafico <- ggplot(tabla_final, aes(x = anio, y = pib_pc)) +
  geom_rect(
    data = fases, inherit.aes = FALSE,
    aes(xmin = desde, xmax = hasta, ymin = -Inf, ymax = Inf, fill = tipo),
    alpha = 0.35
  ) +
  geom_line(color = fundar_pal("azul_oscuro"), linewidth = 1.2) +
  geom_text(
    data = fases, inherit.aes = FALSE,
    aes(x = (desde + hasta) / 2, y = y_lab, label = label),
    family = "Aktiv", size = 3.2, lineheight = 0.9, fontface = "bold", color = "grey25"
  ) +
  scale_fill_manual(values = c(expansion = fundar_pal("celeste"),
                               caida     = fundar_pal("rosa_palido"))) +
  scale_x_continuous(breaks = unique(c(fases$desde, fases$hasta)),
                     expand = expansion(mult = c(0.01, 0.02))) +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ","),
                     limits = c(0, max(tabla_final$pib_pc) * 1.12),
                     expand = expansion(mult = c(0, 0))) +
  labs(
    title    = "Desde 1975, las expansiones de Argentina no lograron sostenerse",
    subtitle = paste0("PIB per cápita de Argentina (en dólares constantes de 2015), 1975-", anio_ult,
                      ". Variación acumulada por fase"),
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
write_csv(fases |> select(fase, desde, hasta, pc_desde, pc_hasta, variacion),
          file.path(outstub_tab, paste0(slug, "_fases.csv")))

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
