# ==============================================================================
# NEWSLETTER CRECIMIENTO · GRÁFICO 5 (¿Todas las provincias crecieron al mismo ritmo?)
# Variación acumulada del PIB per cápita provincial desde 1895: mapa + barras
# Fuente: Argendata (Fundar) con base en Aráoz et al. (2020), CEPAL, MECON y Fundación Norte y Sur
# ==============================================================================
# Correr con el directorio de trabajo en la carpeta que contiene newsletter_argendata/
# El mapa se descarga con geoAr (necesita conexión a internet).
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

library(sf)
library(geoAr)
library(patchwork)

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
  tema         = "Crecimiento: variación del PIB per cápita provincial desde 1895 (mapa y barras)",
  fuente       = "Argendata (Fundar) con base en Aráoz et al. (2020), CEPAL, Ministerio de Economía y Fundación Norte y Sur",
  fuente_url   = "https://argendata.fund.ar/topico/crecimiento/",
  archivos_raw = c("crecimiento/provincia_pib_pc.csv", "crecimiento/provincia_part_vab.csv"),
  script       = "g5_provincias_pib_pc_variacion.R",
  sheets_label = "Gráficos crecimiento",
  sheets_url   = "<completar link al sheet>"
)

slug <- "g5_provincias_pib_pc_variacion"

anio_base <- 1895
tope_barras <- 8   # las barras se cortan en 800% para que Neuquén no aplaste al resto

# ==============================================================================
# LECTURA Y TRANSFORMACIÓN
# ==============================================================================
pib_pc <- read_csv(file.path(instub, "provincia_pib_pc.csv"), show_col_types = FALSE)
vab    <- read_csv(file.path(instub, "provincia_part_vab.csv"), show_col_types = FALSE)

anio_ult <- max(pib_pc$anio)

# Promedio nacional: VAB total / población implícita (VAB / PIB per cápita de cada provincia)
nacional <- pib_pc |>
  inner_join(vab |> select(geocodigoFundar, anio, vab), by = c("geocodigoFundar", "anio")) |>
  mutate(pob = vab / pib_pc) |>
  group_by(anio) |>
  summarise(pib_pc = sum(vab) / sum(pob), .groups = "drop")

var_nac <- nacional$pib_pc[nacional$anio == anio_ult] / nacional$pib_pc[nacional$anio == anio_base] - 1

tabla_final <- pib_pc |>
  filter(anio %in% c(anio_base, anio_ult)) |>
  select(geocodigoFundar, provincia = geonombreFundar, region = region_pbg, anio, pib_pc) |>
  pivot_wider(names_from = anio, values_from = pib_pc, names_prefix = "pib_pc_") |>
  rename(pib_pc_base = 4, pib_pc_ult = 5) |>
  mutate(
    variacion   = pib_pc_ult / pib_pc_base - 1,
    veces       = pib_pc_ult / pib_pc_base,
    tasa_anual  = veces^(1 / (anio_ult - anio_base)) - 1,
    rel_nac_base = 100 * pib_pc_base / nacional$pib_pc[nacional$anio == anio_base],
    rel_nac_ult  = 100 * pib_pc_ult / nacional$pib_pc[nacional$anio == anio_ult],
    puesto_pc_base = rank(-pib_pc_base),
    puesto_var  = rank(-variacion)
  ) |>
  arrange(desc(variacion)) |>
  bind_rows(tibble(
    geocodigoFundar = "AR", provincia = "Total país", region = NA_character_,
    pib_pc_base = nacional$pib_pc[nacional$anio == anio_base],
    pib_pc_ult  = nacional$pib_pc[nacional$anio == anio_ult],
    variacion = var_nac, veces = var_nac + 1,
    tasa_anual = (var_nac + 1)^(1 / (anio_ult - anio_base)) - 1,
    rel_nac_base = 100, rel_nac_ult = 100
  ))

# Categorías centradas en el promedio nacional (editar cortes si cambian los datos)
cortes  <- c(-Inf, 1, var_nac, 4, 6, Inf)
etiq    <- c("Menos de 100%",
             paste0("100% a ", fmt_pct0(var_nac), " (promedio)"),
             paste0(fmt_pct0(var_nac), " a 400%"),
             "400% a 600%",
             "Más de 600%")
colores <- setNames(c(fundar_pal("coral"), fundar_pal("rosa_palido"), fundar_pal("celeste"),
                      fundar_pal("azul"), fundar_pal("azul_oscuro")), etiq)

prov <- tabla_final |>
  filter(geocodigoFundar != "AR") |>
  mutate(categoria = cut(variacion, breaks = cortes, labels = etiq, right = FALSE))

# ==============================================================================
# MAPA
# ==============================================================================
geo_prov <- get_geo("ARGENTINA", level = "provincia")
mapa_arg <- geo_prov |>
  add_geo_codes() |>
  st_make_valid() |>
  st_crop(st_bbox(c(xmin = -74, xmax = -52, ymin = -56, ymax = -21), crs = st_crs(geo_prov)))

mapa_datos <- mapa_arg |> left_join(prov, by = c("codprov_iso" = "geocodigoFundar"))

g_mapa <- ggplot(mapa_datos) +
  geom_sf(aes(fill = categoria), color = "white", linewidth = 0.3) +
  scale_fill_manual(values = colores, drop = FALSE, name = NULL) +
  guides(fill = guide_legend(ncol = 1)) +
  theme_void(base_size = 11, base_family = "Aktiv") +
  theme(legend.position = "inside", legend.position.inside = c(0.98, 0.12),
        legend.justification = c(1, 0), legend.text = element_text(size = 8),
        legend.key.size = unit(0.4, "cm"))

# ==============================================================================
# BARRAS
# ==============================================================================
df_barras <- prov |>
  mutate(provincia = fct_reorder(provincia, variacion),
         valor_graf = pmin(variacion, tope_barras),
         label = fmt_pct0(variacion))

g_barras <- ggplot(df_barras, aes(x = valor_graf, y = provincia, fill = categoria)) +
  geom_col(width = 0.72) +
  geom_vline(xintercept = var_nac, linetype = "dashed", color = "grey35", linewidth = 0.4) +
  annotate("text", x = var_nac, y = nrow(df_barras) + 0.9, label = paste0("Promedio país: ", fmt_pct0(var_nac)),
           hjust = -0.05, vjust = 0, size = 2.9, family = "Aktiv", color = "grey35") +
  geom_label(aes(label = label), hjust = -0.1, size = 2.9, family = "Aktiv", color = "grey20",
             fill = "white", label.size = 0, label.padding = unit(0.08, "lines")) +
  scale_fill_manual(values = colores, drop = FALSE) +
  scale_x_continuous(labels = fmt_pct0, limits = c(0, tope_barras * 1.12),
                     expand = expansion(mult = c(0, 0))) +
  scale_y_discrete(expand = expansion(add = c(0.6, 1.4))) +
  labs(x = NULL, y = NULL) +
  theme_argendata(base_size = 11) +
  theme(legend.position = "none", panel.grid.major.y = element_blank())

# ==============================================================================
# COMPOSICIÓN
# ==============================================================================
grafico <- g_mapa + g_barras +
  plot_layout(widths = c(1, 1.25)) +
  plot_annotation(
    title    = paste0("Desde ", anio_base, ", el PIB per cápita de Neuquén se multiplicó por ",
                      fmt_num(max(prov$veces)), "; el de Formosa casi no cambió"),
    subtitle = paste0("Variación acumulada del PIB per cápita provincial, ", anio_base, "-", anio_ult,
                      " (en %). Pesos constantes de 2004"),
    caption  = paste0("Fuente: ", meta$fuente,
                      ". La barra de Neuquén está truncada en ", fmt_pct0(tope_barras), "."),
    theme = theme_argendata()
  )

grafico

# ==============================================================================
# EXPORTAR
# ==============================================================================
write_csv(tabla_final, file.path(outstub_tab, paste0(slug, ".csv")))

ggsave(file.path(outstub_plot, paste0(slug, ".png")), grafico,
       device = "png", bg = "white", width = 11, height = 8, dpi = 300)
ggsave(file.path(outstub_plot, paste0(slug, ".svg")), grafico,
       device = svglite, bg = "white", width = 11, height = 8)

# ==============================================================================
# FILA PARA EL README
# ==============================================================================
cat(sprintf(
  "| %s | %s | [Link](%s) | %s | %s | `%s` | [%s](%s) |\n",
  meta$tema, meta$fuente, meta$fuente_url, format(Sys.Date()),
  paste(sprintf("`%s`", meta$archivos_raw), collapse = ", "),
  meta$script, meta$sheets_label, meta$sheets_url
))
