# Generar graficos para newsletter - empleo en sectores de servicios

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
# setwd(r'(E:/Fundar/)')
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
instub  <- 'newsletter_argendata/raw'
outstub <- 'newsletter_argendata/output'

# Switch para mostrar/ocultar etiquetas en los graficos
mostrar_etiquetas <- TRUE

# ---------------------------------------------------------------------------
# 1. Cargar datos
# ---------------------------------------------------------------------------

# Los datos los saque manualmente de CGI y los guarde en 
# https://docs.google.com/spreadsheets/d/1GLkfgDncfDFgqNh4WNjtznyO4I0Lsrj2voYyGq-FESM/edit?gid=0#gid=0
data <- read_csv(file.path(instub, 'puestos_cgi_servicios_2025.csv'))


# ---------------------------------------------------------------------------
# 2. Filtrar y llevar a formato tidy
# ---------------------------------------------------------------------------

# Me quedo solo con sectores de Servicios y excluyo desagregaciones
# (publica/privada de Enseñanza y Salud) para evitar doble conteo. 
# Mantengo el agregado de Enseñanza y de Salud.

sectores_excluir <- c(
  "Enseñanza pública",
  "Enseñanza privada",
  "Servicios sociales y de salud públicos",
  "Servicios sociales y de salud privados"
)

df_servicios <- data %>%
  mutate(`Tipo sector` = if_else(Sector == 'Electricidad, gas y agua','Bienes',`Tipo sector`)) %>% 
  filter(`Tipo sector` == "Servicios" | Sector == 'Total excluido sector público',
         !Sector %in% sectores_excluir) %>%
  clean_names()


# ---------------------------------------------------------------------------
# 3. Recodificar nombres de sectores (acortarlos para que entren en el grafico)
# ---------------------------------------------------------------------------
# Esta seccion esta separada a proposito para que sea facil ajustar los 
# nombres uno por uno antes de graficar.

df_servicios <- df_servicios %>%
  mutate(sector_corto = recode(sector,
                               #"Electricidad, gas y agua"                                                        = "Suministro EGA",
                               "Comercio mayorista, minorista y reparaciones"                                    = "Comercio",
                               "Hoteles y restaurantes"                                                          = "Hoteles y restaurantes",
                               "Transporte, almacenamiento y comunicaciones"                                     = "Transporte y comunicación",
                               "Intermediación financiera"                                                       = "Finanzas",
                               "Actividades inmobiliarias, empresariales y de alquiler"                          = "Ss. empresariales",
                               "Administración pública y defensa; planes de seguridad social de afiliación obligatoria" = "Adm. pública",
                               "Enseñanza"                                                                       = "Enseñanza",
                               "Servicios sociales y de salud"                                                   = "Ss. sociales y salud",
                               "Otras actividades de servicios comunitarias, sociales y personales"              = "Ss. comunitarios",
                               "Hogares privados con servicio doméstico"                                         = "S. doméstico",
                               'Total excluido sector público'                                                   = "Total sector privado"
  ))


# ---------------------------------------------------------------------------
# 4. Datasets en formato tidy para cada grafico
# ---------------------------------------------------------------------------

# 4a. Para el grafico de totales: ordenado por puestos
df_totales <- df_servicios %>%
  select(sector_corto, puestos_totales) %>%
  mutate(sector_corto = fct_reorder(sector_corto, puestos_totales))

# 4b. Para el grafico de proporciones: formato largo
# Mantengo el mismo orden de sectores que en el grafico de totales 
# para que los dos graficos sean comparables visualmente.
orden_sectores <- df_servicios %>%
  arrange(prop_ar) %>%       # ascendente: el menor primero -> queda abajo en el grafico
  pull(sector_corto)

df_proporciones <- df_servicios %>%
  select(sector_corto, prop_ar, prop_anr, prop_na) %>%
  pivot_longer(
    cols      = c(prop_ar, prop_anr, prop_na),
    names_to  = "categoria",
    values_to = "proporcion"
  ) %>%
  mutate(
    categoria = recode(categoria,
                       "prop_ar"  = "Asalariados registrados",
                       "prop_anr" = "Asalariados no registrados",
                       "prop_na"  = "No asalariados"
    ),
    # Orden de apilamiento: registrados -> no registrados -> no asalariados
    categoria    = factor(categoria, levels = c(
      "Asalariados registrados",
      "Asalariados no registrados",
      "No asalariados"
    )),
    sector_corto = factor(sector_corto, levels = orden_sectores)
  )


# ---------------------------------------------------------------------------
# 5. Grafico 2: barras horizontales con total de empleo por sector
# ---------------------------------------------------------------------------

grafico2 <- ggplot(df_totales %>% filter(sector_corto != 'Total sector privado'), aes(x = puestos_totales, y = sector_corto)) +
  geom_col(fill = "#71b6c6", width = 0.75) +
  { if (mostrar_etiquetas)
    geom_text(
      aes(label = label_number(big.mark = ".", decimal.mark = ",")(puestos_totales)),
      family   = "Aktiv",
      hjust    = -0.15,
      size     = 4,
      color    = "black"
    )
  } +
  scale_x_continuous(
    expand = expansion(mult = c(0, 0.12)),
    labels = label_number(big.mark = ".", decimal.mark = ","),
    breaks = c(0,1000,2000,3000,4000)# seq(min(df_totales$puestos_totales), max(df_totales$puestos_totales), length.out = 5),
  ) +
  xlab('') +
  ylab('') +
  theme_classic(base_size = 12, base_family = "Aktiv") +
  theme(
    text               = element_text(color = "black"),
    legend.position    = "bottom",   # "none" en el grafico2
    legend.title       = element_blank(),
    legend.text        = element_text(family = "Aktiv", size = 10, color = "black"),
    plot.title         = element_text(family = "Aktiv", face = "bold", size = 14, color = "black", margin = margin(b = 4)),
    plot.subtitle      = element_text(family = "Aktiv", size = 10, color = "black", margin = margin(b = 12)),
    plot.caption       = element_text(family = "Aktiv", size = 8,  color = "black", hjust = 1),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_blank(),
    axis.ticks         = element_blank(),
    axis.line.y        = element_blank(),
    plot.margin = margin(t = 5, r = 15, b = 5, l = -16.5, unit = "pt"),
    axis.text.x        = element_text(family = "Aktiv", margin = margin(r = 10), size = 11, color = "black"),
    axis.text.y        = element_text(family = "Aktiv", margin = margin(r = 10), size = 11, color = "black")
  )

grafico2


# ---------------------------------------------------------------------------
# 6. Grafico 3: barras horizontales apiladas con proporciones
# ---------------------------------------------------------------------------

paleta_categorias <- c(
  "Asalariados registrados"    = "#71b6c6",
  "Asalariados no registrados" = "#f7afb3",
  "No asalariados"             = "#d15573"
)

# Orden descendente por proporcion de asalariados registrados:
# el sector con mayor prop_ar queda arriba, el menor queda abajo.

grafico3 <- ggplot(df_proporciones,
                   aes(x = proporcion, y = sector_corto, fill = categoria)) +
  geom_col(width = 0.75) +
  { if (mostrar_etiquetas)
    geom_text(
      aes(label = ifelse(proporcion >= 0.05,
                         percent(proporcion, accuracy = 1, decimal.mark = ","),
                         "")),
      position = position_stack(vjust = 0.5),
      family   = "Aktiv",
      size     = 3.5,
      color    = "white"
    )
  } +
  scale_fill_manual(values = paleta_categorias) +
  scale_x_continuous(
    expand = expansion(mult = c(0, 0)),
    labels = percent_format(accuracy = 1, decimal.mark = ",")
  ) +
  xlab('') +
  ylab('') +
  theme_classic(base_size = 12, base_family = "Aktiv") +
  theme(
    text               = element_text(color = "black"),
    legend.position    = "bottom",   # "none" en el grafico2
    legend.title       = element_blank(),
    legend.text        = element_text(family = "Aktiv", size = 10, color = "black"),
    plot.title         = element_text(family = "Aktiv", face = "bold", size = 14, color = "black", margin = margin(b = 4)),
    plot.subtitle      = element_text(family = "Aktiv", size = 10, color = "black", margin = margin(b = 12)),
    plot.caption       = element_text(family = "Aktiv", size = 8,  color = "black", hjust = 1),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_blank(),
    axis.ticks         = element_blank(),
    axis.line.y        = element_blank(),
    axis.line.x        = element_blank(),
    axis.text.x        = element_blank(),
    plot.margin = margin(t = 5, r = 15, b = 5, l = -16.5, unit = "pt"),
    axis.text.y        = element_text(family = "Aktiv", margin = margin(r = 10), size = 11, color = "black")
  )

grafico3


# ---------------------------------------------------------------------------
# 7. Exportar
# ---------------------------------------------------------------------------

ggsave(
  filename = file.path(outstub, "grafico3.png"),
  plot     = grafico2,
  device   = "png",
  bg       = "white",
  width    = 10,
  height   = 5.5,
  dpi      = 300
)

ggsave(
  filename = file.path(outstub, "grafico4.png"),
  plot     = grafico3,
  device   = "png",
  bg       = "white",
  width    = 10,
  height   = 5.5,
  dpi      = 300
)

write_csv(df_totales %>% filter(sector_corto != 'Total sector privado'),file.path(outstub,'g3.csv'))
write_csv(df_proporciones,file.path(outstub,'g4.csv'))
