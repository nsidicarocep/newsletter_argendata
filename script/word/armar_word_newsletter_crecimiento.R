# ==============================================================================
# NEWSLETTER CRECIMIENTO · ARMADO DEL WORD
# Arma el borrador del newsletter (El dato + La respuesta) con los gráficos de
# output/crecimiento/graficos. Las cifras del texto salen de
# input/crecimiento/cifras_newsletter_crecimiento.csv (script raw_a_input/cifras_newsletter_crecimiento.R).
#
# Flujo para actualizar:
#   1. Bajar los CSV nuevos de Argendata a raw/crecimiento.
#   2. Correr script/raw_a_input/cifras_newsletter_crecimiento.R y revisar qué cifras cambiaron.
#   3. Correr los scripts g1 a g5 de script/graficos_para_html/crecimiento.
#   4. Corregir acá las cifras del texto que hayan cambiado y volver a correr este script.
# OJO: correr este script pisa el .docx. Si ya editaste el Word a mano, reemplazá los
# gráficos directamente en Word (clic derecho > Cambiar imagen > Desde un archivo).
# ==============================================================================
# Correr con el directorio de trabajo en la carpeta que contiene newsletter_argendata/
# ==============================================================================

library(officer)
library(magrittr)

dir_graf <- file.path("newsletter_argendata", "output", "crecimiento", "graficos")
out_docx <- file.path("newsletter_argendata", "docs", "ARNEWS - Crecimiento (borrador).docx")

link_ad <- "https://argendata.fund.ar/topico/crecimiento/"

# ------------------------------------------------------------------------------
# Formatos
# ------------------------------------------------------------------------------
fuente   <- "Calibri"
f_txt    <- fp_text(font.family = fuente, font.size = 11)
f_bold   <- fp_text(font.family = fuente, font.size = 11, bold = TRUE)
f_nota   <- fp_text(font.family = fuente, font.size = 10, italic = TRUE, shading.color = "yellow")
f_link   <- fp_text(font.family = fuente, font.size = 11, color = "#3d6b9e", underlined = TRUE)
p_txt    <- fp_par(padding.bottom = 6, line_spacing = 1.15)

parrafo <- function(doc, texto) body_add_fpar(doc, fpar(ftext(texto, f_txt), fp_p = p_txt))
nota    <- function(doc, texto) body_add_fpar(doc, fpar(ftext(paste0("[Nota para revisar: ", texto, "]"), f_nota), fp_p = p_txt))
asunto  <- function(doc, texto) body_add_fpar(doc, fpar(ftext("Asunto: ", f_bold), ftext(texto, f_txt), fp_p = p_txt))
pregunta <- function(doc, texto) body_add_fpar(doc, fpar(ftext(texto, f_bold), fp_p = p_txt))

grafico <- function(doc, archivo, ancho_in, alto_in) {
  ancho <- 6.5
  body_add_img(doc, src = file.path(dir_graf, archivo), width = ancho,
               height = ancho * alto_in / ancho_in, style = "centered")
}

doc <- read_docx()

# ==============================================================================
# EL DATO
# ==============================================================================
doc <- doc |>
  body_add_par("El dato", style = "heading 1") |>
  asunto("Desde 1975, el PIB per cápita argentino creció 34%; el del mundo, 124%") |>
  grafico("g1_pib_pc_cambio_1975_paises.png", 10, 6) |>
  parrafo(paste(
    "Entre 1975 y 2025, el PIB per cápita de Argentina creció 33,7%, el equivalente a 0,58% por año.",
    "En el mismo período, el promedio mundial aumentó 124% (1,63% anual).",
    "Frente a países de referencia, la distancia es todavía mayor: Brasil creció 89%, Alemania 118%,",
    "Estados Unidos 149% y Uruguay 168%. Singapur multiplicó su ingreso por habitante por siete."
  )) |>
  parrafo(paste(
    "El ritmo argentino de las últimas cinco décadas es menos de la mitad del que el país sostuvo entre",
    "1820 y 1975 (1,36% anual). Entre las grandes regiones del mundo, solo las de África subsahariana",
    "crecieron menos: el PIB per cápita de esa región aumentó 8,5% en cincuenta años."
  )) |>
  body_add_fpar(fpar(ftext("¿Querés ver la serie completa? Entrá a ", f_txt),
                     hyperlink_ftext(text = "Crecimiento en Argendata", prop = f_link, href = link_ad),
                     ftext(".", f_txt), fp_p = p_txt))

# ==============================================================================
# LA RESPUESTA
# ==============================================================================
doc <- doc |>
  body_add_break() |>
  body_add_par("La respuesta", style = "heading 1") |>
  asunto("De potencia agroexportadora a medio siglo de crecimiento irregular") |>
  parrafo(paste(
    "Argentina no siempre creció poco. Durante el siglo XIX y buena parte del XX, su ingreso por",
    "habitante avanzó al ritmo de las economías más dinámicas de la época, y en 1900 tenía un PIB",
    "per cápita similar al de Francia o Alemania. El quiebre llegó a mediados de la década de 1970.",
    "Desde entonces, el país alterna expansiones cortas con crisis profundas, y el crecimiento de largo",
    "plazo se repartió de forma muy desigual entre las provincias."
  )) |>
  parrafo(paste(
    "¿Cómo llegó Argentina a estar entre los países de mayor crecimiento del siglo XIX?",
    "¿Cuándo empezó a quedarse atrás? ¿Por qué creció menos que otras regiones desde 1975?",
    "¿Todas las provincias crecieron al mismo ritmo?"
  ))

# ------------------------------------------------------------------------------
# Sección 1: siglo XIX
# ------------------------------------------------------------------------------
doc <- doc |>
  body_add_par("¿Cómo creció Argentina en el siglo XIX?", style = "heading 2") |>
  grafico("g3_pib_pc_ranking_1820_1900.png", 9, 6.5) |>
  parrafo(paste(
    "Entre 1820 y 1900, el PIB per cápita argentino creció 188%, a una tasa de 1,33% anual.",
    "Fue el séptimo mayor crecimiento entre los 34 países con datos para ese período y casi duplicó",
    "el del promedio mundial (101%). Solo lo superaron Nueva Zelanda, Australia, Chile, Polonia,",
    "Canadá y Estados Unidos."
  )) |>
  nota(paste(
    "el sitio de Argendata dice que fue \"la cuarta más alta del mundo\". Con el CSV de Maddison 2023",
    "que publica el propio sitio (pib_per_capita_historico_cambio_1820.csv), Argentina queda 7.ª sobre 34",
    "países. Confirmar con el equipo de Crecimiento qué muestra usaron."
  )) |>
  parrafo(paste(
    "El despegue se concentró en las últimas décadas del siglo. Entre 1820 y 1870, el ingreso por",
    "habitante creció 0,77% anual; entre 1870 y 1900, 2,27%. La aceleración tuvo dos motores.",
    "Por un lado, la estabilización política iniciada a mediados de siglo, que permitió expandir la",
    "frontera agropecuaria. Por otro, la integración a la economía mundial. El ferrocarril y los barcos",
    "frigoríficos abarataron el transporte de cereales y carne, productos de clima templado que hasta",
    "entonces no podían exportarse a gran escala por su bajo valor por tonelada."
  )) |>
  parrafo(paste(
    "Con ese ritmo, en 1900 Argentina tenía un PIB per cápita de 4.583 dólares (a paridad de poder",
    "adquisitivo de 2011), prácticamente igual al de Francia (4.584) y cercano a los de Canadá (4.640)",
    "y Alemania (4.758). Era el doble del promedio mundial, de 2.265 dólares."
  )) |>
  nota(paste(
    "el sitio dice que en 1900 Argentina estaba \"entre los 10 de mayor PIB per cápita del mundo\".",
    "Con pib_per_capita_historico.csv queda 13.ª sobre 50 países con datos para ese año. Por eso el",
    "texto compara con Francia, Alemania y Canadá y no menciona el ranking."
  ))

# ------------------------------------------------------------------------------
# Sección 2: 1900-1975
# ------------------------------------------------------------------------------
doc <- doc |>
  body_add_par("¿Cuándo empezó Argentina a quedarse atrás?", style = "heading 2") |>
  grafico("g4_pib_pc_cambio_1900_1975.png", 10, 6) |>
  parrafo(paste(
    "Entre 1900 y 1975, el PIB per cápita argentino se multiplicó por 2,8, lo que equivale a 1,39% anual.",
    "El recorrido tuvo caídas fuertes, como las de la Primera Guerra Mundial y la crisis de 1930, seguidas",
    "de recuperaciones. El ritmo fue parecido bajo el modelo agroexportador (1,45% anual entre 1900 y 1929)",
    "y bajo la industrialización por sustitución de importaciones (1,36% entre 1929 y 1975). La diferencia",
    "aparece dentro de esta segunda etapa: entre 1929 y 1950 la economía creció 0,63% anual, golpeada",
    "por la crisis del 30, y entre 1950 y 1975 aceleró a 1,97%."
  )) |>
  parrafo(paste(
    "La comparación con el resto del mundo cambia a partir de 1950. En la primera mitad del siglo,",
    "Argentina creció 1,11% anual, por encima del promedio mundial (0,79%) y de Europa Occidental (0,86%),",
    "aunque por debajo de Australia (1,23%) y Estados Unidos (1,29%). Después de 1950 la relación se",
    "invirtió. Entre 1950 y 1970, Argentina creció 1,92% anual, contra 2,92% del mundo y 4,08% de Europa",
    "Occidental, que atravesaba la etapa de mayor crecimiento de su historia. El país siguió creciendo,",
    "pero empezó a perder terreno antes de 1975."
  )) |>
  nota(paste(
    "para el mundo y Europa Occidental Maddison tiene datos decenales; por eso la comparación de",
    "posguerra es 1950-1970 y no 1950-1975."
  ))

# ------------------------------------------------------------------------------
# Sección 3: desde 1975
# ------------------------------------------------------------------------------
doc <- doc |>
  body_add_par("¿Por qué Argentina creció menos que otras regiones desde 1975?", style = "heading 2") |>
  grafico("g2_pib_pc_argentina_fases.png", 10, 6) |>
  parrafo(paste(
    "Desde 1975, Argentina tuvo solo dos etapas de crecimiento sostenido. Entre 1990 y 1998, en los",
    "primeros años de la convertibilidad, el PIB per cápita aumentó 39,8%. Entre 2002 y 2011, en la",
    "posconvertibilidad, subió 58,4%. Ninguna de las dos se sostuvo. La primera terminó en la crisis de",
    "1998-2002, con una caída de 21,9%. La segunda dio paso a un estancamiento que todavía perdura:",
    "en 2025, el PIB per cápita era 5,4% menor que en 2011, su máximo histórico. Antes de esas",
    "expansiones, entre 1975 y 1990, ya había caído 18,3%."
  )) |>
  parrafo(paste(
    "Detrás de este patrón de avances y retrocesos hay dos explicaciones principales. La primera es la",
    "imposibilidad de estabilizar la macroeconomía: la inflación argentina superó la media mundial durante",
    "casi todo el período, con la excepción de los años que van de 1993 a mediados de los 2000. La segunda",
    "tiene que ver con la estructura productiva. La salida del modelo de industrialización por sustitución",
    "de importaciones y los intentos de apertura fueron más abruptos que en otros países, y ocurrieron en",
    "una economía más industrializada. El resultado fue una mayor destrucción de capacidades productivas,",
    "que el surgimiento de nuevos sectores dinámicos todavía no logró compensar."
  ))

# ------------------------------------------------------------------------------
# Sección 4: provincias
# ------------------------------------------------------------------------------
doc <- doc |>
  body_add_par("¿Todas las provincias crecieron al mismo ritmo?", style = "heading 2") |>
  grafico("g5_provincias_pib_pc_variacion.png", 11, 8) |>
  parrafo(paste(
    "No. Entre 1895 y 2023, el PIB per cápita del país se multiplicó por 2,97, una suba de 197%.",
    "Detrás de ese promedio hay trayectorias muy distintas. En un extremo está Neuquén, cuyo PIB per",
    "cápita se multiplicó por 19,6 gracias al auge hidrocarburífero de la segunda mitad del siglo XX,",
    "al que se sumaron las grandes represas hidroeléctricas. Le siguen CABA (575%), San Luis (465%),",
    "Chubut (427%) y Catamarca (408%). En el otro extremo, el ingreso por habitante de Formosa (8%) y",
    "Tucumán (23%) casi no cambió en más de un siglo. Chaco (57%), San Juan (77%), Misiones (77%) y",
    "Mendoza (86%) crecieron menos de la mitad que el promedio nacional."
  )) |>
  parrafo(paste(
    "Los datos muestran cierta convergencia. Las cinco provincias más pobres en 1895 (Neuquén, Catamarca,",
    "Santiago del Estero, San Luis y La Rioja) crecieron por encima del promedio, entre 310% y 1.856%.",
    "A la inversa, Formosa, Tucumán, San Juan y Mendoza estaban entre las ocho de mayor PIB per cápita",
    "en 1895 y hoy están por debajo de la media. El caso extremo es Formosa, que pasó de tener un PIB",
    "per cápita 32% superior al promedio nacional a uno que no llega a la mitad (48% de la media)."
  )) |>
  nota(paste(
    "el valor de Formosa en 1895 (132% de la media, 5.º más alto) es llamativo para un territorio",
    "nacional de entonces. Viene de provincia_pib_pc.csv (Aráoz et al., 2020); conviene chequearlo antes",
    "de destacarlo."
  )) |>
  parrafo(paste(
    "La gran excepción es CABA. Ya era la cuarta jurisdicción más rica en 1895 y aun así tuvo el segundo",
    "mayor crecimiento: pasó de un PIB per cápita 34% superior a la media nacional a uno que la triplica.",
    "Influyen el bajo crecimiento de su población, en parte porque el área metropolitana se expandió",
    "hacia el conurbano, y la radicación de servicios intensivos en conocimiento de alta productividad.",
    "La provincia de Buenos Aires hizo el recorrido inverso. En 1914 su PIB per cápita superaba en 8% al",
    "promedio del país; desde 1975 se ubica, en promedio, 16% por debajo. Mendoza pasó de estar 20% por",
    "encima de la media en 1895 a 25% por debajo en 2023, y Santa Fe, de 34% por encima a un nivel",
    "similar al promedio. Córdoba fue la única de las grandes que se acercó a la media: pasó de estar",
    "22% por debajo a 3% por debajo."
  )) |>
  nota(paste(
    "el sitio de Argendata usa 2022 o 2024 según el párrafo y dice que CABA era \"39% más rica\" en 1895,",
    "que Buenos Aires estaba \"7%\" arriba en 1914 y \"14%\" abajo desde los 70, y que Córdoba hoy es",
    "\"3% más rica\". Con los CSV actuales (último año 2023) los valores son 34%, 8%, 16% y 3% más pobre.",
    "El texto usa los del CSV."
  ))

print(doc, target = out_docx)
cat("Word generado en:", out_docx, "\n")
