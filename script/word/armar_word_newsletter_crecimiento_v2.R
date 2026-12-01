# ==============================================================================
# NEWSLETTER CRECIMIENTO · ARMADO DEL WORD (BORRADOR V2)
# Versión sin "El dato" (ya salió) y sin la sección provincial. El contenido del
# dato 1975-2025 se integra a "La respuesta" como sección propia.
# Las cifras del texto salen de input/crecimiento/cifras_newsletter_crecimiento.csv
# (script raw_a_input/cifras_newsletter_crecimiento.R).
#
# Usa los gráficos g1 a g4 de output/crecimiento/graficos (g5, provincias, no va).
# OJO: correr este script pisa el .docx v2. Si ya lo editaste a mano, reemplazá los
# gráficos directamente en Word (clic derecho > Cambiar imagen > Desde un archivo).
# ==============================================================================
# Correr con el directorio de trabajo en la carpeta que contiene newsletter_argendata/
# ==============================================================================

library(officer)
library(magrittr)

dir_graf <- file.path("newsletter_argendata", "output", "crecimiento", "graficos")
out_docx <- file.path("newsletter_argendata", "docs", "ARNEWS - Crecimiento (borrador v2).docx")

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

grafico <- function(doc, archivo, ancho_in, alto_in) {
  ancho <- 6.5
  body_add_img(doc, src = file.path(dir_graf, archivo), width = ancho,
               height = ancho * alto_in / ancho_in, style = "centered")
}

doc <- read_docx()

# ==============================================================================
# LA RESPUESTA (introducción)
# ==============================================================================
doc <- doc |>
  body_add_par("La respuesta", style = "heading 1") |>
  asunto("De potencia agroexportadora a medio siglo de crecimiento irregular") |>
  parrafo(paste(
    "Desde mediados de la década de 1970, el PIB per cápita argentino creció a menos de la mitad del",
    "ritmo del promedio mundial. Sin embargo, no siempre fue así. Durante el siglo XIX y buena parte del XX,",
    "el ingreso por habitante del país avanzó al ritmo de las economías más dinámicas de la época, y en",
    "1900 era similar al de Francia o Alemania. El quiebre llegó en 1975. Desde entonces, Argentina",
    "alterna expansiones cortas con crisis profundas."
  )) |>
  parrafo(paste(
    "¿Cómo llegó Argentina a estar entre los países de mayor crecimiento del siglo XIX?",
    "¿Cuándo empezó a quedarse atrás? ¿Cuánto se alejó del resto del mundo desde 1975?",
    "¿Por qué creció menos que otras regiones?"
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
# Sección 3: cuánto se alejó desde 1975 (lo que en la v1 era El dato)
# ------------------------------------------------------------------------------
doc <- doc |>
  body_add_par("¿Cuánto se alejó Argentina del resto del mundo desde 1975?", style = "heading 2") |>
  grafico("g1_pib_pc_cambio_1975_paises.png", 10, 6) |>
  parrafo(paste(
    "Entre 1975 y 2025, el PIB per cápita de Argentina creció 33,7%, el equivalente a 0,58% por año.",
    "Es menos de la mitad del ritmo que el país había sostenido entre 1820 y 1975 (1,36% anual).",
    "En el mismo período, el promedio mundial aumentó 124% (1,63% anual)."
  )) |>
  parrafo(paste(
    "Frente a países de referencia, la distancia es todavía mayor. Brasil creció 89%, Alemania 118%,",
    "Estados Unidos 149% y Uruguay 168%. Singapur multiplicó su ingreso por habitante por siete.",
    "Entre las grandes regiones del mundo, solo las de África subsahariana crecieron menos que Argentina:",
    "el PIB per cápita de esa región aumentó 8,5% en cincuenta años."
  ))

# ------------------------------------------------------------------------------
# Sección 4: por qué (fases y causas) + cierre
# ------------------------------------------------------------------------------
doc <- doc |>
  body_add_par("¿Por qué Argentina creció menos que otras regiones?", style = "heading 2") |>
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
  )) |>
  parrafo(paste(
    "En definitiva, la historia del crecimiento argentino tiene dos mitades. Hasta 1950, el país creció",
    "más rápido que el promedio mundial, y entre 1950 y 1975 siguió creciendo, aunque ya por debajo del",
    "mundo y de Europa. Desde 1975, la inestabilidad macroeconómica y la pérdida de capacidades productivas",
    "explican por qué el ingreso por habitante creció 33,7% en medio siglo, contra 124% del mundo,",
    "y por qué en 2025 todavía no recuperaba el nivel de 2011."
  )) |>
  body_add_fpar(fpar(ftext("¿Querés ver la serie completa? Entrá a ", f_txt),
                     hyperlink_ftext(text = "Crecimiento en Argendata", prop = f_link, href = link_ad),
                     ftext(".", f_txt), fp_p = p_txt))

print(doc, target = out_docx)
cat("Word generado en:", out_docx, "\n")
