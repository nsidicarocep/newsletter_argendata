# ==============================================================================
# NEWSLETTER CRECIMIENTO · CIFRAS DEL TEXTO
# Calcula todas las cifras que se citan en el borrador del newsletter, a partir de
# los CSV de Argendata (raw/crecimiento). Cada número del Word sale de una fila de
# input/crecimiento/cifras_newsletter_crecimiento.csv.
# Para actualizar: volver a bajar los CSV de https://argendata.fund.ar/topico/crecimiento/
# a raw/crecimiento, correr este script y revisar qué cifras cambiaron.
# ==============================================================================
# Correr con el directorio de trabajo en la carpeta que contiene newsletter_argendata/
# ==============================================================================

library(tidyverse)

instub  <- file.path("newsletter_argendata", "raw", "crecimiento")
outstub <- file.path("newsletter_argendata", "input", "crecimiento")

tasa_anual <- function(v0, v1, n) (v1 / v0)^(1 / n) - 1

cifras <- list()
agregar <- function(seccion, indicador, valor, unidad, nota = "") {
  cifras[[length(cifras) + 1]] <<- tibble(seccion, indicador, valor, unidad, nota)
}

# ------------------------------------------------------------------------------
# 1. El dato: 1975 - último año (Banco Mundial / OCDE, USD 2015)
# ------------------------------------------------------------------------------
c75 <- read_csv(file.path(instub, "pib_pc_cambio_1975.csv"), show_col_types = FALSE)
anio_ult <- max(c75$anio[c75$geonombreFundar == "Argentina"])
agregar("El dato", "ultimo_anio_bm", anio_ult, "año")

sel_75 <- c(ARG = "Argentina", WLD = "Mundo", URY = "Uruguay", USA = "Estados Unidos",
            DEU = "Alemania", BRA = "Brasil", SGP = "Singapur", CHN = "China", CHL = "Chile",
            KOR = "Corea del Sur", EUU = "Unión Europea", LCN = "América Latina y el Caribe",
            SSF = "África Subsahariana")
walk2(names(sel_75), sel_75, function(cod, nom) {
  fila <- c75 |> filter(geocodigoFundar == cod, anio == anio_ult)
  agregar("El dato", paste0("var_acum_1975_", cod), 100 * fila$cambio_relativo, "%", nom)
  agregar("El dato", paste0("tasa_anual_1975_", cod),
          100 * ((1 + fila$cambio_relativo)^(1 / (anio_ult - 1975)) - 1), "% anual", nom)
  agregar("El dato", paste0("veces_1975_", cod), 1 + fila$cambio_relativo, "veces", nom)
})

# Tasa 1820-1975 de Argentina (Maddison), para la comparación de largo plazo
c20 <- read_csv(file.path(instub, "pib_per_capita_historico_cambio_1820.csv"), show_col_types = FALSE)
arg20 <- c20 |> filter(geonombreFundar == "Argentina")
pc <- function(df, a) df$pib_per_capita[df$anio == a]
agregar("El dato", "tasa_anual_arg_1820_1975", 100 * tasa_anual(pc(arg20, 1820), pc(arg20, 1975), 155),
        "% anual", "Maddison, PPA 2011")

# ------------------------------------------------------------------------------
# 2. ¿Por qué Argentina se quedó atrás desde 1975? (fases)
# ------------------------------------------------------------------------------
arg75 <- c75 |> filter(geonombreFundar == "Argentina")
fases <- list(c(1975, 1990), c(1990, 1998), c(1998, 2002), c(2002, 2011), c(2011, anio_ult))
walk(fases, function(f) {
  v <- arg75$pib_pc[arg75$anio == f[2]] / arg75$pib_pc[arg75$anio == f[1]] - 1
  agregar("Por qué", paste0("var_arg_", f[1], "_", f[2]), 100 * v, "%")
})
agregar("Por qué", "anio_pico_pib_pc_arg", arg75$anio[which.max(arg75$pib_pc)], "año")

# ------------------------------------------------------------------------------
# 3. Siglo XIX (Maddison, 1820-1900)
# ------------------------------------------------------------------------------
r1900 <- c20 |>
  filter(anio == 1900, !str_detect(geocodigoFundar, "_MPD$"), geocodigoFundar != "WLD") |>
  arrange(desc(cambio_relativo)) |>
  mutate(puesto = row_number())
mundo20 <- c20 |> filter(geocodigoFundar == "WLD")

agregar("Siglo XIX", "var_arg_1820_1900", 100 * (pc(arg20, 1900) / pc(arg20, 1820) - 1), "%")
agregar("Siglo XIX", "tasa_arg_1820_1900", 100 * tasa_anual(pc(arg20, 1820), pc(arg20, 1900), 80), "% anual")
agregar("Siglo XIX", "tasa_arg_1820_1870", 100 * tasa_anual(pc(arg20, 1820), pc(arg20, 1870), 50), "% anual")
agregar("Siglo XIX", "tasa_arg_1870_1900", 100 * tasa_anual(pc(arg20, 1870), pc(arg20, 1900), 30), "% anual")
agregar("Siglo XIX", "var_mundo_1820_1900", 100 * (pc(mundo20, 1900) / pc(mundo20, 1820) - 1), "%")
agregar("Siglo XIX", "tasa_mundo_1820_1900", 100 * tasa_anual(pc(mundo20, 1820), pc(mundo20, 1900), 80), "% anual")
agregar("Siglo XIX", "puesto_arg_crec_1820_1900", r1900$puesto[r1900$geonombreFundar == "Argentina"],
        "puesto", paste0("sobre ", nrow(r1900), " países con datos en 1820 y 1900"))
agregar("Siglo XIX", "n_paises_crec_1820_1900", nrow(r1900), "países")
walk(c("Nueva Zelanda", "Australia", "Chile", "Canadá", "Estados Unidos", "Francia", "Alemania"), function(p) {
  agregar("Siglo XIX", paste0("var_1820_1900_", p),
          100 * r1900$cambio_relativo[r1900$geonombreFundar == p], "%", p)
})

# Nivel del PIB per cápita en 1900 (ranking entre países, sin agregados)
h <- read_csv(file.path(instub, "pib_per_capita_historico.csv"), show_col_types = FALSE)
n1900 <- h |>
  filter(anio == 1900, !str_detect(geocodigoFundar, "_MPD$"), geocodigoFundar != "WLD") |>
  arrange(desc(pib_per_capita)) |>
  mutate(puesto = row_number())
agregar("Siglo XIX", "puesto_arg_nivel_pib_pc_1900", n1900$puesto[n1900$geonombreFundar == "Argentina"],
        "puesto", paste0("sobre ", nrow(n1900), " países con datos en 1900"))
walk(c("Argentina", "Francia", "Alemania", "Canadá", "Estados Unidos", "Reino Unido"), function(p) {
  agregar("Siglo XIX", paste0("pib_pc_1900_", p), n1900$pib_per_capita[n1900$geonombreFundar == p],
          "USD PPA 2011", p)
})
agregar("Siglo XIX", "pib_pc_1900_Mundo", pc(mundo20, 1900), "USD PPA 2011")

# ------------------------------------------------------------------------------
# 4. 1900-1975 (Maddison)
# ------------------------------------------------------------------------------
c00 <- read_csv(file.path(instub, "pib_per_capita_historico_cambio_1900.csv"), show_col_types = FALSE)
s <- function(p) c00 |> filter(geonombreFundar == p)
arg00 <- s("Argentina")

agregar("1900-1975", "veces_arg_1900_1975", pc(arg00, 1975) / pc(arg00, 1900), "veces")
periodos <- list(c(1900, 1975), c(1900, 1929), c(1929, 1975), c(1929, 1950), c(1950, 1975), c(1900, 1950), c(1950, 1970))
walk(periodos, function(p) {
  agregar("1900-1975", paste0("tasa_arg_", p[1], "_", p[2]),
          100 * tasa_anual(pc(arg00, p[1]), pc(arg00, p[2]), p[2] - p[1]), "% anual")
})
comparadores <- c("Mundo", "Europa Occidental", "Australia", "Estados Unidos", "Francia", "Alemania")
walk(comparadores, function(p) {
  d <- s(p)
  for (per in list(c(1900, 1950), c(1950, 1970))) {
    agregar("1900-1975", paste0("tasa_", p, "_", per[1], "_", per[2]),
            100 * tasa_anual(pc(d, per[1]), pc(d, per[2]), per[2] - per[1]), "% anual", p)
  }
})

# ------------------------------------------------------------------------------
# 5. Provincias (Aráoz et al., CEPAL, MECON, Fundación Norte y Sur)
# ------------------------------------------------------------------------------
pp  <- read_csv(file.path(instub, "provincia_pib_pc.csv"), show_col_types = FALSE)
vab <- read_csv(file.path(instub, "provincia_part_vab.csv"), show_col_types = FALSE)
rel <- read_csv(file.path(instub, "provincia_pib_pc_relativo.csv"), show_col_types = FALSE)
a1 <- max(pp$anio)
agregar("Provincias", "ultimo_anio_provincias", a1, "año")

nac <- pp |>
  inner_join(vab |> select(geocodigoFundar, anio, vab), by = c("geocodigoFundar", "anio")) |>
  mutate(pob = vab / pib_pc) |>
  group_by(anio) |>
  summarise(pib_pc = sum(vab) / sum(pob), .groups = "drop")
agregar("Provincias", "var_nacional_1895_ult", 100 * (nac$pib_pc[nac$anio == a1] / nac$pib_pc[nac$anio == 1895] - 1), "%")
agregar("Provincias", "veces_nacional_1895_ult", nac$pib_pc[nac$anio == a1] / nac$pib_pc[nac$anio == 1895], "veces")

prov <- pp |>
  filter(anio %in% c(1895, a1)) |>
  select(geonombreFundar, anio, pib_pc) |>
  pivot_wider(names_from = anio, values_from = pib_pc) |>
  rename(p0 = 2, p1 = 3) |>
  mutate(var = p1 / p0 - 1, puesto_1895 = rank(-p0))
var_nac <- nac$pib_pc[nac$anio == a1] / nac$pib_pc[nac$anio == 1895] - 1
agregar("Provincias", "n_prov_crecieron_mas_que_promedio", sum(prov$var > var_nac), "provincias", "de 24")
pwalk(prov, function(geonombreFundar, p0, p1, var, puesto_1895) {
  agregar("Provincias", paste0("var_1895_ult_", geonombreFundar), 100 * var, "%", geonombreFundar)
  agregar("Provincias", paste0("veces_1895_ult_", geonombreFundar), 1 + var, "veces", geonombreFundar)
  agregar("Provincias", paste0("puesto_pib_pc_1895_", geonombreFundar), puesto_1895, "puesto", geonombreFundar)
})

provs_rel <- c("CABA", "Buenos Aires", "Mendoza", "Santa Fe", "Córdoba", "Neuquén", "Formosa", "Tucumán")
rel |>
  filter(geonombreFundar %in% provs_rel, anio %in% c(1895, 1914, a1)) |>
  pwalk(function(geocodigoFundar, geonombreFundar, region_pbg, anio, pib_pc_relativo) {
    agregar("Provincias", paste0("rel_nac_", anio, "_", geonombreFundar), pib_pc_relativo,
            "media nacional = 100", geonombreFundar)
  })
agregar("Provincias", "rel_nac_prom_desde_1975_Buenos Aires",
        mean(rel$pib_pc_relativo[rel$geonombreFundar == "Buenos Aires" & rel$anio >= 1975]),
        "media nacional = 100", "promedio de los años con dato desde 1975")

# ------------------------------------------------------------------------------
# EXPORTAR
# ------------------------------------------------------------------------------
tabla_final <- bind_rows(cifras) |> mutate(valor = round(valor, 2))
write_csv(tabla_final, file.path(outstub, "cifras_newsletter_crecimiento.csv"))
print(tabla_final, n = Inf)
