# Paleta Fundar/Argendata extendida
fundar_colors <- c(
  # Originales
  rosa_palido    = "#ffc2c0",
  rosa_medio     = "#f7afb3",
  coral          = "#d15573",
  celeste        = "#9cccd8",
  azul           = "#6c9ed0",
  # Anchors (oscuros, para destacar)
  azul_oscuro    = "#3d6b9e",
  borgoña        = "#8a3a52",
  # Puentes (violetas, conectan rosa y azul)
  lila           = "#b89bc7",
  violeta        = "#9275a8",
  # Neutros y cálidos
  gris_azulado   = "#8a9aab",
  verde_agua     = "#7ab8ae",
  durazno        = "#f5b88c",
  mostaza        = "#e8c468"
)

# Función para extraer n colores o por nombre
fundar_pal <- function(...) {
  cols <- c(...)
  if (length(cols) == 0) return(fundar_colors)
  if (is.numeric(cols)) return(unname(fundar_colors[cols]))
  unname(fundar_colors[cols])
}

# Scales para ggplot — asignan colores a los levels en el orden en que aparecen
scale_fill_fundar <- function(..., palette = NULL) {
  vals <- if (is.null(palette)) unname(fundar_colors) else fundar_pal(palette)
  ggplot2::scale_fill_manual(values = vals, ...)
}

scale_color_fundar <- function(..., palette = NULL) {
  vals <- if (is.null(palette)) unname(fundar_colors) else fundar_pal(palette)
  ggplot2::scale_color_manual(values = vals, ...)
}
scale_colour_fundar <- scale_color_fundar

# Ejemplos de uso 

# # Toma colores en orden, sin tener que nombrarlos
# ggplot(df, aes(x, y, fill = grupo)) +
#   geom_col() +
#   scale_fill_fundar()
# 
# # Eligiendo colores específicos (por nombre o por índice)
# scale_fill_fundar(palette = c("coral", "azul", "verde_agua"))
# scale_fill_fundar(palette = 1:4)
# 
# # Y si querés mapear explícitamente labels concretos, seguís pudiendo:
# scale_fill_manual(values = c(
#   "Software"  = fundar_pal("rosa_palido"),
#   "I+D"       = fundar_pal("celeste"),
#   "Ss. arq."  = fundar_pal("coral")
# ))