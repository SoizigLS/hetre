# x = sample_file_latin
# y = dd_long
# z = dd_lat

map_coord <- function(x, y, z) {
  ggplot2::ggplot() +
    ggplot2::geom_point(
      data = x,
      ggplot2::aes(
        x = {{ y }},
        y = {{ z }},
        colour = species
      ),
      size = 1
    ) +
    ggplot2::coord_sf() +
    ggplot2::theme_minimal() +
    ggplot2::labs(
      title = "Répartition des espèces en Nouvelle-Aquitaine",
      x = "Longitude",
      y = "Latitude",
      colour = "Espèces"
    )
}
