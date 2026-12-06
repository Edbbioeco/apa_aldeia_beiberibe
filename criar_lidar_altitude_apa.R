# Pacotes ----

library(sf)

library(tidyverse)

library(elevatr)

library(terra)

library(tidyterra)

# Shapefile da APA Beiberibe ----

## Importar ----

apa <- sf::st_read("./shapefiles/apa_aldeiabeberibe.shp")

## Visualizar ----

apa

ggplot() +
  geom_sf(data = apa, color = "black")

# Altitude ----

## Baixar dados de altitude ----

elev <- elevatr::get_aws_terrain(locations = apa,
                                 prj = apa |> sf::st_crs(),
                                 z = 14,
                                 clip = "locations") |>
  terra::mask(apa) |>
  terra::crop(apa)

## Visualizar  ----

elev

ggplot() +
  tidyterra::geom_spatraster(data = elev) +
  tidyterra::scale_fill_hypso_c(palette = "colombia_hypso",
                                direction = -1,
                                na.value = "transparent",
                                guide = guide_colourbar(
                                  title = "Green sd",
                                  title.vjust = 0.5,
                                  barheight = 20,
                                  barwidth = 2.5,
                                  frame.colour = "black"))
