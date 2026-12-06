# Pacotes ----

library(sf)

library(tidyverse)

library(elevatr)

library(terra)

library(tidyterra)

library(lidR)

library(viridis)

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

# Modelo 3D de Altitude ----

## Criar modelo 3D ----

las_apa <- elev |>
  terra::project(y = "EPSG:31985",
                 method = "bilinear",
                 res = 7.5) |>
  terra::as.data.frame(xy = TRUE, na.rm = TRUE) |>
  dplyr::rename(z = 3) |>
  dplyr::mutate(Classification = 2L,
                ReturnNumber = 1L,
                NumberOfReturns = 1L) |>
  lidR::LAS(crs = sf::st_crs(31985))

## Visualizar ----

las_apa |>
  lidR::plot(color = "Z",
             pal = viridis::viridis(n = 100))

## Visualizar com escala ----

las_apa |>
  lidR::payload() |>
  dplyr::mutate(Z = Z * 10) |>
  lidR::LAS(crs = sf::st_crs(31985)) |>
  lidR::plot(color = "Z",
             pal = viridis::viridis(n = 100))

## Exportar LAs ----

las_apa |>
  lidR::writeLAS("las_apa.las")
