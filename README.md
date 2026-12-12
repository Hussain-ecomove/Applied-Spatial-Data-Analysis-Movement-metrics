# Applied Spatial Data Analysis: Movement metrics

R lab code from **ENST689Q: Applied Spatial Data Analysis for Environmental Science and Technology**, Department of Environmental Science & Technology, University of Maryland (Spring 2025).

Instructor: **Zehidul Hussain, PhD** · [Website](https://hussain-ecomove.github.io) · [Google Scholar](https://scholar.google.ca/citations?user=jy37tM4AAAAJ&hl=en)

Introduction to spatial data and animal movement metrics in R, mostly with GPS-collared white-tailed deer.

## Scripts

| Script | What it covers |
|---|---|
| `Intro_spatial_objects_sf_terra.R` | Points, lines, polygons and rasters with **sf** and **terra**; spatial joins, buffers, CRS, Gaussian random fields |
| `Introduction_to_movement_characteristics.R` | Data cleaning, **amt** tracks, step lengths, turn angles, net squared displacement (fisher example data) |
| `Movement_characteristics_deer_example.R` | The same workflow on deer GPS data: time of day, step length per hour, seasonal movement |

## Data

Course datasets (deer GPS tracks and raster layers) are not included. Set the working directory in each script (`setwd()`) to your own data folder. The fisher example uses data bundled with the **amt** package.

## Main packages

`sf`, `terra`, `tidyterra`, `amt`, `dplyr`, `ggplot2`, `mapview`

## Related modules

- [Home range](https://github.com/Hussain-ecomove/Applied-Spatial-Data-Analysis-Home-range)
- [Habitat selection](https://github.com/Hussain-ecomove/Applied-Spatial-Data-Analysis-Habitat-selection)
