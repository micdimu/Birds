library(rgbif)
library(tidyverse)
library(sf)
library(rnaturalearth)
library(patchwork)


clean_birds <- readRDS("input/celan_morpho.RDS")

sel_species <- clean_birds |> 
        filter(species.name.birdlife == "Regulus ignicapilla")

taxon <- sel_species |> 
        pull(species.name.birdlife) |> 
        unique() |> 
        name_backbone()

# scarico le occorrenze da gbif

occ <- occ_search(
        taxonKey = taxon$usageKey,
        hasCoordinate = TRUE,
        limit = 1000
)


# trasformo in vettoriale dopo aver selezionato solo le occorrenze "corrette"

occ_sf <- occ$data |>
        filter(
                !is.na(decimalLongitude),
                !is.na(decimalLatitude),
                decimalLatitude != 0,
                decimalLongitude != 0
        ) |>
        distinct(decimalLongitude, decimalLatitude, .keep_all = TRUE) |> 
        st_as_sf(coords = c("decimalLongitude", "decimalLatitude"),
                crs = 4326
        )
        

# 4) Basi cartografiche
world <- ne_countries(scale = "medium", returnclass = "sf")

zoom_c <- world |>
        filter(admin == "Italy")

Europe <- world |>
        filter(continent == "Europe")

bb <- occ_sf |> 
        st_bbox() |> 
        st_as_sfc() |> 
        st_buffer(100000) |> 
        st_bbox()
        

# Mappa generale Europa
map_europe <- ggplot() +
        geom_sf(data = Europe, fill = "grey95", color = "red", linewidth = 0.2) +
        geom_sf(data = occ_sf, alpha = 0.35, size = 0.7) +
        coord_sf(
                xlim = c(bb["xmin"], bb["xmax"]),
                ylim = c(bb["ymin"], bb["ymax"])
        ) +
        theme_minimal() +
        labs(
                title = "Regulus ignicapilla - GBIF occurrences",
                subtitle = "European context",
                x = NULL,
                y = NULL
        )


map_europe


#  Zoom in

bb_n <- zoom_c |> 
        st_buffer(100) |> 
        st_bbox()

occ_zoom <- occ_sf |> 
        st_filter(zoom_c, .predicate = st_within)

map_zoom <- ggplot() +
        geom_sf(data = zoom_c, fill = "grey95", color = "grey40", linewidth = 0.3) +
        geom_sf(data = occ_zoom, alpha = 0.45, size = 0.8) +
        coord_sf(
                xlim = c(bb_n["xmin"], bb_n["xmax"]),
                ylim = c(bb_n["ymin"], bb_n["ymax"])
        ) +
        theme_minimal()+
        labs(
                subtitle = "National context",
                x = NULL,
                y = NULL
        )

map_zoom


maps_ez <- map_europe + map_zoom

if(!dir.exists("Output/Figure")){
        dir.create("Output/Figure", recursive = TRUE)
}

ggsave(filename = "Output/Figure/Figure_01.jpeg", plot = maps_ez,width = 130, height = 60, units = "mm")


saveRDS(maps_ez, "Output/figure_01.rds")
