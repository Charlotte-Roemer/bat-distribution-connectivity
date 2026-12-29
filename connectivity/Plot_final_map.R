
library(tidyverse)
library(sf)
library(terra)
library(viridis)
library(maps)

Sp = "Pipnat"
Season = "AUTUMN"
Region = "france_met"

Folder = "/home/charlotte/Bureau/"

# Load connectivity
Connectivity = rast(list.files(Folder, pattern=paste0(".*", Sp, "_", Region, "_", Season, ".*.tif"),
                                      full.names = T))
# Add CRS information to paths
crs(Connectivity) <- st_crs(2154)$wkt # a WKT string

# Function to make paths more visible
#fonction saturante : 1−e−x/λ
# Elle présente plusieurs avantages :
#les faibles valeurs sont fortement étalées ;
#les très fortes valeurs sont comprimées ;
#toutes les valeurs restent comprises entre 0 et 1 ;
#les patches peuvent naturellement être fixés à 1.
# elle produit un indice de connectivité borné entre 0 et 1, où les patches correspondent naturellement au maximum de connectivité.
lambda <- quantile(values(Connectivity), 0.98, na.rm = TRUE)
corridors2 <- 1 - exp(-Connectivity / lambda)

# Save PNG plot
{
  # countries <- c(
  #   "Andorra", "Portugal", "Spain", "France", "Switzerland", "Germany",
  #   "Belgium", "UK", "Netherlands", "Monaco", "Luxembourg", "Italy"
  # )
  countries <- c(
    "France"
  )
  
  Europe <- map_data("world", region = countries)
  Europe_sf = st_as_sf(
    Europe, coords = c("long", "lat"), crs=4326, remove=FALSE)  %>%
    group_by(group) %>%
    summarise(geometry = st_combine(geometry)) %>%
    st_cast("POLYGON") %>% 
    st_transform("+proj=merc +lon_0=0 +k=1 +x_0=0 +y_0=0 +ellps=WGS84 +datum=WGS84 +units=m +no_defs") %>% 
    st_transform(2154)
  
  Connectivity_masked = mask(corridors2, Europe_sf)
  
  Saison = ifelse(Season == "SPRING", "Spring", "Autumn")
  
  png(filename=paste0("/home/charlotte/Documents/Donnees vigie-chiro/Connectivity_maps/", 
                      Sp, "_", Season, "_", Region, ".png"),width=1600,height=1000,res=300)
  plot1 = ggplot() +
    tidyterra::geom_spatraster(data = Connectivity_masked) +
    theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
          panel.background = element_blank(), axis.line = element_blank(),
          axis.title.x = element_blank(), axis.title.y = element_blank()) +
    scale_fill_viridis_c(option = "D",
                         trans = scales::pseudo_log_trans(base = 10),
                         na.value=NA,
                         name = "Index of connectivity") +
    ggtitle(Saison) +
    coord_sf()
  
  print(plot1)
  dev.off()
}



