
library(raster)
library(sf)
library(tidyverse)
library(viridis)
library(terra)
library(tidyterra)
library(scales)
library(patchwork)

ThresholdSort="90"
# DateModel="2026-12-10" #date of prediction (exactly same writing as the folder name)
# CoordType = "None" # Spatial proxies in predictors: "LongLat" = X + Y ; "EDF" = X + Y + Euclidian Distance Fields ;  "noCoord" = no coordinates
Region = "france_met"

arg <- "/home/charlotte/Documents/SIG/Delimitations_pays/France.shp" # french contour
arg[2] <- "/home/charlotte/Documents/Donnees vigie-chiro/SpeciesList.csv" # species list
arg[3] <- paste0("/home/charlotte/Documents/Donnees vigie-chiro/SDM/Thomas/Evaluation_VF/cartes_separees") # repertory with outputs from Predict_act
#out_dir <- paste0("/home/charlotte/Documents/Donnees vigie-chiro/SDM/Thomas/Evaluation_VF/Maps") #repertory for png
out_dir <- paste0("/home/charlotte/Documents/Publications/Method distribution maps from automatic acoustic ID/Maps") #repertory for png

# r Function to plot
season_plot <- function(r, season_label, max_val) {
    ggplot() +
      geom_spatraster(data = r) +
      scale_fill_viridis_c(option = "A",
                           limits = c(min_val, max_val), #By default, any values outside the limits specified are replaced with NA.
                           oob = squish, #replaces out of bounds values with the nearest limit (ie. negative becomes 0, and >max_val becomes max_val)
                           na.value = "transparent",
                           breaks = c(min_val, max_val),
                           labels = c("No activity", "High activity"),
                           name = NULL ) +
      ggtitle(paste0(season_label)) +
      theme_void(base_size = 20, paper = "white")
}


# Load french contour
france <- read_sf(arg[1])
france_f <- france %>% 
  filter(as.numeric(INSEE_REG)>6) %>% # use only metropolitan France regions
  dplyr::summarise() %>%  # merge all region polygons to obtain the contour of France
  st_transform(2154)

#Load species list
sp_list <- read_delim(arg[2], delim=";")

# Load predictions
list_file <- list.files(arg[3],recursive=TRUE,pattern=".tif")
ls2 = paste(paste0(arg[3],"/",list_file, sep=""))
list_species = unique(str_replace(ls2, "^[^_]+_[^_]+_[^_]+_[^_]+_[^_]+_[^_]+_[^_]+_[^_]+_[^_]+_[^_]+_[^_]+_[^_]+_[^_]+_([^_]+)_.*", "\\1"))
list_seasons = unique(str_replace(ls2, "^[^_]+_[^_]+_[^_]+_[^_]+_[^_]+_[^_]+_[^_]+_[^_]+_[^_]+_[^_]+_[^_]+_[^_]+_[^_]+_[^_]+_[^_]+_[^_]+_([^_]+)_.*", "\\1"))
list_models = unique(str_extract(ls2, "[^/]+(?=/[^/]+\\.tif$)"))

print(list_species)
print(list_seasons)
print(list_models)

# list_species = c("Pipnat", "Pipkuh", "Pippip", "Pippyg", "Minsch", "Nyclei", "Nycnoc", "Eptser", "Barbar", "Rhifer")
# list_models = c("VC90_all_acticlass_None_season")

for (i in 1:length(list_species)) { # For each species
  
  Sp = list_species[i]
  print(Sp)
  
  for (j in 1:length(list_models)){ # for each model
    
    mod = list_models[j]
    print(mod)
    
    dataa = subset(ls2, grepl(Sp, ls2) & grepl(mod, ls2))
    rasters = lapply(dataa, rast)
    rasters = rast(rasters)
    names(rasters) = dataa
    
    # # If continuous response, apply log-transformation
    # if(grepl("nbcontacts", mod)) {
    #   rasters = log10(rasters)
    # }
    
    # If classes for response, apply log-transformation
    if(grepl("acticlass", mod)) {
      rasters = exp(rasters-1)
    }

    # Plot info
    full_latin_name <- subset(sp_list, sp_list$Nesp==Sp)$'Scientific name'
    
    #Get the min and max value at quantile 98 among the seasons
    max_val <- max(sapply(rasters, function(r) {
      q <- global(r, fun = quantile, probs = 0.98, na.rm = TRUE)
      as.numeric(q[1,1])
    }))
    min_val <- min(sapply(rasters, function(r) {
      q <- global(r, fun = min, na.rm = TRUE)
      as.numeric(q[1,1])
    }))
    
    #Label for each map
    labels <- c(spring="Spring", summer="Summer", autumn="Autumn")
    
    #Order of plots
    s_order <- c("spring", "summer", "autumn")
    
    #Run plots
    plots <- list()
    
    for (s in s_order) {#For every season
      for (n in 1:length(names(rasters))){
        if (grepl(s, names(rasters[[n]]))) {
          plots[[s]] <- season_plot(rasters[[n]], labels[s], max_val)
        }
      }
    }
    
    if (length(plots) > 0) { #Patch every available season in one figure
      p_serie <- wrap_plots(plots) +
        plot_annotation(title = full_latin_name,
                        theme = theme(plot.title = element_text(size = 30, face = "italic"))) +
        theme(legend.position = "right") +
        plot_layout(guides = 'collect')
      
      #Save figure
      ggsave(paste0(out_dir,"/", mod, "_", Sp, "_", Region, ".png"),
             plot = p_serie,
             height = 2400,
             width = 8400,
             units = "px")
    }
  }
}


