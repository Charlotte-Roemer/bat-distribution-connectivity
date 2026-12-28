# Sort pairs of points and calculate path

source("../variables.R")
library(data.table)
library(tidyverse)
library(raster)
library(sf)
library(gdistance)
library(terra)

## Script is called with Rscript and options :
option_list <- list(
  optparse::make_option(c("-s", "--species"),
    type = "character", default = "Pippip",
    help = 'Set modelling species as a 6 character species code (e.g. "Pippip")'
  ),
  optparse::make_option(c("-r", "--region"),
    type = "character", default = "france_met",
    help = 'Set region of interest between "france_met" (default),
                        "europe", "idf", "french_neighbours'
  ),
  optparse::make_option(c("-t", "--threshold"),
    type = "character", default = "50",
    help = 'Set sorting threshold between values : "0", "50", "90" and "weighted'
  ),
  optparse::make_option(c("-v", "--variableselection"),
    type = "character", default = "None",
    help = 'Choose which variable selection you want to make between values : "None", "VSURF", "indisp", "PCA", "PCAdecomp".'
  ),
  optparse::make_option(c("-d", "--date"),
    type = "character",
    help = "Necessary : pass date when script is run with $(date +%Y-%m-%d)"
  ),
  optparse::make_option(c("--data_sel"),
    type = "character", default = "all",
    help = "Do you reduce data by the pixel (no = all, yes = median)"
  ),
  optparse::make_option(c("--acti"),
    type = "character", default = "nb_contacts",
    help = "Which value do you want to predict ? nbcontacts, acticlass"
  ),
  optparse::make_option(c("-p", "--period"),
    type = "character", default = "year",
    help = "Which activity are you modelling year, spring, summer or autumn"
  ),
  optparse::make_option(c("--theta"),
    type = "numeric", default = "15",
    help = "Which value for theta ? Between 0 and 20"
  ),
  optparse::make_option(c("--season"),
    type = "numeric", default = "spring",
    help = "Which season to process ? spring or autumn"
  )
)

N_paths <- 1 # number of pathways to calculate --> all paths do not suceed so choose much more than the target
set.seed(8)

# Parse options to opt object
opt_parser <- optparse::OptionParser(option_list = option_list)
opt <- optparse::parse_args(opt_parser)

# Load acoustic predictions
Name <- paste0("RFspat_VC", opt$threshold, "_", opt$date, ".*", "_noSpace_", opt$data_sel, "_", opt$acti, "_", opt$variableselection) # RFspat_VC90_2026-05-04_noSpace_all_acticlass_None
print(Name)
# Directory <- "/home/charlotte/Bureau/SDM/IDF_k4/Season/" # repertory with outputs from Predict_act
season_year <- ifelse(opt$period == "year", "year", "season")
Directory <- file.path(data_path, "ModPred", opt$acti, paste0("VC", opt$threshold, "_", opt$data_sel, "_", opt$acti, "_", opt$variableselection, "_", season_year))
print(Directory)
# NewDir = file.path(data_path, "Connectivity", Name)
NewDir <- file.path(paste0(data_path, "/Connectivity/", basename(Directory)))
dir.create(NewDir)

START <- Sys.time()

# Load files
print("Load files")
print(paste0("^", Name, ".*", opt$species, ".*", opt$region, ".*", "predictions\\.tif$"))
list_file <- list.files(Directory, recursive = TRUE, pattern = paste0("^", Name, ".*", opt$species, ".*", opt$region, ".*", "predictions\\.tif$"))
print(list_file)

ls2 <- paste(Directory, list_file, sep = "/")
print(ls2)
ld <- lapply(ls2, function(x) raster(x))

Sp <- opt$species
print(Sp)

# Define origin and goal data
if (Sp %in% c("Myoesc", "Myocap", "Myodas", "Myobec")) {
  dataa_ALLSPRING <- subset(ld, grepl(Sp, ld) & grepl("summer", ld))
  dataa_ALLSPRING[[1]][dataa_ALLSPRING[[1]] < 0] <- 0 # Make sure that negative values = 0
  s <- stack(ld)
  s[s < 0] <- 0.1 # Make sure that negative values = 0
} else {
  dataa_ALLSPRING <- subset(ld, grepl(Sp, ld) & grepl("spring", ld))
  dataa_ALLSPRING[[1]][dataa_ALLSPRING[[1]] < 0] <- 0 # Make sure that negative values = 0
  dataa_ALLSUMMER <- subset(ld, grepl(Sp, ld) & grepl("summer", ld))
  dataa_ALLSUMMER[[1]][dataa_ALLSUMMER[[1]] < 0] <- 0 # Make sure that negative values = 0
  dataa_ALLAUTUMN <- subset(ld, grepl(Sp, ld) & grepl("autumn", ld))
  dataa_ALLAUTUMN[[1]][dataa_ALLAUTUMN[[1]] < 0] <- 0 # Make sure that negative values = 0
  s <- stack(ld)
  if (dim(s)[3] != 3) {
    stop(paste0("error: there are ", dim(s)[3], " layers for ", Sp))
  }
  s[s < 0] <- 0.1 # Make sure that negative values = 0.1
}


print("Transition layer")

# Create transition layer by selecting the highest value of each pixel across the year
Raster_TRANSITION_YEAR <- max(s)

# Create transition layer
Raster_extent <- extent(Raster_TRANSITION_YEAR)
land_cost_sub_YEAR <- crop(Raster_TRANSITION_YEAR, Raster_extent)
land_cost_sub_YEAR_spat <- rast(land_cost_sub_YEAR)
crs(land_cost_sub_YEAR_spat) <- "EPSG:2154"

if (opt$region == "french_neighbours") {
  print("Merge with offshore layer")
  # Read offshore raster
  List_offshore <- list.files("/sps/mnhn/croemer/data/GIS/Offshore", pattern = ".tif$", full.names = T)
  offshore <- subset(List_offshore, grepl(Sp, List_offshore))
  offshore_raster <- rast(offshore)
  crs(offshore_raster) <- "EPSG:3035"
  print(summary(offshore_raster))

  # Align offshore raster according to transition layer
  offshore_align <- project(
    offshore_raster,
    land_cost_sub_YEAR_spat,
    method = "bilinear"
  )

  # Check alignment before fusion : if TRUE it's OK
  print("is alignment OK?")
  print(terra::compareGeom(land_cost_sub_YEAR_spat, offshore_align))

  # Fusion
  land_cost_sub_YEAR_offshore <- cover(land_cost_sub_YEAR_spat, offshore_align)
  Raster_TRANSITION_YEAR_wtNA <- land_cost_sub_YEAR_offshore
  Raster_TRANSITION_YEAR_wtNA[is.na(Raster_TRANSITION_YEAR_wtNA)] <- 0 # replace NA by 0 because passage function does not like NA
} else {
  Raster_TRANSITION_YEAR_wtNA <- land_cost_sub_YEAR_spat
  Raster_TRANSITION_YEAR_wtNA[is.na(Raster_TRANSITION_YEAR_wtNA)] <- 0 # replace NA by 0 because passage function does not like NA
}

# Keep the full conductance raster.
# The TransitionLayer will be created locally for each pair of patches.

# # Convert to transition object
# land_cost_sub_YEAR_final <- transition(raster(Raster_TRANSITION_YEAR_wtNA), transitionFunction = mean, 8)
# land_cost_sub_YEAR_final <- geoCorrection(land_cost_sub_YEAR_final, type = "r", scl = T) # "r" if we anticipate low theta values close to randomised shortest path method or "c" else

# print("Save transition object")
# # writeRaster(land_cost_sub_YEAR_offshore, paste0(NewDir, "/", Sp, "_", opt$region, "_Year_", "Transition", ".tif"), overwrite=TRUE)
# saveRDS(land_cost_sub_YEAR_final, paste0(NewDir, "/", Sp, "_", opt$region, "_Year_", "Transition", ".rds"))


# CONNECTIVITY ##################################################################################################

BaseDir <- paste0("VC", opt$threshold, "_", opt$data_sel, "_", opt$acti, "_", opt$variableselection, "_season")
Directory <- file.path(data_path, "Connectivity", BaseDir)

START <- Sys.time()

LongMigrant <- c("Nyclei", "Nycnoc", "Pipnat", "Nyclas", "Vesmur")

Table_Dist <- read_delim("/sps/mnhn/croemer/data/observations/donnees_vigie_chiro/Maximum_distance_seasonal_movements.csv")

Sp <- opt$species
print(Sp)

if(Sp == "Myobra2"){
  Sp_for_dist = "Myobra"
}else{
  Sp_for_dist = Sp
}

DistanceMaxSp <- Table_Dist$Dist_migration_max[which(Table_Dist$Species == Sp_for_dist)]

Season <- str_to_upper(opt$season)
cat(Sp, Season, "\n")

# -------- Select layer for season --------
if(opt$season == "spring") {
  Act_layer = dataa_ALLSPRING[[1]]
}else if(opt$season == "summer"){
  Act_layer = dataa_ALLSUMMER[[1]]
}else if(opt$season == "autumn"){
  Act_layer = dataa_ALLAUTUMN[[1]]
}else{
  stop("erreur : wrong season selected")
}

print(class(Act_layer))

Act_layer_df <- raster::as.data.frame(Act_layer, xy = TRUE, na.rm = TRUE)

# -------- Tries to calculate paths for N_paths attempts --------

for (k in 1:N_paths) {
  print(k)

  repeat {
    cat("NEW TRY\n")

    # # -------- Draw random points --------

    # # idx_origin <- sample.int(nrow(Act_layer), 1)
    # # idx_goal <- sample.int(nrow(Act_layer), 1)
 
    # # origin_xy <- Act_layer[idx_origin, ]
    # # goal_xy <- Act_layer[idx_goal, ]

    # # Sample origin ang goal randomly with weight on activity
    # idx_origin = Act_layer_df[sample(nrow(Act_layer_df), size = 1,  prob = Act_layer_df[[3]]), ]
    # idx_goal = Act_layer_df[sample(nrow(Act_layer_df), size = 1,  prob = Act_layer_df[[3]]), ]

    # origin_xy =  data.frame(x = idx_origin$x, y = idx_origin$y)
    # goal_xy = data.frame(x = idx_goal$x, y = idx_goal$y)

    # print(origin_xy)
    # print(goal_xy)

    # #Coord_tab <- as.data.frame(rbind(origin_xy, goal_xy))

    # pt_Origin <- SpatialPoints(origin_xy, proj4string = CRS("EPSG:2154")) # get xy for each point
    # pt_Goal <- SpatialPoints(goal_xy, proj4string = CRS("EPSG:2154")) # get xy for each point

    # # Plot
    # plot(Act_layer)
    # plot(pt_Origin, add = T, col="white")
    # plot(pt_Goal, add = T, col="white")


    # # -------- Check max distance --------

    # x_vecteur <- as.numeric(goal_xy[1] - origin_xy[1])
    # y_vecteur <- as.numeric(goal_xy[2] - origin_xy[2])

    # if (x_vecteur == 0 || y_vecteur == 0) {
    #   print("Origin and goal are probably the same point")
    #   next
    # }

    # Distance <- sqrt(x_vecteur^2 + y_vecteur^2) / 1000

    # if (Distance >= DistanceMaxSp) {
    #   print("Distance between points is too big:")
    #   print(paste0("Distance = ", Distance))
    #   print(paste0("While maximum distance = ", DistanceMaxSp))
    #   next
    # }

    # # -------- Check orientation + distance --------

    # # Calculate direction angle of vector between origin and goal
    # # atan2() returns an angle in radians acounting for x and y signs

    # orientation <- atan2(x_vecteur, y_vecteur) * 180 / pi

    # # Convert angle in degrees between 0 and 360
    # # atan2() can return negative values (-180 to +180)
    # # we thus add 360 and apply modulo 360
    # # examples :
    # #   -45  becomes 315
    # #   270  stays 270

    # orientation <- (orientation + 360) %% 360

    # # Change angle so that in Spring, North-East = 0
    # if (Season == "SPRING") {
    #   orientation2 <-
    #     ifelse(
    #       orientation > 45,
    #       orientation - 45,
    #       -orientation - 45 + 360
    #     )
    # }

    # # Change angle so that in Autumn, South-West = 0
    # if (Season == "AUTUMN") {
    #   orientation2 <-
    #     ifelse(
    #       orientation > 225,
    #       orientation - 225,
    #       -orientation - 225 + 360
    #     )
    # }

    # orientation3 <-
    #   ifelse(
    #     orientation2 < 180,
    #     orientation2,
    #     -orientation2 + 360
    #   )

    # Tolerance <- 6.6

    # if (orientation3 > 90) {
    #   AngleDist <- log10(orientation2^2 * Distance + 1)

    #   if (AngleDist >= Tolerance && (Sp %in% LongMigrant)) {
    #     print("Long distant migrant : wrong direction and long distance:")
    #     print(paste0("Orientation = ", orientation3))
    #     print(paste0("Distance = ", Distance))
    #     next
    #   }
    # }

############ TEST ###############

origin_xy <- data.frame(
  x = 704061.15,
  y = 7059136.59
)

goal_xy <- data.frame(
  x = 652468.81,
  y = 6862062.66
)

pt_Origin <- SpatialPoints(
  origin_xy,
  proj4string = CRS("EPSG:2154")
)

pt_Goal <- SpatialPoints(
  goal_xy,
  proj4string = CRS("EPSG:2154")
)

x_vecteur <- as.numeric(goal_xy[1] - origin_xy[1])
y_vecteur <- as.numeric(goal_xy[2] - origin_xy[2])
Distance <- sqrt(x_vecteur^2 + y_vecteur^2) / 1000

############ TEST ###############

    # -------- Define spatial margin --------

    # Marign = 25% of origin-goal distance
    margin <- Distance * 1000 * 0.25

    # Calculate bounding box around origin and goal
    xmin <- min(origin_xy$x, goal_xy$x) - margin
    xmax <- max(origin_xy$x, goal_xy$x) + margin
    ymin <- min(origin_xy$y, goal_xy$y) - margin
    ymax <- max(origin_xy$y, goal_xy$y) + margin

    # Define local extent
    local_extent <- raster::extent(xmin, xmax, ymin, ymax)

    # -------- Create transition layer --------

    # Crop conductance raster to local extent
    #Raster_TRANSITION_LOCAL <- crop(Raster_TRANSITION_YEAR_wtNA, local_extent) REMETTRE CA !!!!!!!!!!!!!!
    Raster_TRANSITION_LOCAL <- Raster_TRANSITION_YEAR_wtNA

    # Convert to RasterLayer
    Raster_TRANSITION_LOCAL_raster <- raster(Raster_TRANSITION_LOCAL)

    # Create local transition layer
    land_cost_LOCAL <- transition(Raster_TRANSITION_LOCAL_raster, transitionFunction = mean, directions = 8)

    # Apply geometric correction
    land_cost_LOCAL <- geoCorrection(land_cost_LOCAL, type = "r", scl = TRUE)

    print(terra::ext(Raster_TRANSITION_LOCAL))
    print(terra::res(Raster_TRANSITION_LOCAL))
    print(dim(Raster_TRANSITION_LOCAL))
    print(cellFromXY(Raster_TRANSITION_LOCAL_raster, origin_xy))
    print(cellFromXY(Raster_TRANSITION_LOCAL_raster, goal_xy))

    # -------- Calculate path --------

    pasT <- passage(
      land_cost_LOCAL,
      pt_Origin,
      pt_Goal,
      theta = opt$theta
    )

    # pasT <- passage(
    #   land_cost_sub_YEAR_final,
    #   pt_Origin,
    #   pt_Goal,
    #   theta = opt$theta
    # )

    # Save result
    print("maximum value in result:")
    print(cellStats(pasT, max))
    if (cellStats(pasT, max) > 0) { # only if the raster contains some value (passage sometimes produces empty rasters...)
      UniqueName <- paste0(format(Sys.Date(), "%Y%m%d"), "_", Sys.getpid(), "_", k, "_", sample.int(1e9, 1))
      writeRaster(pasT, paste0(Directory, "/", Sp, "_", opt$region, "_", opt$theta, "_", Season, "_", UniqueName, ".tif"), overwrite = TRUE)
      #write_csv(Coord_tab, paste0(Directory, "/", Sp, "_", opt$region, "_", opt$theta, "_", Season, "_", UniqueName, ".csv"))
    }

    break
  }

  NULL
}


END <- Sys.time()
TIMEDIFF <- END - START
print(TIMEDIFF)

print(paste0("Connectivity done for ", Sp))
