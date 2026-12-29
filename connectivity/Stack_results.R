
options(error = function() {
  traceback(20)
  q(save = "no", status = 1)
})

# Stack multiple rasters and writer raster

library(raster)
library(tidyverse)
source("../variables.R")

option_list <- list(
  optparse::make_option(c("-t", "--threshold"),
    type = "character", default = "50",
    help = 'Choose sorting threshold between values : "0", "50", "90" and "weighted'
  ),
  optparse::make_option(c("-s", "--species"),
    type = "character", default = "Minsch",
    help = "Choose for which species you want to make predictions"
  ),
  optparse::make_option(c("-r", "--region"),
    type = "character", default = "france_met",
    help = "Which area do you want to predict on ?"
  )
)

# Parse options to opt object
opt_parser <- optparse::OptionParser(option_list = option_list)
opt <- optparse::parse_args(opt_parser)

Threshold = opt$threshold
Sp = opt$species
ListTimes = c("AUTUMN")
#ListTimes = c("SPRING", "AUTUMN")

print(Sp)

output_dir = paste0("/sps/mnhn/croemer/data/Connectivity/VC", Threshold, "_all_acticlass_None_season/", Sp, "/")

START = Sys.time()

# for (k in 1:length(ListTimes)){
#   print(ListTimes[k])

#   season = ListTimes[k]

#   files <- list.files(path=output_dir,
#                       pattern=paste0(Sp, ".*", opt$region, ".*", season, ".*", ".tif"), 
#                       all.files=FALSE, full.names=TRUE,recursive=F)
#   print(paste0(length(files), " files found"))
#   files2 = files[1:1000]
#   files2 = files2[!is.na(files2)]
#   print(paste0(length(files2), " files selected"))
    
#   s <- stack(files2) # stack rasters
#   i <- (maxValue(s))>0 # select only rasters that succeeded (contain values > 0)
#   s_no_0 = s[[which(i)]]
    
#   rs1 <- calc(s_no_0, sum) # sum all rasters
    
#   # Save
#   dir.create(paste0(output_dir, "Stacked/"))
#   writeRaster(rs1, paste0(output_dir, "Stacked/", 
#                           paste0(Sp, "_", opt$region, "_", ListTimes[k]), "_TOTAL_n", 
#                           dim(s_no_0)[3],  ".tif"), overwrite = T)
    
#   #plot(rs1)
# }


# Paramètres
n_max <- 1500
increment <- 100
n_sample <- 100000
top_prop <- 0.05

# Dossier de sortie
dir.create(paste0(output_dir, "Stacked/"),  showWarnings = FALSE,  recursive = TRUE)

# Fonction de calcul des trois indicateurs
calc_metrics <- function(previous_values, current_values, n, top_prop) {

  # 1. Corrélation spatiale
  correlation <- cor(previous_values,  current_values,  use = "complete.obs")

  # 2. Variation relative L1
  variation_L1 <- sum(abs(current_values - previous_values),  na.rm = TRUE) / sum(abs(previous_values), na.rm = TRUE)

  # 3. Jaccard des zones de forte connectivité
  positive_previous <- previous_values[
    is.finite(previous_values) & previous_values > 0
  ]

  positive_current <- current_values[
    is.finite(current_values) & current_values > 0
  ]

  if (length(positive_previous) > 0 &&
      length(positive_current) > 0) {

    threshold_previous <- quantile(positive_previous,  probs = 1 - top_prop,  na.rm = TRUE)

    threshold_current <- quantile(positive_current, probs = 1 - top_prop, na.rm = TRUE)

    zone_previous <- is.finite(previous_values) &
      previous_values >= threshold_previous &
      previous_values > 0

    zone_current <- is.finite(current_values) &
      current_values >= threshold_current &
      current_values > 0

    jaccard <- sum(zone_previous & zone_current) / sum(zone_previous | zone_current)

  } else {
    jaccard <- NA_real_
  }

  data.frame(n = n,
    correlation = correlation,
    variation_L1 = variation_L1,
    jaccard = jaccard)
}

# Boucle sur les saisons
for (k in seq_along(ListTimes)) {

  season <- ListTimes[k]
  print(season)

  # --------------------------------------------------
  # 1. Sélection des fichiers
  # --------------------------------------------------

  files <- list.files(path = output_dir, pattern = paste0(Sp, ".*", opt$region, ".*", season, ".*\\.tif$"),
    all.files = FALSE, full.names = TRUE, recursive = FALSE)

  print(paste(length(files), "files found"))

  files <- head(files, n_max)

  print(paste(length(files), "files selected"))

  if (length(files) == 0) next

  # --------------------------------------------------
  # 2. Construction du template à partir des TIFF
  # --------------------------------------------------

  # Informations géographiques des TIFF, sans charger toutes les valeurs
  rasters <- lapply(files, raster::raster)

  # Raster de référence
  ref <- rasters[[1]]

  # Vérifier CRS, résolution et alignement
  for (r in rasters[-1]) {
    raster::compareRaster(
      ref, r,
      extent = FALSE,
      rowcol = FALSE,
      crs = TRUE,
      res = TRUE,
     orig = TRUE,
      stopiffalse = TRUE
   )
  }

  # Emprise englobant tous les TIFF
  xmin <- min(sapply(rasters, raster::xmin))
  xmax <- max(sapply(rasters, raster::xmax))
  ymin <- min(sapply(rasters, raster::ymin))
  ymax <- max(sapply(rasters, raster::ymax))

  aligned_extent <- raster::alignExtent(
    raster::extent(xmin, xmax, ymin, ymax),
    ref,
    snap = "out"
  )

  template <- raster::raster(
    aligned_extent,
    resolution = raster::res(ref),
    crs = raster::crs(ref)
  )

  print(paste("Template dimensions:", raster::nrow(template), "rows x", raster::ncol(template), "columns"))

  # --------------------------------------------------
  # 4. Initialisation de la carte cumulative
  # --------------------------------------------------

  sum_r <- raster::raster(template)
  raster::values(sum_r) <- 0

  n_valid <- 0

  previous_values <- NULL
  metrics <- data.frame()

  # --------------------------------------------------
  # 5. Accumulation progressive des chemins
  # --------------------------------------------------

  for (i in seq_along(files)) {

    # Lire le TIFF courant
    r <- raster::raster(files[i])

    # Vérifier qu'il contient des valeurs positives
    raster_max <- raster::cellStats(r, max, na.rm = TRUE)

     if (is.na(raster_max) || raster_max <= 0) next

     # Étendre le raster local à la grille commune
     r_full <- raster::extend(r, template)

     # Remplacer les NA par zéro
     r_full <- raster::calc(
      r_full,
      fun = function(x) {
       x[is.na(x)] <- 0
     x
       }
    )

     # Ajouter ce chemin à la carte cumulative
     sum_r <- sum_r + r_full
     n_valid <- n_valid + 1

   # ------------------------------------------------
   # 6. Calcul des indicateurs à chaque palier
   # ------------------------------------------------

    if (n_valid %% increment == 0) {

      mean_r <- sum_r / n_valid

      current_values <- raster::getValues(mean_r)

      if (!is.null(previous_values)) {

        new_metrics <- calc_metrics(
          previous_values,
          current_values,
          n_valid,
          top_prop
        )

        metrics <- rbind(metrics, new_metrics)

        print(new_metrics)
      }

      previous_values <- current_values
    }

    if (i %% 50 == 0) {
      print(paste(i, "files processed;",  n_valid, "valid paths"))
    }
  }


  # --------------------------------------------------
  # 7. Sauvegarde de la carte cumulative
  # --------------------------------------------------

  writeRaster(sum_r, paste0(output_dir, "Stacked/", Sp, "_", opt$region, "_", season, "_TOTAL_n", n_valid, ".tif" ), 
  overwrite = TRUE)


  # --------------------------------------------------
  # 8. Sauvegarde des indicateurs
  # --------------------------------------------------

  write.csv(metrics, paste0(output_dir, "Stacked/", Sp, "_", opt$region, "_", season, "_accumulation_metrics.csv"),
    row.names = FALSE)


  # --------------------------------------------------
  # 9. Tracé des trois courbes
  # --------------------------------------------------

  if (nrow(metrics) > 0) {

    png(paste0(output_dir, "Stacked/", Sp, "_", opt$region, "_", season, "_accumulation_curves.png"),
      width = 1200,  height = 1000, res = 120)

    par(mfrow = c(3, 1), mar = c(4, 5, 2, 2))

    # Corrélation
    plot(metrics$n, metrics$correlation, type = "b",  pch = 16,
      ylim = c(0, 1), xlab = "Nombre de chemins", ylab = "Corrélation",  main = "Stabilité spatiale : corrélation")

    # Variation L1
    plot(metrics$n, metrics$variation_L1, type = "b", pch = 16,
      xlab = "Nombre de chemins", ylab = "Variation relative L1", main = "Variation entre cartes cumulées")

    # Jaccard
    plot(metrics$n, metrics$jaccard, type = "b", pch = 16,
      ylim = c(0, 1), xlab = "Nombre de chemins", ylab = "Indice de Jaccard", main = "Stabilité des zones de forte connectivité"
    )

    dev.off()
  }
}


END=Sys.time()
TIMEDIFF=END-START
TIMEDIFF