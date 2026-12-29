
library(tidyverse)
library(terra)

# Directory 
#MainDir = "/sps/mnhn/croemer/data/ModPred/acticlass"
MainDir = "/home/charlotte/Documents/Donnees vigie-chiro/SDM/Thomas/Evaluation_VF/cartes_separees/acticlass/VC90_all_acticlass_None_season"

# Species List
Species_list = c("Pipnat", "Pipkuh", "Pippip", "Pippyg", "Minsch", "Nyclei", "Nycnoc", "Eptser", "Barbar", "Rhifer")

compare_maps <- function(file1, file2) {
  
  # Load rasters
  r1 <- rast(file1)
  r2 <- rast(file2)
  
  # Check geometry
  if (!compareGeom(r1, r2, stopOnError = FALSE)) {
    stop("Both rasters do not have the same geometry.")
  }
  
  # Extract cell values
  v1 <- values(r1, mat = FALSE)
  v2 <- values(r2, mat = FALSE)
  
  # Keep common valid cells
  valid <- is.finite(v1) & is.finite(v2)
  
  v1 <- v1[valid]
  v2 <- v2[valid]
  
  if (length(v1) < 2) {
    stop("Not enough valid common cells.")
  }
  
  # Schoener's D
  if (any(v1 < 0) || any(v2 < 0)) {
    stop("Schoener's index requires positive or null values.")
  }
  
  if (sum(v1) == 0 || sum(v2) == 0) {
    stop("Impossible to calculate Schoener D : sum is nul.")
  }
  
  p1 <- v1 / sum(v1)
  p2 <- v2 / sum(v2)
  
  schoener_D <- 1 - 0.5 * sum(abs(p1 - p2))
  
  # Spearman rank correlation
  spearman_rho <- cor(v1,  v2, method = "spearman")
  
  # Return results
  data.frame( n_cells = length(v1),  Schoener_D = schoener_D,  Spearman_rho = spearman_rho)
}

# For each species load maps and calculate correlation
for (i in 1:length(Species_list)) {
  Sp = Species_list[i]
  print(Sp)
  
  Pred0 = paste0(MainDir, "/RFspat_VC90_2026-07-17_noSpace_all_acticlass_None_", Sp, "_france_met_autumn_predictions.tif")
  Pred50 = paste0(MainDir, "/RFspat_VC90_2026-07-17_noSpace_all_acticlass_None_", Sp, "_france_met_spring_predictions.tif")
  Pred90 = paste0(MainDir, "/RFspat_VC90_2026-07-17_noSpace_all_acticlass_None_", Sp, "_france_met_summer_predictions.tif")
  PredW = paste0(MainDir, "/RFspat_VC90_2026-07-17_noSpace_all_acticlass_None_", Sp, "_france_met_autumn_predictions.tif")
  
  result0_50 <- compare_maps(Pred0, Pred50)
  result0_90 <- compare_maps(Pred0, Pred90)
  result0_W <- compare_maps(Pred0, PredW)
  result50_90 <- compare_maps(Pred50, Pred90)
  result50_W <- compare_maps(Pred50, PredW)
  result90_W <- compare_maps(Pred90, PredW)
  
  Results_Schoener = data.frame("A" = c("0", "50", "90", "W"), 
                                "50" = c(result0_50[[2]], 1, result50_90[[2]], result50_W[[2]]),
                                "90" = c(result0_90[[2]], result50_90[[2]], 1, result90_W[[2]]),
                                "W" = c(result0_W[[2]], result50_W[[2]], result90_W[[2]], 1))
  Results_Spearman = data.frame("A" = c("0", "50", "90", "W"), 
                                "50" = c(result0_50[[3]], 1, result50_90[[3]], result50_W[[3]]),
                                "90" = c(result0_90[[3]], result50_90[[3]], 1, result90_W[[3]]),
                                "W" = c(result0_W[[3]], result50_W[[3]], result90_W[[3]], 1))
  
  
}




