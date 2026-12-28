
library(tidyverse)

ModelDir = "/home/charlotte/Documents/Donnees vigie-chiro/SDM/Thomas/Evaluation_VF/cartes_separees"
Region = "france_met"
Tri = 90

# Load evaluation tables
List_tables <- fs::dir_ls(ModelDir, regexp=".csv", recurse = TRUE)
Concatenation <- read_csv(List_tables, id="path") %>% 
  mutate(Species = gsub(".*\\_(.*)\\..*", "\\1", path)) %>% 
  select(-"...1", -impfeat) %>% 
  as.data.frame()

# Extract model specs and keep only species for paper and only >90%
Concatenation2 <- Concatenation %>%
  mutate(dossier = str_extract(path, "[^/]+(?=/[^/]+\\.csv$)")) %>%
  mutate(Model = dossier) %>% 
  separate(dossier, into = c("Sorting", "Sampling", "Response", "Variable_sel", "Season"),  sep = "_") %>% 
  filter(Species %in% c("Pipnat", "Pipkuh", "Pippip", "Pippyg", "Minsch", "Nyclei", "Nycnoc", "Eptser", "Barbar", "Rhifer")) %>% 
  filter(Sorting == "VC90") %>% 
  mutate(Sorting = str_remove(Sorting, "VC"))

Concatenation2$Season = ifelse(grepl("summer", Concatenation2$path), "summer", Concatenation2$Season)
Concatenation2$Season = ifelse(grepl("autumn", Concatenation2$path), "autumn", Concatenation2$Season)
Concatenation2$Season = ifelse(grepl("spring", Concatenation2$path), "spring", Concatenation2$Season)

# Write
FileName = paste0("Evaluation_", Region, "_Tri", Tri)
write_csv(Concatenation2, paste0("/home/charlotte/Documents/Donnees vigie-chiro/SDM/Thomas/Evaluation_VF", paste0("/", FileName, ".csv")))







