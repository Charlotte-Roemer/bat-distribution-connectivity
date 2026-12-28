
library(tidyverse)
library(viridis)

# Load tables
Concatenation_90 = read_csv(paste0("/home/charlotte/Documents/Donnees vigie-chiro/SDM/Thomas/Evaluation_VF/", "Evaluation_france_met_Tri90.csv"))

# # Keep year?
# Concat = Concat %>% 
#   filter(Model == "season")

# Handle columns
Concat = Concatenation_90 %>% 
  rename(Accuracy = kNNDM_MAE,
         Accuracy_relative = kNNDM_accuracy_Waldock,
         Discrimination_all = kNNDM_discrimination,
         Discrimination_positive = kNNDM_discrimination_presence,
         Precision = kNNDM_precision,
         AUC_presence_absence = kNNDM_auc_pa,
         Bias = kNNDM_bias) %>% 
  as.data.frame()

# Rename values
Concat = Concat %>%
  mutate(Variable_sel = recode(Variable_sel, PCAdecomp = 'PCA', None = 'Keep all', indisp =  'Keep indispensable' ),
         Response = recode(Response, acticlass = 'Activity classes', nbcontacts = 'Raw activity'),
         Sampling = recode(Sampling, all = 'Keep all', median = 'Median value'))

Concat = Concat %>% 
  mutate(Season = fct_relevel(Season, "spring", "summer", "autumn"))

# Plot accuracy relative
png(filename=(paste0("/home/charlotte/Documents/Donnees vigie-chiro/SDM/Thomas/Evaluation_VF/Evaluation_Accuracy_relative.png")), height=1000, width=2000,res=150)
plot1 = Concat %>% 
  mutate(Model = fct_reorder(Model, Accuracy_relative, median)) %>% 
  ggplot(aes(Variable_sel, Accuracy_relative)) +
  geom_boxplot() +
  facet_grid(rows = vars(Response), cols = vars(Sampling)) +
  theme_linedraw(base_size=20) +
  ylab('Relative accuracy') +
  xlab("Variable selection")
print(plot1)
dev.off()

# png(filename=(paste0("/home/charlotte/Documents/Donnees vigie-chiro/SDM/Thomas/Evaluation_VF/Evaluation_Accuracy.png")), height=1000, width=2000,res=150)
# plot1 = Concat %>% 
#   mutate(Model = fct_reorder(Model, Accuracy, median)) %>% 
#   ggplot(aes(Variable_sel, Accuracy)) +
#   geom_boxplot() +
#   facet_grid(rows = vars(Sampling), cols = vars(Response)) +
#   theme_linedraw(base_size=20) +
#   ylab('Accuracy') +
#   xlab("Variable selection")
# print(plot1)
# dev.off()

# Plot Precision
png(filename=(paste0("/home/charlotte/Documents/Donnees vigie-chiro/SDM/Thomas/Evaluation_VF/Evaluation_Precision.png")), height=1000, width=2000,res=150)
plot1 = Concat %>% 
  mutate(Model = fct_reorder(Model, Precision, median)) %>% 
  ggplot(aes(Variable_sel, Precision)) +
  geom_boxplot() +
  facet_grid(rows = vars(Response), cols = vars(Sampling)) +
  theme_linedraw(base_size=20) +
  ylab('Precision') +
  xlab("Variable selection")
print(plot1)
dev.off()

# Plot Bias
png(filename=(paste0("/home/charlotte/Documents/Donnees vigie-chiro/SDM/Thomas/Evaluation_VF/Evaluation_Bias.png")), height=1000, width=2000,res=150)
plot1 = Concat %>% 
  mutate(Model = fct_reorder(Model, Bias, median)) %>% 
  ggplot(aes(Variable_sel, Bias)) +
  geom_boxplot() +
  facet_grid(rows = vars(Response), cols = vars(Sampling)) +
  theme_linedraw(base_size=20) +
  ylab('Bias') +
  xlab("Variable selection")
print(plot1)
dev.off()

# Plot Discrimination_all
png(filename=(paste0("/home/charlotte/Documents/Donnees vigie-chiro/SDM/Thomas/Evaluation_VF/Evaluation_Discrimination_all.png")), height=1000, width=2000,res=150)
plot1 = Concat %>% 
  mutate(Model = fct_reorder(Model, Discrimination_all, median)) %>% 
  ggplot(aes(Variable_sel, Discrimination_all)) +
  geom_boxplot() +
  facet_grid(rows = vars(Response), cols = vars(Sampling)) +
  theme_linedraw(base_size=20) +
  ylab('Discrimination') +
  xlab("Variable selection")
print(plot1)
dev.off()

# Plot Discrimination_positive
png(filename=(paste0("/home/charlotte/Documents/Donnees vigie-chiro/SDM/Thomas/Evaluation_VF/Evaluation_Discrimination_positive.png")), height=1000, width=2000,res=150)
plot1 = Concat %>% 
  mutate(Model = fct_reorder(Model, Discrimination_positive, median)) %>% 
  ggplot(aes(Variable_sel, Discrimination_positive)) +
  geom_boxplot() +
  facet_grid(rows = vars(Response), cols = vars(Sampling)) +
  theme_linedraw(base_size=20) +
  ylab('Discrimination if presence') +
  xlab("Variable selection")
print(plot1)
dev.off()








#### For each Species ####

# Plot accuracy relative
png(filename=(paste0("/home/charlotte/Bureau/SDM/Evaluation_Accuracy_relative_", Name, ".png")), height=1800, width=2000,res=150)
plot1 = Concat %>% 
  ggplot(aes(Season, Accuracy_relative)) +
  geom_point(aes(fill = Accuracy_relative), colour="black", shape=21, size = 8) +
  facet_wrap(vars(Species), ncol=4) +
  scale_fill_gradient2(low = 'darkgreen', mid = 'white', high = 'red', midpoint = 1) +
  ylim(0,4) +
  theme_classic(base_size=20) +
  theme(panel.grid.minor = element_line(colour="grey")) +
  guides(size = "none") +
  labs(fill='Relative \naccuracy')
print(plot1)
dev.off()

# Plot accuracy
png(filename=(paste0("/home/charlotte/Bureau/SDM/Evaluation_MAE_", Name, ".png")), height=1500, width=2000,res=150)
plot1 = Concat %>% 
  ggplot(aes(Season, Accuracy)) +
  geom_point(aes(fill = Accuracy), colour="black", shape=21, size = 8) +
  facet_wrap(vars(Species), ncol=4) +
  scale_fill_gradient2(low = 'darkgreen', mid = 'white', high = 'red', midpoint = 1) +
  ylim(0,4) +
  theme_classic(base_size=20) +
  theme(panel.grid.minor = element_line(colour="grey")) +
  guides(size = "none")
print(plot1)
dev.off()

# Plot precision
png(filename=(paste0("/home/charlotte/Bureau/SDM/Evaluation_Precision_", Name, ".png")), height=1500, width=2000,res=150)
plot1 = Concat %>% 
  ggplot(aes(Season, Precision)) +
  geom_point(aes(fill = Precision), colour="black", shape=21, size = 8) +
  facet_wrap(vars(Species), ncol=4) +
  scale_fill_gradient(low = 'white', high = 'red') +
  theme_classic(base_size=20) +
  theme(panel.grid.minor = element_line(colour="grey")) +
  guides(size = "none")
print(plot1)
dev.off()

# Plot bias
png(filename=(paste0("/home/charlotte/Bureau/SDM/Evaluation_Bias_", Name, ".png")), height=1500, width=2000,res=150)
plot1 = Concat %>% 
  ggplot(aes(Season, Bias)) +
  geom_point(aes(fill = Bias), colour="black", shape=21, size = 8) +
  facet_wrap(vars(Species), ncol=4) +
  scale_fill_gradient2(low = 'darkgreen', mid = 'white', high = 'red', midpoint = 1) +
  ylim(0,4) +
  theme_classic(base_size=20) +
  theme(panel.grid.minor = element_line(colour="grey")) +
  guides(size = "none")
print(plot1)
dev.off()

# Plot discrimination
png(filename=(paste0("/home/charlotte/Bureau/SDM/Evaluation_Discrimination_", Name, ".png")), height=1500, width=2000,res=150)
plot1 = Concat %>% 
  ggplot(aes(Season, Discrimination_all)) +
  geom_point(aes(fill = Discrimination_all), colour="black", shape=21, size = 8) +
  facet_wrap(vars(Species), ncol=4) +
  scale_fill_gradient2("Discrimination", low = 'red', mid = 'white', high = 'blue', midpoint = 0.5) +
  ylim(0,1) +
  theme_classic(base_size=20) +
  theme(panel.grid.minor = element_line(colour="grey")) +
  guides(size = "none") +
  labs(y = "Discrimination") 
print(plot1)
dev.off()

# Plot AUC_presence_absence
Concat %>% 
  ggplot(aes(Model, AUC_presence_absence, col = Season)) +
  geom_point(aes(size = 2)) +
  facet_wrap(vars(Species)) +
  ylim(0,1) +
  theme_bw(base_size=20)

# Plot Discrimination_positive
png(filename=(paste0("/home/charlotte/Bureau/SDM/Evaluation_Discrimination_positive_", Name, ".png")), height=1500, width=2000,res=150)
plot1 = Concat %>% 
  filter(Discrimination_positive>0) %>% 
  ggplot(aes(Season, Discrimination_positive)) +
  geom_point(aes(fill = Discrimination_positive), colour="black", shape=21, size = 8) +
  facet_wrap(vars(Species), ncol=4) +
  scale_fill_gradient2("Discrimination\n if presence", low = 'red', mid = 'white', high = 'blue', midpoint = 0.5) +
  ylim(0,1) +
  theme_classic(base_size=20) +
  theme(panel.grid.minor = element_line(colour="grey")) +
  guides(size = "none") +
  labs(y = "Discrimination if presence") 
print(plot1)
dev.off()


# Summary
Concat_summary = Concat %>% 
  filter(Species != "MyoGT") %>% 
  group_by(Species) %>%
  summarise_at(c("kNNDM_RMSE", "kNNDM_Rsquared",  "Accuracy", "Accuracy_relative", 
                 "Discrimination_all", "Precision", "Bias", "AUC_presence_absence",
                 "Discrimination_positive"), mean) %>% 
  select(Species, Justesse_relative, Biais, Precision, Discrimination_positive)

# Plor summary
library(ggnewscale)

png(filename=(paste0("/home/charlotte/Bureau/SDM/Summary_performance_", Name, ".png")), height=1000, width=800,res=150)
plot1 = ggplot() +
  geom_tile(data = Concat_summary,
            aes("Accuracy", Species, fill = log1p(Justesse_relative))) +
  scale_fill_gradient(low='white', high='red',
                      name="Accuracy") +
  guides(fill = "none") +
  new_scale_fill() +
  geom_tile(data = Concat_summary,
            aes("Précision", Species, fill = log1p(Precision))) +
  scale_fill_gradient(low='white', high='red',
                      name="Precision") +
  guides(fill = "none") +
  new_scale_fill() +
  geom_tile(data = Concat_summary,
            aes("Discrimination", Species, fill = log1p(Discrimination_positive))) +
  scale_fill_gradient(low='red', high='white') +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  guides(fill = "none") +
  theme_classic(base_size = 20, paper = "white")
print(plot1)
dev.off()



