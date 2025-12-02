#Set the color for the plot
mycols <- c("turquoise2","brown1") 

#load the library
library(dplyr)
library(ggplot2)
library(gridExtra)
#Load the data
data <- read.delim("C:/Users/thuhu/OneDrive - Ökológiai Kutatóközpont/Projects/2022_Mypond/Manuscript/Data_December2024_Final/zooplankton.txt") 

data <- data %>%
  filter(!ID %in% c("BG001", "PW027", "GW023", "GW024")) #exclude unwanted ponds
str(data)

data$ID <- as.factor(data$ID)
data$Type <- as.factor(data$Type)
data$Function <- as.factor(data$Function)

for (colname in colnames(data[,4:ncol(data)])){
  data[[colname]] <- as.numeric(data[[colname]])}

#2. Loading the local environmental data

env <- read.delim("C:/Users/thuhu/OneDrive - Ökológiai Kutatóközpont/Projects/2022_Mypond/Manuscript/Data_December2024_Final/env.txt")
env$Pond.ID <- as.factor(env$Pond.ID)
env$Type <-  as.factor(env$Type)

env <- env %>%
  filter(!Pond.ID %in% c("BG001", "PW027", "GW023", "GW024"))


for (colname in colnames(env[,3:16])){
  env[[colname]] <- as.numeric(env[[colname]])}


#3. Loading the landuse data
landcover <- read.delim("C:/Users/thuhu/OneDrive - Ökológiai Kutatóközpont/Projects/2022_Mypond/Manuscript/Data_December2024_Final/newurban.txt")

landcover <- landcover %>%
  filter(!ID %in% c("BG001", "PW027", "GW023", "GW024"))


landcover$ID <- as.factor(landcover$ID)
landcover$Type <- as.factor(landcover$Type)
landcover$urban <- as.numeric(landcover$urban.)
landcover$urbanpx <- as.numeric(landcover$urbanpx)

str(landcover)

#Check to see if the urban is significant difference bewteen them
wilcox.test(urban ~ Type, data = landcover)

mod_urban <- lm(urban ~ Type, data = landcover)
summary(mod_urban)
#4. Combine the local env data with the landcover data

data_env <- cbind(env, landcover) 
data_env <- data_env[,-c(17,18,20)] #removing the repeated columns (Type and ID, and urban.)


#Prepare zooplankton data
zooplankton_species <- data[, !grepl("sp$", names(data))] #remove the columns which are not at species levels

species_matrix_numeric <- zooplankton_species[,-c(1:3)] #for all zooplankton species that ID

n_sights <- colSums(species_matrix_numeric != 0) ##Calculate the number of sightings (non-zero counts) for each species
atl <- colMeans(species_matrix_numeric, na.rm = TRUE)
sd_vals <- apply(species_matrix_numeric, 2, sd, na.rm = TRUE)
max_val <- apply(species_matrix_numeric, 2, max, na.rm = TRUE)
min_val <- apply(species_matrix_numeric, 2, min, na.rm = TRUE)

# Create species_summary data frame
species_summary <- data.frame(
  Species = colnames(species_matrix_numeric),
  n_sights = n_sights,
  Average = atl,
  sd = sd_vals,
  max = max_val,
  min = min_val)

species_summary <- species_summary[order(species_summary$n_sights, decreasing = FALSE), ]

#1. Prepare the data
sp_num <- apply(species_matrix_numeric, 1, function(x) sum(x != 0))  # Non-zero counts for each observation
individuals <- apply(data[,-c(1:3)], 1, sum)  # Sum of all individuals for each observation

results <- data.frame(
  sp_num = sp_num,
  individuals = individuals)

# adding calculated values to data_env
data_env$n_species = sp_num
data_env$individuals = individuals

#2. Regression Model Diagnostics
library(tidyverse)
library(broom)
theme_set(theme_classic())

#2. Regression Model Diagnostics ----

hist((data_env$urban))
hist(data_env$urbanpx)
shapiro.test((data_env$urban))
shapiro.test((data_env$urbanpx))

# Fit the linear model
model_ind_urb <- lm(log(individuals+1) ~ urban * Type, data = data_env)
shapiro.test(residuals(model_ind_urb))

# Summarize model
summary(model_ind_urb)

# Tidy model output
tidy(model_ind_urb)
glance(model_ind_urb)

# Diagnostic plots ----
# Base R diagnostic plots
par(mfrow = c(2, 2))
plot(model_ind_urb)

# Reset plotting layout
par(mfrow = c(1, 1))

# Check residuals visually ----
data_env$residuals <- residuals(model_ind_urb)
data_env$fitted <- fitted(model_ind_urb)

# Residuals vs Fitted
ggplot(data_env, aes(x = fitted, y = residuals, color = Type)) +
  geom_point() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(x = "Fitted values", y = "Residuals") +
  theme_bw() +
  scale_color_manual(values = mycols)

# Normal Q-Q plot of residuals
ggplot(data_env, aes(sample = residuals)) +
  stat_qq() +
  stat_qq_line() +
  facet_wrap(~Type) +
  theme_bw() +
  labs(title = "Normal Q-Q Plot of Residuals")

# Histogram of residuals
ggplot(data_env, aes(x = residuals, fill = Type)) +
  geom_histogram(bins = 20, alpha = 0.6, position = "identity") +
  theme_bw() +
  scale_fill_manual(values = mycols) +
  labs(title = "Distribution of Residuals")
# Homoscedasticity test (Breusch-Pagan)
library(lmtest)
bptest(model_ind_urb)

# Normality test (Shapiro-Wilk)
shapiro.test(residuals(model_ind_urb))

#Relationship between rotifer and urbanization

species_matrix_numeric_rotifer <- species_matrix_numeric[,c(1:56)] #all rotifer sp that ID
abundance_data_rotifer <- data[,c(4:74)] #all rotifer abundance include non-ID

sp_num_rotifer <- apply(species_matrix_numeric_rotifer, 1, function(x) sum(x != 0))  # Non-zero counts for each observation
individuals_rotifer <- apply(abundance_data_rotifer,1, sum)  # Sum of all individuals for each observation
individuals <- apply(abundance_data_rotifer, 1, sum)  # Sum of all individuals for each observation


results_rotifer <- data.frame(
  sp_num = sp_num_rotifer,
  individuals = individuals_rotifer)

# adding calculated values to data_env
data_env$n_species_rotifer = sp_num_rotifer
data_env$individuals_rotifer = individuals_rotifer

# Regression plot for Rotifer individuals
library(scales) #for number_format()

ind_urban_plot_rotifer <- ggplot(data_env, aes(x = urban, y = log(individuals_rotifer+1), color = Type)) +
  geom_point() +
  geom_smooth(method = "lm") +  # Linear regression for Rotifer individuals
  theme_bw() + 
  labs(x = "Uban cover (%)", y = "log(individuals_rotifer)") +
  scale_color_manual(values = mycols) + 
  scale_y_continuous(labels = function(x) sprintf("%004.1f", x), limits = c(0,10), breaks = seq(0, 10, by = 2))+
  theme(
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),  
    axis.title.x = element_text(size = 10), 
    axis.title.y = element_text(size = 10), 
    panel.background = element_blank(), 
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(),  
    plot.background = element_blank())

ind_urban_plot_rotifer

nsp_urban_plot_rotifer <- ggplot(data_env, aes(x = urban, y= n_species_rotifer, color = Type)) +
  geom_point() +
  geom_smooth(method = "lm") +  # Linear regression for n_species_rotifer
  theme_bw() + 
  labs(x = "Uban cover (%)", y = "Richness_rotifer") +
  scale_color_manual(values = mycols) + 
  scale_y_continuous(labels = function(x) sprintf("%004.1f", x),limits = c(0,12), breaks = seq(0, 12, by = 2))+
  theme(
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),  
    axis.title.x = element_text(size = 10), 
    axis.title.y = element_text(size = 10), 
    panel.background = element_blank(), 
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(),  
    plot.background = element_blank())

nsp_urban_plot_rotifer
# Relationship between cladocera and urbanization

species_matrix_numeric_cladocera <- species_matrix_numeric[,c(57:80)] #all cladocera sp that ID
abundance_data_cladocera <- data[,c(75:103)] #all cladocera abundance include non-ID

sp_num_cladocera <- apply(species_matrix_numeric_cladocera, 1, function(x) sum(x != 0))  # Non-zero counts for each observation
individuals_cladocera <- apply(abundance_data_cladocera,1, sum)  # Sum of all individuals for each observation
individuals <- apply(abundance_data_cladocera, 1, sum)  # Sum of all individuals for each observation

results_cladocera <- data.frame(
  sp_num = sp_num_cladocera,
  individuals = individuals_cladocera)

# adding calculated values to data_env
data_env$n_species_cladocera = sp_num_cladocera
data_env$individuals_cladocera = individuals_cladocera

# regression plots: urban-index vs. calculated values 
# Regression plot for Cladocera individuals
ind_urban_plot_cladocera <- ggplot(data_env, aes(x = urban, y = log(individuals_cladocera+1), color = Type)) +
  geom_point() +
  geom_smooth(method = "lm") +  # Linear regression for Cladocera individuals
  theme_bw() + 
  labs(x = "Uban cover (%)", y = "log(individuals_cladocera)") +
  scale_color_manual(values = mycols) + 
  scale_y_continuous(labels = function(x) sprintf("%004.1f", x), limits = c(0,10), breaks = seq(0, 10, by = 2))+
  theme(
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),  
    axis.title.x = element_text(size = 10), 
    axis.title.y = element_text(size = 10), 
    panel.background = element_blank(), 
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(),  
    plot.background = element_blank())


ind_urban_plot_cladocera
nsp_urban_plot_cladocera <- ggplot(data_env, aes(x = urban, y = n_species_cladocera, color = Type)) +
  geom_point() +
  geom_smooth(method = "lm") +  # Linear regression for n_species_cladocera
  theme_bw() + 
  labs(x = "Uban cover (%)", y = "Richness_cladocera") +
  scale_color_manual(values = mycols) + 
  scale_y_continuous(labels = function(x) sprintf("%004.1f", x), limits = c(0,8), breaks = seq(0, 8, by = 2)) +
  theme(
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),  
    axis.title.x = element_text(size = 10), 
    axis.title.y = element_text(size = 10), 
    panel.background = element_blank(), 
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(),  
    plot.background = element_blank())
nsp_urban_plot_cladocera
# Relationship between copepod and urbanization

species_matrix_numeric_copepod <- species_matrix_numeric[,c(81:97)] #all copepod sp that ID
abundance_data_copepod <- data[,c(104:126)] #all copepod abundance include non-ID

sp_num_copepod <- apply(species_matrix_numeric_copepod, 1, function(x) sum(x != 0))  # Non-zero counts for each observation
individuals_copepod <- apply(abundance_data_copepod, 1, sum)  # Sum of all individuals for each observation
individuals <- apply(abundance_data_copepod, 1, sum)  # Sum of all individuals for each observation

results_copepod <- data.frame(
  sp_num = sp_num_copepod,
  individuals = individuals_copepod)

# adding calculated values to data_env
data_env$n_species_copepod = sp_num_copepod
data_env$individuals_copepod = individuals_copepod

# regression plots: urban-index vs. calculated values 
# Regression plot for Copepod individuals
ind_urban_plot_copepod <- ggplot(data_env, aes(x = urban, y = log(individuals_copepod+1), color = Type)) +
  geom_point() +
  geom_smooth(method = "lm") +  # Linear regression for Copepod individuals
  theme_bw() + 
  labs(x = "Uban cover (%)", y = "log(individuals_copepod)") +
  scale_color_manual(values = mycols) + 
  scale_y_continuous(labels = function(x) sprintf("%004.1f", x), limits = c(0,10), breaks = seq(0, 10, by = 2)) +
  theme(
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),  
    axis.title.x = element_text(size = 10), 
    axis.title.y = element_text(size = 10), 
    panel.background = element_blank(), 
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(),  
    plot.background = element_blank())

ind_urban_plot_copepod


nsp_urban_plot_copepod <- ggplot(data_env, aes(x = urban, y = n_species_copepod, color = Type)) +
  geom_point() +
  geom_smooth(method = "lm") +  # Linear regression for n_species_copepod
  theme_bw() + 
  labs(x = "Uban cover (%)", y = "Richness_copepod") +
  scale_color_manual(values = mycols) + 
  scale_y_continuous(labels = function(x) sprintf("%004.1f", x), limits = c(0,6), breaks = seq(0, 6, by = 2))+
  theme(
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),  
    axis.title.x = element_text(size = 10), 
    axis.title.y = element_text(size = 10), 
    panel.background = element_blank(), 
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(),  
    plot.background = element_blank())
nsp_urban_plot_copepod

ind_urban_plot_rotifer <- ind_urban_plot_rotifer + theme(legend.position = "none", legend.title = element_blank())
nsp_urban_plot_rotifer <- nsp_urban_plot_rotifer + theme(legend.position = "none", legend.title = element_blank())
ind_urban_plot_cladocera <- ind_urban_plot_cladocera + theme(legend.position = "none", legend.title = element_blank())
nsp_urban_plot_cladocera <- nsp_urban_plot_cladocera + theme(legend.position = "none", legend.title = element_blank())
ind_urban_plot_copepod <- ind_urban_plot_copepod + theme(legend.position = "none", legend.title = element_blank())
nsp_urban_plot_copepod <- nsp_urban_plot_copepod + theme(legend.position = "none", legend.title = element_blank())


urban_final_combineNov <- grid.arrange(
  arrangeGrob(ind_urban_plot_copepod,
              ind_urban_plot_cladocera, 
              ind_urban_plot_rotifer, 
              nsp_urban_plot_copepod, 
              nsp_urban_plot_cladocera,
              nsp_urban_plot_rotifer,
              nrow = 2, ncol = 3))

urban_final_combineNov
ggsave("C:/Users/thuhu/OneDrive - Ökológiai Kutatóközpont/Projects/2022_Mypond/Manuscript/Data_December2024_Final/Plot_Feb_2025/urban_final_combineNov.svg", plot = urban_final_combineNov, width = 20, height = 10, units = "in")

hist(data_env$individuals_copepod)

hist(data_env$individuals_rotifer)
hist(data_env$individuals_cladocera)

#Model selection and model statically check

# Make sure Type is a factor
data_env$Type <- factor(data_env$Type)

# Put "Public" as the first level = baseline
data_env$Type <- relevel(data_env$Type, ref = "Public")

# Run the model again
lm_copepod_urban_ind <- lm(log(individuals_copepod+1) ~ urban * Type, data = data_env)
summary(lm_copepod_urban_ind)
lm_cladocera_urban_ind <- lm(log(individuals_cladocera+1) ~ urban * Type, data = data_env)
summary(lm_cladocera_urban_ind)
lm_rotifer_urban_ind <- lm(log(individuals_rotifer+1) ~ urban * Type, data = data_env)
summary(lm_rotifer_urban_ind)

lm_copepod_urban_species = lm(n_species_copepod ~ urban * Type, data = data_env)
summary(lm_copepod_urban_species)
lm_cladocera_urban_species <- lm(n_species_cladocera ~ urban *Type, data = data_env)
summary(lm_cladocera_urban_species)
lm_rotifer_urban_species <- lm(n_species_rotifer ~ urban * Type, data = data_env)
summary(lm_rotifer_urban_species)

#Check te fish presence and absent with urbanisation
#prepare the new data

fish <- data_env[,c(1,2,4,18,24,26,28)]
fish$Fish <- as.factor(fish$Fish)


fish_garden <- fish[fish$Type == 'Garden',]
fish_public <- fish[fish$Type == 'Public',]

gg1 <- ggplot(fish_garden, aes(x = urban, y = log(individuals_copepod+1), color = Fish)) +
  geom_point() +
  geom_smooth(method = "lm") +  # Linear regression for n_species_copepod
  theme_bw() + 
  labs(x = "Urban cover (%)", y = "copepod_Garden") +
  scale_color_manual(values = mycols) + 
  scale_y_continuous(labels = function(x) sprintf("%004.1f", x))+
  theme(
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),  
    axis.title.x = element_text(size = 10), 
    axis.title.y = element_text(size = 10), 
    panel.background = element_blank(), 
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(),  
    plot.background = element_blank())
gg2 <- ggplot(fish_public, aes(x = urban, y = log(individuals_copepod+1), color = Fish)) +
  geom_point() +
  geom_smooth(method = "lm") +  # Linear regression for n_species_copepod
  theme_bw() + 
  labs(x = "Urban cover (%)", y = "copepod_Public") +
  scale_color_manual(values = mycols) + 
  scale_y_continuous(labels = function(x) sprintf("%004.1f", x))+
  theme(
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),  
    axis.title.x = element_text(size = 10), 
    axis.title.y = element_text(size = 10), 
    panel.background = element_blank(), 
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(),  
    plot.background = element_blank())

gg3<- ggplot(fish_garden, aes(x = urban, y = log(individuals_cladocera+1), color = Fish)) +
  geom_point() +
  geom_smooth(method = "lm") +  # Linear regression for n_species_copepod
  theme_bw() + 
  labs(x = "Urban cover (%)", y = "cladoceran_Garden") +
  scale_color_manual(values = mycols) + 
  scale_y_continuous(labels = function(x) sprintf("%004.1f", x))+
  theme(
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),  
    axis.title.x = element_text(size = 10), 
    axis.title.y = element_text(size = 10), 
    panel.background = element_blank(), 
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(),  
    plot.background = element_blank())
gg4<- ggplot(fish_public, aes(x = urban, y = log(individuals_cladocera+1), color = Fish)) +
  geom_point() +
  geom_smooth(method = "lm") +  # Linear regression for n_species_copepod
  theme_bw() + 
  labs(x = "Urban cover (%)", y = "cladoceran_Public") +
  scale_color_manual(values = mycols) + 
  scale_y_continuous(labels = function(x) sprintf("%004.1f", x))+
  theme(
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),  
    axis.title.x = element_text(size = 10), 
    axis.title.y = element_text(size = 10), 
    panel.background = element_blank(), 
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(),  
    plot.background = element_blank())

gg5<- ggplot(fish_garden, aes(x = urban, y = log(individuals_rotifer +1) , color = Fish)) +
  geom_point() +
  geom_smooth(method = "lm") +  # Linear regression for n_species_copepod
  theme_bw() + 
  labs(x = "Urban cover (%)", y = "rotifer_Garden") +
  scale_color_manual(values = mycols) + 
  scale_y_continuous(labels = function(x) sprintf("%004.1f", x))+
  theme(
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),  
    axis.title.x = element_text(size = 10), 
    axis.title.y = element_text(size = 10), 
    panel.background = element_blank(), 
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(),  
    plot.background = element_blank())

gg6<- ggplot(fish_public, aes(x = urban, y = log(individuals_rotifer+1) , color = Fish)) +
  geom_point() +
  geom_smooth(method = "lm") +  # Linear regression for n_species_copepod
  theme_bw() + 
  labs(x = "Urban cover (%)", y = "rotifer_Public") +
  scale_color_manual(values = mycols) + 
  scale_y_continuous(labels = function(x) sprintf("%004.1f", x))+
  theme(
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),  
    axis.title.x = element_text(size = 10), 
    axis.title.y = element_text(size = 10), 
    panel.background = element_blank(), 
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(),  
    plot.background = element_blank())

gg1 <- gg1 + theme(legend.position = "none", legend.title = element_blank())
gg2 <- gg2 + theme(legend.position = "none", legend.title = element_blank())
gg3 <- gg3 + theme(legend.position = "none", legend.title = element_blank())
gg4 <- gg4 + theme(legend.position = "none", legend.title = element_blank())
gg5 <- gg5 + theme(legend.position = "none", legend.title = element_blank())
gg6 <- gg6 + theme(legend.position = "none", legend.title = element_blank())

fish_density <- grid.arrange(
  arrangeGrob(gg1,gg3,gg5,
              gg2,gg4,gg6,
              nrow = 2, ncol = 3))


ggsave("C:/Users/thuhu/OneDrive - Ökológiai Kutatóközpont/Projects/2022_Mypond/Manuscript/Data_December2024_Final/Plot_Feb_2025/fish_density.svg", plot = fish_density, width = 20, height = 10, units = "in")



#for species tichness
fish <- data_env[,c(1,2,4,18,23,25,27)]
fish$Fish <- as.factor(fish$Fish)
fish$n_species_cladocera <-as.numeric(fish$n_species_cladocera)
fish$n_species_rotifer <-as.numeric(fish$n_species_rotifer)
fish$n_species_copepod <- as.numeric(fish$n_species_copepod)

fish_garden <- fish[fish$Type == 'Garden',]
fish_public <- fish[fish$Type == 'Public',]

gg1 <- ggplot(fish_garden, aes(x = urban, y = n_species_copepod, color = Fish)) +
  geom_point() +
  geom_smooth(method = "lm") +  # Linear regression for n_species_copepod
  theme_bw() + 
  labs(x = "Urban cover (%)", y = "Richness_copepod_Garden") +
  scale_color_manual(values = mycols) + 
  scale_y_continuous(labels = function(x) sprintf("%004.1f", x))+
  theme(
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),  
    axis.title.x = element_text(size = 10), 
    axis.title.y = element_text(size = 10), 
    panel.background = element_blank(), 
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(),  
    plot.background = element_blank())
gg2 <- ggplot(fish_public, aes(x = urban, y = n_species_copepod, color = Fish)) +
  geom_point() +
  geom_smooth(method = "lm") +  # Linear regression for n_species_copepod
  theme_bw() + 
  labs(x = "Urban cover (%)", y = "Richness_copepod_Public") +
  scale_color_manual(values = mycols) + 
  scale_y_continuous(labels = function(x) sprintf("%004.1f", x))+
  theme(
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),  
    axis.title.x = element_text(size = 10), 
    axis.title.y = element_text(size = 10), 
    panel.background = element_blank(), 
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(),  
    plot.background = element_blank())

gg3<- ggplot(fish_garden, aes(x = urban, y = n_species_cladocera, color = Fish)) +
  geom_point() +
  geom_smooth(method = "lm") +  # Linear regression for n_species_copepod
  theme_bw() + 
  labs(x = "Urban cover (%)", y = "Richness_cladoceran_Garden") +
  scale_color_manual(values = mycols) + 
  scale_y_continuous(labels = function(x) sprintf("%004.1f", x))+
  theme(
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),  
    axis.title.x = element_text(size = 10), 
    axis.title.y = element_text(size = 10), 
    panel.background = element_blank(), 
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(),  
    plot.background = element_blank())
gg4<- ggplot(fish_public, aes(x = urban, y = n_species_cladocera, color = Fish)) +
  geom_point() +
  geom_smooth(method = "lm") +  # Linear regression for n_species_copepod
  theme_bw() + 
  labs(x = "Urban cover (%)", y = "Richness_cladoceran_Public") +
  scale_color_manual(values = mycols) + 
  scale_y_continuous(labels = function(x) sprintf("%004.1f", x))+
  theme(
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),  
    axis.title.x = element_text(size = 10), 
    axis.title.y = element_text(size = 10), 
    panel.background = element_blank(), 
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(),  
    plot.background = element_blank())

gg5<- ggplot(fish_garden, aes(x = urban, y = n_species_rotifer, color = Fish)) +
  geom_point() +
  geom_smooth(method = "lm") +  # Linear regression for n_species_copepod
  theme_bw() + 
  labs(x = "Urban cover (%)", y = "Richness_rotifer_Garden") +
  scale_color_manual(values = mycols) + 
  scale_y_continuous(labels = function(x) sprintf("%004.1f", x))+
  theme(
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),  
    axis.title.x = element_text(size = 10), 
    axis.title.y = element_text(size = 10), 
    panel.background = element_blank(), 
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(),  
    plot.background = element_blank())

gg6<- ggplot(fish_public, aes(x = urban, y = n_species_rotifer, color = Fish)) +
  geom_point() +
  geom_smooth(method = "lm") +  # Linear regression for n_species_copepod
  theme_bw() + 
  labs(x = "Urban cover (%)", y = "Richness_rotifer_Public") +
  scale_color_manual(values = mycols) + 
  scale_y_continuous(labels = function(x) sprintf("%004.1f", x))+
  theme(
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),  
    axis.title.x = element_text(size = 10), 
    axis.title.y = element_text(size = 10), 
    panel.background = element_blank(), 
    panel.grid.major = element_blank(),  
    panel.grid.minor = element_blank(),  
    plot.background = element_blank())

gg1 <- gg1 + theme(legend.position = "none", legend.title = element_blank())
gg2 <- gg2 + theme(legend.position = "none", legend.title = element_blank())
gg3 <- gg3 + theme(legend.position = "none", legend.title = element_blank())
gg4 <- gg4 + theme(legend.position = "none", legend.title = element_blank())
gg5 <- gg5 + theme(legend.position = "none", legend.title = element_blank())
gg6 <- gg6 + theme(legend.position = "none", legend.title = element_blank())

fish_richness <- grid.arrange(
  arrangeGrob(gg1,gg3,gg5,
              gg2,gg4,gg6,
              nrow = 2, ncol = 3))
ggsave("C:/Users/thuhu/OneDrive - Ökológiai Kutatóközpont/Projects/2022_Mypond/Manuscript/Data_December2024_Final/Plot_Feb_2025/fish_richness.svg", plot = fish_richness, width = 20, height = 10, units = "in")
