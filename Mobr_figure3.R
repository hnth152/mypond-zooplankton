#Set the color for the plot
mycols <- c("turquoise2","brown1") 

#load the library
library(mobr)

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


zooplankton_species <- data[, !grepl("sp$", names(data))] #remove the columns which are not at species levels
rotifer_species     <- zooplankton_species[,c(1:59)]
cladocera_species   <- zooplankton_species[,c(1:3, 60:83 )]
copepod_species <- zooplankton_species[,c(1:3, 84:100)]

#for all zooplankton species
zooplankton_species_data <- zooplankton_species[4:100]
zooplankton_species_categ <- zooplankton_species[1:2]
inv_mob_in_all <- make_mob_in(zooplankton_species_data, zooplankton_species_categ)
inv_mob_in_all
inv_stats_all <- get_mob_stats(inv_mob_in_all, group_var = "Type", index= "S", n_perm = 1000)
names(inv_stats_all)
inv_stats_all
plot(inv_stats_all, 'S', cex.axis = 2, cex.lab = 2, col = mycols)

#for all rotifer species
rotifer_species_data <- rotifer_species[4:59]
rotifer_species_categ <- rotifer_species[1:2]
inv_mob_in_rotifer <- make_mob_in(rotifer_species_data, rotifer_species_categ)
inv_mob_in_rotifer
inv_stats_rotifer <- get_mob_stats(inv_mob_in_rotifer, group_var = "Type", index= "S", n_perm = 1000)
names(inv_stats_rotifer)
inv_stats_rotifer
plot(inv_stats_rotifer, 'S', cex.axis = 2, cex.lab = 2, col = mycols)

#for cladocera species
cladocera_species_data <- cladocera_species[4:27]
cladocera_species_categ <- cladocera_species[1:2]
inv_mob_in_cladocera <- make_mob_in(cladocera_species_data, cladocera_species_categ)
inv_mob_in_cladocera
inv_stats_cladocera <- get_mob_stats(inv_mob_in_cladocera, group_var = "Type", index= "S", n_perm = 1000)
names(inv_stats_cladocera)
inv_stats_cladocera
plot(inv_stats_cladocera, 'S', cex.axis = 2, cex.lab = 2, col = mycols)

#for copepod species
copepod_species_data <- copepod_species[4:20]
copepod_species_categ <- copepod_species[1:2]
inv_mob_in_copepod <- make_mob_in(copepod_species_data, copepod_species_categ)
inv_mob_in_copepod
inv_stats_copepod <- get_mob_stats(inv_mob_in_copepod, group_var = "Type", index= "S", n_perm = 1000)
names(inv_stats_copepod)
inv_stats_copepod
plot(inv_stats_copepod, 'S', cex.axis = 2, cex.lab = 2, col = mycols)
