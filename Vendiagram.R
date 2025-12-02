#Set the color for the plot
mycols <- c("turquoise2","brown1") 

#load the library
library(VennDiagram)
library(dplyr)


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

# Prepare your data
venn_data_garden <- zooplankton_species %>% 
  filter(Type == "Garden") %>% 
  select(-c(1:3)) %>%  
  colSums(na.rm = TRUE) %>%  
  .[. > 0] %>% 
  names()

venn_data_public <- zooplankton_species %>% 
  filter(Type == "Public") %>% 
  select(-c(1:3)) %>% 
  colSums(na.rm = TRUE) %>%  
  .[. > 0] %>% 
  names()
#Save SVG in a subfolder relative to your working directory
svg( "venn1.svg", width=6, height=6)

# Draw the diagram
venn.plot <- venn.diagram(
  x = list(Garden = venn_data_garden, Public = venn_data_public),
  category.names = c("Garden", "Public"),
  fill = mycols,
  cex = 2,
  cat.cex = 1.5,
  filename = NULL   # important! use NULL here
)

grid.draw(venn.plot)

# Close the SVG device
dev.off()

# ---- Copepod ----
venn_copepod_garden <- copepod_species %>% 
  filter(Type == "Garden") %>% 
  select(-c(1:3)) %>% 
  colSums(na.rm = TRUE) %>% 
  .[. > 0] %>% names()

venn_copepod_public <- copepod_species %>% 
  filter(Type == "Public") %>% 
  select(-c(1:3)) %>% 
  colSums(na.rm = TRUE) %>%  
  .[. > 0] %>% names()

svg( "venn_copepod.svg", width=6, height=6)
venn.plot <- venn.diagram(
  x = list(Garden = venn_copepod_garden, Public = venn_copepod_public),
  category.names = c("Garden", "Public"),
  fill = mycols,
  cex = 2,
  cat.cex = 1.5,
  filename = NULL
)
grid.draw(venn.plot)
dev.off()


# ---- Cladocera ----
venn_cladocera_garden <- cladocera_species %>% 
  filter(Type == "Garden") %>% 
  select(-c(1:3)) %>% 
  colSums(na.rm = TRUE) %>% 
  .[. > 0] %>% names()

venn_cladocera_public <- cladocera_species %>% 
  filter(Type == "Public") %>% 
  select(-c(1:3)) %>% 
  colSums(na.rm = TRUE) %>%  
  .[. > 0] %>% names()

svg( "venn_cladocera.svg", width=6, height=6)
venn.plot <- venn.diagram(
  x = list(Garden = venn_cladocera_garden, Public = venn_cladocera_public),
  category.names = c("Garden", "Public"),
  fill = mycols,
  cex = 2,
  cat.cex = 1.5,
  filename = NULL
)
grid.draw(venn.plot)
dev.off()


# ---- Rotifer ----
venn_rotifer_garden <- rotifer_species %>% 
  filter(Type == "Garden") %>% 
  select(-c(1:3)) %>% 
  colSums(na.rm = TRUE) %>% 
  .[. > 0] %>% names()

venn_rotifer_public <- rotifer_species %>% 
  filter(Type == "Public") %>% 
  select(-c(1:3)) %>% 
  colSums(na.rm = TRUE) %>%  
  .[. > 0] %>% names()

svg( "venn_rotifer.svg", width=6, height=6)
venn.plot <- venn.diagram(
  x = list(Garden = venn_rotifer_garden, Public = venn_rotifer_public),
  category.names = c("Garden", "Public"),
  fill = mycols,
  cex = 2,
  cat.cex = 1.5,
  filename = NULL
)
grid.draw(venn.plot)
dev.off()

