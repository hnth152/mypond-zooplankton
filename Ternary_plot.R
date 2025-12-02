#Set the color for the plot
mycols <- c("turquoise2","brown1") 

#load the library
library(Ternary)
library(dplyr)
library(ggtern)
library(ggplot2)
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

#calculate the total abundance for each group
abundance_data <-data
abundance_data$TotRot <- rowSums(abundance_data[ , c(4:74)])
abundance_data$TotCla <- rowSums(abundance_data[ , c(75:103)]) 
abundance_data$TotCop <- rowSums(abundance_data[ , c(104:126)])
abundance_data$Total <- rowSums(abundance_data[, c(4:126)])

dataternary <- dataternary %>%
  mutate(
    perc_Rot = TotRot / Total * 100,
    perc_Cla = TotCla / Total * 100,
    perc_Cop = TotCop / Total * 100
  )

# Move points outward by 5% for plotting
dataternary_moved <- dataternary %>%
  mutate(TotRot = TotRot * 1.05,  
         TotCla = TotCla * 1.05,
         TotCop = TotCop * 1.05)

# Create the ternary plot with a better border
ggtern(data = dataternary_moved, aes(x = TotRot, y = TotCla, z = TotCop, color = Type)) +
  geom_point(size = 3) +  
  theme_bw(base_size = 8) +  # Clean white background with strong borders
  labs(title = "Ternary Plot of Zooplankton Abundance",
       x = "Total Rotifer",
       y = "Total Cladoceran",
       z = "Total Copepod") +
  scale_color_manual(values = mycols) +  
  theme(legend.position = "right",
        tern.axis.line = element_line(size = 1),  # Make ternary borders thicker
        tern.panel.grid.major = element_line(color = "gray80", linetype = "dashed"), # Light gray grid
        tern.panel.grid.minor = element_blank()) +  # Remove minor grid lines
  tern_limits(T = 1.1, L = 1.1, R = 1.1)  # Expand ternary limits slightly

#Wilcoxon tests for each group
wilcox.test(perc_Rot ~ Type, data = dataternary)
wilcox.test(perc_Cla ~ Type, data = dataternary)
wilcox.test(perc_Cop ~ Type, data = dataternary)

str(dataternary)

#Calculate Mean+SD
library(dplyr)



df_summary <- dataternary %>% 
  group_by(Type) %>% 
  summarise(
    mean_perc_Rot = mean(perc_Rot, na.rm = TRUE),
    sd_perc_Rot   = sd(perc_Rot,   na.rm = TRUE),
    
    mean_perc_Cla = mean(perc_Cla, na.rm = TRUE),
    sd_perc_Cla   = sd(perc_Cla,   na.rm = TRUE),
    
    mean_perc_Cop = mean(perc_Cop, na.rm = TRUE),
    sd_perc_Cop   = sd(perc_Cop,   na.rm = TRUE),
    .groups = "drop"
  )

df_summary
