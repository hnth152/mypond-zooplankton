#Set the color for the plot
mycols <- c("turquoise2","brown1") 

#load the library
library(Ternary)
library(dplyr)
library(ggtern)
library(ggplot2)
library(vegan)
library(tidyr)
library(tidyverse)
library(indicspecies)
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

#multipatt()  for common species to detect indicator species

zooplankton_species <- data[, !grepl("sp$", names(data))] #remove the columns which are not at species levels
species_matrix_numeric <- zooplankton_species[,-c(1:3)] #for all zooplankton species that ID

species_presence <- colSums(zooplankton_species[, -1] > 0, na.rm = TRUE) #Calculate the number of ponds each species is present in
threshold <- 1 #Define a threshold (e.g., more than 1 pond)
rare_species <- names(species_presence[species_presence <= threshold])
common_species <- names(species_presence[species_presence > threshold])

common_species_table <- zooplankton_species[, c("ID", "Type", "Function", common_species)]

common_species_table_hellinger <- decostand(common_species_table[,-c(1:3)], method='hellinger')
common_species_table_hellinger$ID <- common_species_table$ID
common_species_table_hellinger$Type <- common_species_table$Type
indicator <- multipatt(common_species_table_hellinger[,-c(74,75)], common_species_table$Type, func = "IndVal.g", duleg = TRUE)
summary(indicator) 
#here I can see these species contributed to the difference between the garden and public ponds: Garden (TriPoc, LecCor, LecArc) 
#and the public ponds (KerQua, NotAcu, KerCoc, CycStr, AspBri, MegVir, SimVet, PleAnd)

#Now create the data frame for these specific species (ID, Type, 11 Species column)

indicator_table <- common_species_table[,c('ID', 'Type', 'TriPoc', 'LecCor', 'LecArc', 
                                           'KerTec', 'NotAcu', 'KerCoc', 'CycStr', 'MegVir', 'SimVet', 'PleAnd')]


# Convert the table from wide to long format
long_table <- indicator_table %>%
  pivot_longer(cols = -c(ID, Type),  # Exclude non-species columns
               names_to = "Species", 
               values_to = "Abundance") %>%
  mutate(Species = factor(Species, levels = c("LecArc", "LecCor","TriPoc", "CycStr","MegVir", "PleAnd", "SimVet", "KerCoc","KerTec", "NotAcu"))) 

avg_abundance <- long_table %>%
  group_by(Type, Species) %>%
  summarise(mean_abundance = mean(Abundance, na.rm = TRUE)) %>%
  ungroup()

avg_abundance

# Compute p-values using Wilcoxon test for each species
p_values_df <- sapply(unique(long_table$Species), function(species) {
  species_data <- long_table %>% filter(Species == species)
  
  # Perform Wilcoxon test
  if (length(unique(species_data$Type)) > 1) {  # Ensure at least two groups exist
    wilcox.test(Abundance ~ Type, exact= FALSE, data = species_data)$p.value
  } else {
    NA  # Return NA if only one group is present
  }
})


# Convert p-values to a data frame
p_values_df <- data.frame(
  Species = c("LecArc", "LecCor","TriPoc", "CycStr","MegVir", "PleAnd", "SimVet","KerCoc","KerTec", "NotAcu"), 
  P_Value = as.numeric(p_values_df)  # Ensure numeric format
) %>%
  mutate(
    p_star = case_when(
      P_Value < 0.001 ~ "***",
      P_Value < 0.01  ~ "**",
      P_Value < 0.05  ~ "*",
      TRUE            ~ "ns"
    )
  )


str(p_values_df)


# Create the boxplot with fill based on Type
indicator_plot <- ggplot(long_table, aes(x = Species, y = log(Abundance), fill = Type)) +
  geom_boxplot() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  labs(x = "Species", y = "Log(Ind/L)") +
  theme_bw() +
  scale_fill_manual(values = mycols) +
  geom_text(data = p_values_df, aes(x = Species, y = max(log(long_table$Abundance)), label = p_star), 
            inherit.aes = FALSE, vjust = -0.5, size = 3) +
  geom_vline(xintercept = seq(1.5, length(unique(long_table$Species)) - 0.5, by = 1), 
             linetype = "dashed", color = "gray") +  # Add vertical lines between species
  theme(
    panel.grid = element_blank(), 
    panel.border = element_rect(color = "black", size = 1), 
    plot.margin = margin(1, 1, 1, 1, "cm"), 
    axis.text.x = element_text(size = 10), 
    axis.text.y = element_text(size = 10), 
    axis.title = element_text(size = 12), 
    plot.title = element_text(hjust = 0.5, size = 14))

print(indicator_plot)

#Wilcoxon tests for each group
wilcox.test(LecArc~Type, data = indicator_table)  
wilcox.test(LecCor~Type, data = indicator_table)
wilcox.test(TriPoc~Type, data = indicator_table)
wilcox.test(CycStr~Type, data = indicator_table)
wilcox.test(MegVir~Type, data = indicator_table)
wilcox.test(PleAnd~Type, data = indicator_table)
wilcox.test(SimVet~Type, data = indicator_table)
wilcox.test(AspBri~Type, data = indicator_table)
wilcox.test(KerCoc~Type, data = indicator_table)
wilcox.test(KerTec~Type, data = indicator_table)
wilcox.test(NotAcu~Type, data = indicator_table)

library(dplyr)

p_values_df <- long_table %>%
  group_by(Species) %>%
  summarise(
    P_Value = if (n_distinct(Type) > 1) {
      wilcox.test(Abundance ~ Type, data = cur_data(), exact = FALSE)$p.value
    } else {
      NA_real_
    },
    .groups = "drop"
  ) %>%
  mutate(
    p_star = case_when(
      P_Value < 0.001 ~ "***",
      P_Value < 0.01  ~ "**",
      P_Value < 0.05  ~ "*",
      TRUE            ~ "ns"
    )
  )
summary_df <- long_table %>%
  group_by(Species, Type) %>%  # Type = "garden" / "public"
  summarise(
    n   = sum(!is.na(Abundance)),
    mean_Abundance = mean(Abundance, na.rm = TRUE),
    se_Abundance   = sd(Abundance, na.rm = TRUE) / sqrt(n),
    .groups = "drop"
  )
