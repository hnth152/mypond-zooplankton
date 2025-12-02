#Set the color for the plot
mycols <- c("turquoise2","brown1") 

#load the library
library(MASS)
library(ggplot2)
library(emmeans)
library(DHARMa)
library(dplyr)
library(multcompView)
library(tidyr)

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

env <- read.delim("C:/Users/thuhu/OneDrive - Ökológiai Kutatóközpont/Projects/2022_Mypond/Manuscript/Data_December2024_Final/env.txt")
env$Pond.ID <- as.factor(env$Pond.ID)
env$Type <-  as.factor(env$Type)

env <- env %>%
  filter(!Pond.ID %in% c("BG001", "PW027", "GW023", "GW024"))


for (colname in colnames(env[,3:16])){
  env[[colname]] <- as.numeric(env[[colname]])}

# --- Prepare the data ---
abundance_data <-data
abundance_data$TotRot <- rowSums(abundance_data[ , c(4:74)])
abundance_data$TotCla <- rowSums(abundance_data[ , c(75:103)]) 
abundance_data$TotCop <- rowSums(abundance_data[ , c(104:126)])
abundance_data$Total <- rowSums(abundance_data[, c(4:126)])


data1 <- abundance_data %>% 
  gather(key = "group", value = 'abundance', -c(1:3)) 

dataRot <- data1[data1$group=="TotRot",]
dataCla <- data1[data1$group=="TotCla",]
dataCop <- data1[data1$group=="TotCop",]

dataternary <- abundance_data[,c(1,2,127:130)]

# Prepare the dataset
data_fish <- env %>%
  mutate(
    TotRot = dataternary$TotRot,
    TotCla = dataternary$TotCla,
    TotCop = dataternary$TotCop,
    Group = factor(paste(Type, ifelse(Fish == 0, "Absent", "Present"), sep = "_"))
  )

data_fish$Type <- factor(data_fish$Type, 
                         levels = c("Garden", "Public", "unknown"))

# Create Fish_factor (Present/Absent)
data_fish$Fish_factor <- factor(ifelse(data_fish$Fish == 0, "Absent", "Present"),
                                levels = c("Present", "Absent", "Unknown"))

# Create combined Type_Fish variable with desired order
# Ensure Type_Fish has desired order BEFORE model fitting
data_fish$Type_Fish <- factor(interaction(data_fish$Type, data_fish$Fish_factor, sep = "-"),
                              levels = c("Garden-Present", "Garden-Absent",
                                         "Public-Present", "Public-Absent",
                                         "unknown-Unknown"))

# --- Step 1: Check Poisson dispersion ---
glm_model_cop <- glm(TotCop ~ Type_Fish, family = poisson(link = "log"), data = data_fish)
dispersion_cop <- sum(residuals(glm_model_cop, type="pearson")^2) / df.residual(glm_model_cop)
print(paste("Dispersion (Copepods):", round(dispersion_cop, 3)))

# --- Step 2: Fit Negative Binomial model ---
nb_model_cop <- glm.nb(TotCop ~ Type_Fish, data = data_fish)
summary(nb_model_cop)

# 2b) Formal interaction test (equivalent info, but explicit)
nb_full  <- glm.nb(TotCop ~ Type * Fish_factor, data = data_fish)

summary(nb_full)

# --- Step 3: Residual diagnostics ---
sim_res_cop <- simulateResiduals(nb_model_cop)
plot(sim_res_cop)
testDispersion(sim_res_cop)

# --- Step 4: Estimated marginal means & pairwise comparisons ---
pairwise_cop <- emmeans(nb_model_cop, pairwise ~ Type_Fish, type = "response")
contrasts_cop <- as.data.frame(pairwise_cop$contrasts)
pairwise_cop
# Reorder contrasts based on factor levels
contrasts_cop <- contrasts_cop %>%
  mutate(contrast = factor(contrast, levels = unique(contrast))) %>%
  arrange(contrast)

print(contrasts_cop)


pred_means_cop <- emmeans(nb_model_cop, ~ Type_Fish, type = "response")
pred_means_cop <- as.data.frame(pred_means_cop)

pairwise_cop$emmeans
# --- Step 5: Compact letter display ---

# Extract p-values from emmeans contrasts
pvalues_cop <- c(
  0.0001,  # Garden-Present vs Garden-Absent
  0.0001,  # Garden-Present vs Public-Present
  0.0001,  # Garden-Present vs Public-Absent
  0.1777,  # Garden-Absent vs Public-Present
  0.9910,  # Garden-Absent vs Public-Absent
  0.0172)   # Public-Present vs Public-Absent

# Create named vector of p-values with comparison names in the correct order
names(pvalues_cop) <- c(
  "Garden_Present-Garden_Absent",
  "Garden_Present-Public_Present",
  "Garden_Present-Public_Absent",
  "Garden_Absent-Public_Present",
  "Garden_Absent-Public_Absent",
  "Public_Present-Public_Absent"
)
cld_cop <- multcompLetters(pvalues_cop, threshold = 0.05)
print("Copepods Letters:")
print(cld_cop$Letters)

#FOR CLADOCERA

# Ensure Type_Fish has desired order BEFORE model fitting
data_fish$Type_Fish <- factor(interaction(data_fish$Type, data_fish$Fish_factor, sep = "-"),
                              levels = c("Garden-Present", "Garden-Absent",
                                         "Public-Present", "Public-Absent",
                                         "unknown-Unknown"))

# --- Step 1: Check Poisson dispersion ---
glm_model_cla <- glm(TotCla ~ Type_Fish, family = poisson(link = "log"), data = data_fish)
dispersion_cla <- sum(residuals(glm_model_cla, type="pearson")^2) / df.residual(glm_model_cla)
print(paste("Dispersion (Cladocera):", round(dispersion_cla, 3)))

# --- Step 2: Fit Negative Binomial model ---
nb_model_cla <- glm.nb(TotCla ~ Type_Fish, data = data_fish)
summary(nb_model_cla)



# --- Step 3: Residual diagnostics ---
sim_res_cla <- simulateResiduals(nb_model_cla)
plot(sim_res_cla)
testDispersion(sim_res_cla)

# --- Step 4: Estimated marginal means & pairwise comparisons ---
pairwise_cla <- emmeans(nb_model_cla, pairwise ~ Type_Fish, type = "response")
contrasts_cla <- as.data.frame(pairwise_cla$contrasts)

# Reorder contrasts based on factor levels
contrasts_cla <- contrasts_cla %>%
  mutate(contrast = factor(contrast, levels = unique(contrast))) %>%
  arrange(contrast)

print(contrasts_cla)
pred_means_cla <- emmeans(nb_model_cla, ~ Type_Fish, type = "response")
pred_means_cla <- as.data.frame(pred_means_cla)

# --- Step 5: Compact letter display ---
pvalues_cla <- c(
  0.0001,  # Garden-Present vs Garden-Absent
  0.0001,  # Garden-Present vs Public-Present
  0.0001,  # Garden-Present vs Public-Absent
  0.9910,  # Garden-Absent vs Public-Present
  0.9910,  # Garden-Absent vs Public-Absent
  0.9910)   # Public-Present vs Public-Absent

# Create named vector of p-values with comparison names in the correct order
names(pvalues_cla) <- c(
  "Garden_Present-Garden_Absent",
  "Garden_Present-Public_Present",
  "Garden_Present-Public_Absent",
  "Garden_Absent-Public_Present",
  "Garden_Absent-Public_Absent",
  "Public_Present-Public_Absent"
)
cld_cla <- multcompLetters(pvalues_cla, threshold = 0.05)
print("Cladocera Letters:")
print(cld_cla$Letters)

#FOR ROTIFERA

# --- Step 1: Check Poisson dispersion ---
glm_model_rot <- glm(TotRot ~ Type_Fish, family = poisson(link = "log"), data = data_fish)
dispersion_rot <- sum(residuals(glm_model_rot, type="pearson")^2) / df.residual(glm_model_rot)
print(paste("Dispersion (Rotifers):", round(dispersion_rot, 3)))

# --- Step 2: Fit Negative Binomial model ---
nb_model_rot <- glm.nb(TotRot ~ Type_Fish, data = data_fish)
summary(nb_model_rot)

# --- Step 3: Residual diagnostics ---
sim_res_rot <- simulateResiduals(nb_model_rot)
plot(sim_res_rot)
testDispersion(sim_res_rot)

# --- Step 4: Estimated marginal means & pairwise comparisons ---
pairwise_rot <- emmeans(nb_model_rot, pairwise ~ Type_Fish, type = "response")
contrasts_rot <- as.data.frame(pairwise_rot$contrasts)

# Reorder contrasts based on factor levels
contrasts_rot <- contrasts_rot %>%
  mutate(contrast = factor(contrast, levels = unique(contrast))) %>%
  arrange(contrast)

print(contrasts_rot)
pred_means_rot <- emmeans(nb_model_rot, ~ Type_Fish, type = "response")
pred_means_rot <- as.data.frame(pred_means_rot)

# --- Step 5: Compact letter display ---
pvalues_rot <- c(
  0.4453,  # Garden-Present vs Garden-Absent
  0.9999,  # Garden-Present vs Public-Present
  0.0001,  # Garden-Present vs Public-Absent
  0.4503,  # Garden-Absent vs Public-Present
  0.1452,  # Garden-Absent vs Public-Absent
  0.0001)   # Public-Present vs Public-Absent

# Create named vector of p-values with comparison names in the correct order
names(pvalues_rot) <- c(
  "Garden_Present-Garden_Absent",
  "Garden_Present-Public_Present",
  "Garden_Present-Public_Absent",
  "Garden_Absent-Public_Present",
  "Garden_Absent-Public_Absent",
  "Public_Present-Public_Absent"
)
cld_rot <- multcompLetters(pvalues_rot, threshold = 0.05)
print("Rotifer Letters:")
print(cld_rot$Letters)

# ---- Custom colors ----
garden_colors <- c("TotRot" = "paleturquoise", 
                   "TotCla" = "turquoise",
                   "TotCop" = "turquoise4")
public_colors <- c("TotRot" = "rosybrown3", 
                   "TotCla" = "brown1",  
                   "TotCop" = "brown4")

custom_colors <- setNames(
  c(garden_colors, public_colors),
  c(paste0("garden_", names(garden_colors)),
    paste0("public_", names(public_colors)))
)

# ---- Plots ----
# TotCop
plot_cop <- ggplot(pred_means_cop, aes(x = Type_Fish, y = response, fill = Type_Fish)) +
  geom_bar(stat = "identity", color = "black") +
  geom_errorbar(aes(ymin = asymp.LCL, ymax = asymp.UCL), width = 0.2) +
  scale_fill_manual(values = custom_colors) +
  labs(x = "", y = "Predicted Copepoda abundance") +
  theme_minimal(base_size = 14) +
  theme(panel.border = element_rect(color = "black", fill = NA, size = 1),
        plot.title = element_text(hjust = 0.5),
        legend.position = "bottom")

plot_cop

plot_rot <- ggplot(pred_means_rot, aes(x = Type_Fish, y = response, fill = Type_Fish)) +
  geom_bar(stat = "identity", color = "black") +
  geom_errorbar(aes(ymin = asymp.LCL, ymax = asymp.UCL), width = 0.2) +
  scale_fill_manual(values = custom_colors, drop = FALSE) +
  labs(x = "", y = "Predicted Rotifera abundance") +
  theme_minimal(base_size = 14) +
  theme(panel.border = element_rect(color = "black", fill = NA, size = 1),
        plot.title = element_text(hjust = 0.5),
        legend.position = "bottom") 
plot_rot
# TotCla
plot_cla <- ggplot(pred_means_cla, aes(x = Type_Fish, y = response, fill = Type_Fish)) +
  geom_bar(stat = "identity", color = "black") +
  geom_errorbar(aes(ymin = asymp.LCL, ymax = asymp.UCL), width = 0.2) +
  scale_fill_manual(values = custom_colors, drop = FALSE) +
  labs(x = "", y = "Predicted Cladocera abundance") +
  theme_minimal(base_size = 14) +
  theme(panel.border = element_rect(color = "black", fill = NA, size = 1),
        plot.title = element_text(hjust = 0.5),
        legend.position = "bottom")

# ---- Combine plots ----
fish_abundance <- grid.arrange(plot_cop, plot_cla, plot_rot, ncol = 3)


# 2b) Formal interaction test (equivalent info, but explicit)
nb_full  <- glm.nb(TotCla ~ Type * Fish_factor, data = data_fish)
summary(nb_full)


library(dplyr)

sum_by <- data_fish %>%
  filter(!is.na(TotCop), !is.na(Type_Fish)) %>%
  group_by(Type_Fish) %>%
  summarise(total_TotCop = sum(TotCop), .groups = "drop")

sum_by
