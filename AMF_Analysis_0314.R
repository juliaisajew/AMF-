library(readxl)
library(dplyr)
library(ggplot2)
library(stringr)
library(tidyr)
AMF <- read_xlsx("Data_Analysis_AMF.xlsx")

str(AMF)

AMF_clean <- AMF %>%
  mutate(
    Crop_clean = case_when(
      grepl("(?i)potato.*solanum tuber", Crop, perl = TRUE) ~ "Potato (Solanum tuberosum)",
      grepl("(?i)tomato.*solanum lycopersicum", Crop, perl = TRUE) ~ "Tomato (Solanum lycopersicum)",
      TRUE ~ Crop
    )
  )

AMF_clean <- AMF_clean %>%
  filter(Crop_clean != "Chinese potato (Solenostemon rotundifolius)")

unique(AMF_clean$Crop_clean)

#subset of only potato and tomato 
AMF_subset <- AMF_clean %>%
  filter(Crop_clean %in% c("Potato (Solanum tuberosum)", "Tomato (Solanum lycopersicum)"))

AMF_long <- AMF_clean %>%
  # Pivoting so that I have double the number of rows, one for control, one for treatment (so I can plot them)
  pivot_longer(cols = c(`Total Yield Control (t ha−1)`, `Total Yield Biostimulant (t ha−1)`),
               names_to = "Treatment_type", values_to = "Yield") %>% #creating new columns for the treatment and yield
  mutate(Treatment_type = ifelse(grepl("Control", Treatment_type), "Control", "Biostimulant"))

#field vs pot study

#filtering out potato and tomato for the long dataset
AMF_long_subset <- AMF_long %>%
  filter(Crop_clean %in% c("Potato (Solanum tuberosum)", "Tomato (Solanum lycopersicum)"))

#removing replicated control values

#Step 1: Dereplication 
#splitting the data, cleaning the controls, and putting it back together

# 1. Separate the treatments (keep all of them)
treatments <- AMF_long %>%
  filter(!grepl("Control", Colour_identity))

# 2. Separate the controls and remove exact duplicates 
# (Unique by DOI, Crop name, and the actual Yield value)
controls_clean <- AMF_long %>%
  filter(grepl("Control", Colour_identity)) %>%
  distinct(Reference, Crop_clean, Yield, .keep_all = TRUE)

# 3. Combine back into a new "Dereplicated" dataframe
AMF_dereplicated <- bind_rows(treatments, controls_clean)

nrow(treatments)
nrow(controls_clean)

#summary of what I removed 
original_n <- nrow(AMF_long)
new_n <- nrow(AMF_dereplicated)
cat("Data Cleaning Summary:\n",
    "Original rows:", original_n, "\n",
    "Dereplicated rows:", new_n, "\n",
    "Redundant control entries removed:", original_n - new_n, "\n")

#Step 3: Recalculating n values 

 n_counts_split <- AMF_dereplicated %>%
  group_by(Crop_clean, Colour_identity) %>%
  summarise(n = n(), .groups = 'drop') %>%
  # Use na.rm = TRUE to skip any missing yield values
  group_by(Crop_clean) %>%
  mutate(y_pos = max(AMF_dereplicated$Yield[AMF_dereplicated$Crop_clean == unique(Crop_clean)], na.rm = TRUE) * 1.1)

#Step 4: Regerate the graph 
ggplot(AMF_dereplicated, aes(x = Crop_clean, y = Yield, fill = Colour_identity)) +
  geom_boxplot(position = position_dodge(width = 0.8), outlier.shape = 1) +
  
  # labels + titles 
  labs(
    x = "Crop",
    y = "Yield (t ha-1)",
    title = "AMF Treatment Yield vs. Control by Crop Type"
  ) +
  
  # x axis labels
  scale_x_discrete(labels = function(x) paste0(x, "\n(Treatment | Control)")) +
  
  #fixing colour of the outliers 
  geom_boxplot(
    position = position_dodge(width = 0.8), 
    outlier.shape = 16,     # 16 is a solid circle
    outlier.colour = "black", 
    outlier.fill = "black",
    outlier.size = 1.5      # Optional: Adjust size if they look too big/small
  ) +
  
  # n-count labels 
  geom_text(
    data = n_counts_split,
    aes(x = Crop_clean, y = y_pos, label = paste0("n=", n), group = Colour_identity),
    position = position_dodge(width = 0.8),
    vjust = -0.5,
    size = 3.5,
    inherit.aes = FALSE
  ) +
  
  #color palette
  scale_fill_manual(values = c(
    "Eggplant (Solanum melongena).Control" = "#D8BFD8", 
    "Eggplant (Solanum melongena).Biostimulant" = "mediumorchid4", 
    "Pepper (Capsium annum).Control" = "#90EE90",
    "Pepper (Capsium annum).Biostimulant"   = "forestgreen",
    "Potato (Solanum tuberosum).Control"   = "#D2B48C", 
    "Potato (Solanum tuberosum).Biostimulant"   = "#C19A6B",
    "Tomato (Solanum lycopersicum).Control"   = "#FFA07A", 
    "Tomato (Solanum lycopersicum).Biostimulant"   = "#FF6347" 
  )) +
  
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 0, hjust = 0.5),
    plot.title = element_text(face = "bold")
  )

#now repeating the above with all of the other graphs 

AMF_subset_derep <- AMF_dereplicated %>%
  filter(Crop_clean %in% c("Potato (Solanum tuberosum)", "Tomato (Solanum lycopersicum)"))

AMF_subset_derep <- AMF_subset_derep %>%
  mutate(Colour_studytype = interaction(Crop_clean, `Study Type`, Treatment_type))

#potato pot studies are present but not in tons per hectare

n_counts_studytype <- AMF_subset_derep %>%
  group_by(Crop_clean, `Study Type`, Colour_studytype) %>%
  summarise(
    n = sum(!is.na(Yield)),  # count only non-NA rows
    y_pos = ifelse(n > 0, max(Yield, na.rm = TRUE) + 15, NA),
    .groups = "drop"
  ) %>%
  filter(n > 0)

#making the graph 

ggplot(AMF_subset_derep, aes(x = `Study Type`, y = Yield, fill = Colour_studytype)) +
  geom_boxplot(
    position = position_dodge(width = 0.8)
  ) +
  
  #n labels 
  geom_text(
    data = n_counts_studytype,
    aes(
      x = `Study Type`, 
      y = y_pos, 
      label = paste0("n=", n),
      group = Colour_studytype  
    ),
    position = position_dodge(width = 0.8), 
    vjust = -0.5,
    size = 3.5,
    inherit.aes = FALSE
  ) +
  
  facet_wrap(~ Crop_clean) +
  labs(
    x = "Study Type",
    y = "Yield",
    title = "AMF Treatment Yield vs Control by Study Type",
  ) +
  
  scale_x_discrete(labels = function(x) paste0(x, "\n(Treatment | Control)")) +
  
  scale_fill_manual(values = c(
    "Potato (Solanum tuberosum).Pot.Control"       = "sienna1", 
    "Potato (Solanum tuberosum).Pot.Biostimulant"   = "sienna4",
    "Potato (Solanum tuberosum).Field.Control"     = "olivedrab2", 
    "Potato (Solanum tuberosum).Field.Biostimulant" = "olivedrab4",
    "Tomato (Solanum lycopersicum).Pot.Control"     = "sienna1", 
    "Tomato (Solanum lycopersicum).Pot.Biostimulant" = "sienna4", 
    "Tomato (Solanum lycopersicum).Field.Control"   = "olivedrab2", 
    "Tomato (Solanum lycopersicum).Field.Biostimulant" = "olivedrab4" 
  )) +
  theme_minimal() +
  theme(legend.position = "none")

# remaking altitude graph 

#adding altitude category field 
AMF_subset_derep_alt <- AMF_subset_derep %>%
  filter(!is.na(`Altitude (m)`)) %>%
  mutate(Altitude_cat = case_when(
    `Altitude (m)` < 200 ~ "Low (<200 m)",
    `Altitude (m)` >= 200 & `Altitude (m)` < 800 ~ "Mid (200–800 m)",
    `Altitude (m)` >= 800 ~ "High (>800 m)"))

#making sure they appear in the right order 
AMF_subset_derep_alt <- AMF_subset_derep_alt %>%
  mutate(Altitude_cat = factor(Altitude_cat, 
                               levels = c("Low (<200 m)", "Mid (200–800 m)", "High (>800 m)")))

#adding a unique column to colopur them differently 
AMF_subset_derep_alt <- AMF_subset_derep_alt %>%
  mutate(Colour_altitude = interaction(Altitude_cat, Treatment_type))

#updating the n counts 
n_counts_derep_alt <- AMF_subset_derep_alt %>%
  group_by(Crop_clean, Altitude_cat, Colour_altitude) %>%
  summarise(
    n = sum(!is.na(Yield)),
    y_pos = ifelse(n > 0, max(Yield, na.rm = TRUE) + 15, NA),
    .groups = "drop"
  ) %>%
  filter(n > 0)

#remaking the graph 
ggplot(AMF_subset_derep_alt, aes(x = Altitude_cat, y = Yield, fill = Colour_altitude)) +
  geom_boxplot(
    position = position_dodge(width = 0.8)
  ) +
  
  # n labels
  geom_text(
    data = n_counts_derep_alt,
    aes(
      x = Altitude_cat, 
      y = y_pos, 
      label = paste0("n=", n),
      group = Colour_altitude  
    ),
    position = position_dodge(width = 0.8), 
    vjust = -0.5,
    size = 3.5,
    inherit.aes = FALSE
  ) +
  
  facet_wrap(~ Crop_clean) +
  labs(
    x = "Altitude Category",
    y = "Yield (t/ha)",
    title = "AMF Treatment Yield vs Control by Altitude"
  ) +
  
  scale_x_discrete(labels = function(x) paste0(x, "\n(Treatment | Control)")) +
  
  scale_fill_manual(values = c(
    "Low (<200 m).Control" = "orange1",
    "Low (<200 m).Biostimulant" = "darkorange2",
    "Mid (200–800 m).Control" = "lightblue1", 
    "Mid (200–800 m).Biostimulant" = "lightblue3", 
    "High (>800 m).Control" = "royalblue",
    "High (>800 m).Biostimulant" = "darkblue"
  )) +
  theme_minimal() +
  theme(legend.position = "none")

#now doing the same but with fertilizer presence 

#adding a unique column to colopur them differently 
AMF_subset_derep_fert <- AMF_subset_derep %>%
  filter(!is.na(`Chemical Fertilizer Presence`)) %>%
  mutate(Colour_fert = interaction(`Chemical Fertilizer Presence`, Treatment_type)) 

#updating counts 
n_counts_derep_fert <- AMF_subset_derep_fert %>%
  group_by(Crop_clean, `Chemical Fertilizer Presence`, Colour_fert) %>%
  summarise(
    n = sum(!is.na(Yield)),
    y_pos = ifelse(n > 0, max(Yield, na.rm = TRUE) + 15, NA),
    .groups = "drop"
  ) %>%
  filter(n > 0)                

#remaking the graph 
AMF_subset_derep_fert %>%
  ggplot(aes(x = `Chemical Fertilizer Presence`, y = Yield, fill = Colour_fert)) +
  geom_boxplot(
    position = position_dodge(width = 0.8)
  ) +
    # n labels
    geom_text(
      data = n_counts_derep_fert,
      aes(
        x = `Chemical Fertilizer Presence`, 
        y = y_pos, 
        label = paste0("n=", n),
        group = Colour_fert  
      ),
      position = position_dodge(width = 0.8), 
      vjust = -0.5,
      size = 3.5,
      inherit.aes = FALSE
    ) +
  facet_wrap(~ Crop_clean) +
  labs(
    x = "Chemical Fertilizer Presence",
    y = "Yield (t/ha)",
    title = "AMF Treatment Yield vs Control by Presence of Chemical Fertilizer"
  ) +
  
  scale_x_discrete(labels = function(x) paste0(x, "\n(Treatment | Control)")) + 
  
  scale_fill_manual(values = c(
    "Yes.Biostimulant" = "tomato3",
    "No.Biostimulant" = "slategrey", 
    "Yes.Control" = "tomato", 
    "No.Control" = "azure3"
  )) +
  theme_minimal() +
  theme(legend.position = "none")

# now repeat for irrigation 

#new colour x irrigation column 
AMF_subset_derep_irr <- AMF_subset_derep %>% 
  mutate(`Crop irrigation` = if_else(`Crop irrigation` == "yes", "Yes", `Crop irrigation`)) %>%
  filter(!is.na(`Crop irrigation`)) %>%
  filter(!is.na(Yield)) %>%
  mutate(Colour_irr = interaction(`Crop irrigation`, Treatment_type)) 

#fixing the n counts 
n_counts_derep_irr <- AMF_subset_derep_irr %>%
  group_by(Crop_clean, `Crop irrigation`, Colour_irr) %>%
  summarise(
    n = sum(!is.na(Yield)),
    y_pos = ifelse(n > 0, max(Yield, na.rm = TRUE) + 15, NA),
    .groups = "drop"
  )

#remaking the graph 
AMF_subset_derep_irr %>%
  ggplot(aes(x = `Crop irrigation`, y = Yield, fill = Colour_irr)) +
  geom_boxplot(
    position = position_dodge(width = 0.8)
  ) +
  # n labels
  geom_text(
    data = n_counts_derep_irr,
    aes(
      x = `Crop irrigation`, 
      y = y_pos, 
      label = paste0("n=", n),
      group = Colour_irr  
    ),
    position = position_dodge(width = 0.8), 
    vjust = -0.5,
    size = 3.5,
    inherit.aes = FALSE
  ) +
  facet_wrap(~ Crop_clean,) +
  labs(
    x = "Irrigation Presence",
    y = "Yield (t/ha)",
    title = "AMF Treatment Yield vs Control by Presence of Irrigation",
  ) +
  
  scale_x_discrete(labels = function(x) paste0(x, "\n(Treatment | Control)")) + 
  
  scale_fill_manual(values = c(
    "Yes.Biostimulant" = "royalblue4",
    "No.Biostimulant" = "lightblue3", 
    "Reduced.Biostimulant" = "royalblue", 
    "Yes.Control" = "royalblue3", 
    "No.Control" = "lightblue1",  
    "Reduced.Control" = "royalblue1"
  )) +
  theme_minimal() +
  theme(legend.position = "none")

# finally, last graph using soil pH 

#starting with creating categories of pH levels 
AMF_subset_derep_ph <- AMF_subset_derep %>%
  filter(!is.na(`Soil pH`)) %>%
  mutate(pH_cat = case_when(
    `Soil pH` < 5.5  ~ "Acidic (<5.5)",
    `Soil pH` < 6.5  ~ "Slightly Acidic (5.5-6.5)",
    `Soil pH` < 7.5  ~ "Neutral (6.5-7.5)",
    TRUE      ~ "Alkaline (>7.5)"
  )) %>%
  
  mutate(pH_cat = factor(pH_cat, levels = c(
    "Acidic (<5.5)", "Slightly Acidic (5.5-6.5)", 
    "Neutral (6.5-7.5)", "Alkaline (>7.5)"
  ))) %>% 

  filter(!is.na(pH_cat)) %>%
  filter(!is.na(Yield)) %>%
  mutate(Colour_pH = interaction(pH_cat, Treatment_type)) 

n_counts_derep_ph <- AMF_subset_derep_ph %>%
  group_by(Crop_clean, pH_cat, Colour_pH) %>%
  summarise(
    n = sum(!is.na(Yield)),
    y_pos = ifelse(n > 0, max(Yield, na.rm = TRUE) + 15, NA),
    .groups = "drop"
  ) %>%
  filter(n > 0)

ggplot(AMF_subset_derep_ph, aes(x = pH_cat, y = Yield, fill = Colour_pH)) +
  geom_boxplot(
    position = position_dodge(width = 0.8)
  ) +
  # n labels
  geom_text(
    data = n_counts_derep_ph,
    aes(
      x = pH_cat, 
      y = y_pos, 
      label = paste0("n=", n),
      group = Colour_pH  
    ),
    position = position_dodge(width = 0.8), 
    vjust = -0.5,
    size = 3.5,
    inherit.aes = FALSE
  ) +
  facet_wrap(~ Crop_clean) +
  labs(
    x = "Soil pH",
    y = "Yield (t/ha)",
    title = "AMF Treatment Yield vs Control by Soil pH"
  ) +
  
  scale_x_discrete(labels = function(x) paste0(x, "\n(Treatment | Control)")) + 
  
  scale_fill_manual(values = c(
    "Acidic (<5.5).Biostimulant" = "tomato",
    "Slightly Acidic (5.5-6.5).Biostimulant" = "goldenrod1", 
    "Neutral (6.5-7.5).Biostimulant" = "seagreen3", 
    "Alkaline (>7.5).Biostimulant" = "navyblue", 
    "Acidic (<5.5).Control" = "tomato3",
    "Slightly Acidic (5.5-6.5).Control" = "goldenrod", 
    "Neutral (6.5-7.5).Control" = "seagreen", 
    "Alkaline (>7.5).Control" = "royalblue4"
  )) +
  theme_minimal() +
  theme(legend.position = "none")

#making a new graph, multiple vs single amf species yield 

#prepping a new subset 
AMF_subset_species_comp <- AMF_subset_derep %>%
  # Filter out true NAs in all columns we are using
  filter(!is.na(is_multispecies), 
         !is.na(Yield), 
         !is.na(Treatment_type),
         !is.na(Crop_clean)) %>%
  
  # Filter out empty text strings (e.g., "") that aren't technically NA but look blank
  filter(is_multispecies != "", 
         Treatment_type != "") %>%
  
  # Create the "Single" vs "Multi" labels
  mutate(species_type = case_when(
    is_multispecies == "Multiple" ~ "Multi-Species",
    is_multispecies == "Single" ~ "Single Species",
    TRUE ~ NA_character_ 
  )) %>%
  
  # One final filter to catch any weirdness from the step above
  filter(!is.na(species_type)) %>%
  
  # "Drop Unused Levels" - this is the magic fix for the phantom NA bars!
  # It tells R: "If a category is empty, forget it ever existed."
  mutate(species_type = factor(species_type, levels = c("Single Species", "Multi-Species")),
         Crop_clean = factor(Crop_clean)) %>%
  
  # Create the color grouping
  mutate(Colour_Spec = interaction(species_type, Treatment_type, drop = TRUE))

# 2. Calculate n counts for the labels
n_counts_species <- AMF_subset_species_comp %>%
  group_by(Crop_clean, species_type, Colour_Spec) %>%
  summarise(
    n = sum(!is.na(Yield)),
    # Position the text slightly above the highest point in each group
    y_pos = if(n > 0) max(Yield, na.rm = TRUE) * 1.05 else NA, 
    .groups = "drop"
  ) %>%
  filter(n > 0)

# 3. Create the Plot
ggplot(AMF_subset_species_comp, aes(x = species_type, y = Yield, fill = Colour_Spec)) +
  geom_boxplot(
    position = position_dodge(width = 0.8)
  ) +
  # n labels
  geom_text(
    data = n_counts_species,
    aes(
      x = species_type, 
      y = y_pos, 
      label = paste0("n=", n),
      group = Colour_Spec  
    ),
    position = position_dodge(width = 0.8), 
    vjust = -0.5,
    size = 3.5,
    inherit.aes = FALSE
  ) +
  facet_wrap(~ Crop_clean) +
  labs(
    x = "AMF Inoculum Type",
    y = "Yield (t/ha)",
    title = "AMF Treatment Yield vs Control by AMF Inoculum Type"
  ) +
  
  # This part adds your custom subtitle to the X-axis labels
  scale_x_discrete(labels = function(x) paste0(x, "\n(Treatment | Control)")) + 
  
  # Keeping your manual colors
  scale_fill_manual(values = c(
    "Single Species.Biostimulant" = "seagreen3", 
    "Single Species.Control"      = "seagreen",
    "Multi-Species.Biostimulant"  = "navyblue", 
    "Multi-Species.Control"       = "royalblue4"
  )) +
  
  theme_minimal() +
  theme(
    legend.position = "none",  # Removes the legend
    strip.text = element_text(face = "bold") # Makes crop names pop
  )


