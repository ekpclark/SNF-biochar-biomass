

# SNF BIOCHAR BIOMASS CALCULATIONS
# Erin Clark 
# 12/3/2026


# Description: This code follows simplified steps from Westfall. et al 2024 
# to predict total tree biomass and carbon from height and diameter measurements
# collected in the SNF by John D. and others. 



# Set Up ------------------------------------------------------------------
library(tidyr)
library(dplyr)
library(ggplot2)
library(readr)


# Read in and format Overstory Data 
# This file is from the "Tree Information with Analysis" tab of John Ds original excel file "SNF_Forest_Inventory_Overstory_Plot_Data_with_ALS_Data" 
# I replaced all the spaces in column headings with _ to avoid errors in coding but otherwise left eveything the same!

snf_original <- read.csv("data/SNF_Forest_Inventory_Overstory_Plot_Data_with_ALS_Data.csv")


# Create Species List from SNF Data
snf_species <-  snf_original %>% distinct(Common_Name,USFS_Species_Code, USDA_PLANTS_Species_Code)%>% 
  rename(USDA_species = USDA_PLANTS_Species_Code)             




# Read in Coefficients for predicting total tree biomass based on FIA species code (SPCD) 
# Coefficients are found in Supplementary Table S8a from Westfall 2024

tree_biomass_coef <- read.csv("WO-GTR-104-Supp1_subset/Table S8a_total_biomass_coefs_spcd.csv")



# Extract Coefficients for SNF species in Warm Continental Division (210) 
# For some species there are no coefficients for warm continental specifically, 
# In this case the coefficients with no specified division are selected. 

tree_biomass_coef <- tree_biomass_coef %>% 
  rename(USFS_Species_Code = SPCD) %>%                # Rename Columns to match SNF data
  right_join(snf_species) %>%                           # Join with SNF Data to drop unnecessary species
  filter( DIVISION %in% c("210", '')) %>%               # Only keep desired divisions, or coefficient for unspecified divisions
  arrange(USFS_Species_Code, desc(DIVISION)) %>%        # The next three lines filter out coefficients for unspecied divisions IF coefficients for the desired division are available.
  filter(!duplicated(USFS_Species_Code)) %>% 
  dplyr::select(-c(STDORGCD, a1, c1)) 
  





# Format Overstory Data ---------------------------------------------------
# Drop unnecessary columns and simplify column names
snf_trees <- snf_original %>% 
  select(Stand_and_Plot_Identifer, 
         Tree_Number, 
         USFS_Species_Code, 
         MN_DNR_Tree_Status_Codes, 
         Diameter_Breast_Height, 
         Height, 
         Total_Aboveground_Biomass) %>% 
  rename(
    Plot = Stand_and_Plot_Identifer,
    Status = MN_DNR_Tree_Status_Codes,
    DBH = Diameter_Breast_Height, 
    JD_Biomass = Total_Aboveground_Biomass) 
  

# Merge tree data with equations perimeters.
snf_trees <- full_join(snf_trees, tree_biomass_coef)








# Functions for all Equation Structures ----------------------------------------------------
# See Westfall 2024 for more info regarding equation structure and selection
# Identify the equations forms need for the species in the SNF data
unique(tree_biomass_coef$model) 


# Write R Functions to apply those equations 
# Names of coefficients must match those is the Westfall tables. 
# DBH = Diameter at breast height should be in inches
# Height = tree height in feet

# Equation 1 
westfall_eq1 <- function(data){
  biomass <- data %>% 
    mutate(biomass = a * (DBH^b) * (Height^c))
  return(biomass) 
}


# Equation 2
westfall_eq2 <- function(data){
  data_segment <- data %>% 
    mutate(k=ifelse(USFS_Species_Code > 300, 11, 9)) %>% 
    mutate(segment = case_when(
      USFS_Species_Code > 300 & DBH < k ~ "small", 
      USFS_Species_Code > 300 & DBH >= k ~ "large", 
      USFS_Species_Code < 300 & DBH < k ~ "small", 
      USFS_Species_Code < 300 & DBH >= k ~ "large", 
      TRUE ~ NA))
  
  small <- data_segment %>% 
    filter(segment=="small") %>% 
    mutate(biomass = a * (DBH^b) * (Height^c))
      
  large <- data_segment %>% 
    filter(segment=="large") %>% 
    mutate(biomass = a * (k^(b-b1)) * (DBH^b1) * (Height^c))
  
  
  biomass <- full_join(small, large) %>% 
    select(-c("k", "segment"))
  
  return(biomass) 
}


# Equation 4
westfall_eq4 <- function(data){
  biomass <- data %>% 
    mutate(biomass = a * (DBH^b) * (Height^c) * (exp(1)^(-(b1*DBH))))
  return(biomass) 
}






# Calculate Biomass -------------------------------------------------------
# Subset tree data be the equation form necessary for biomass calculations. 
# And use equations above to calculate biomass. 

# Note that coeficients and equations inputs must be correctly named for functions to operate. 
# Names of coefficients must match those is the Westfall tables. 
# DBH = Diameter at breast height in inches
# Height = Tree height in feet


tree_eq1 <- subset(snf_trees, model==1)
tree_eq1 <- westfall_eq1(tree_eq1)


tree_eq2 <- subset(snf_trees, model==2)
tree_eq2 <- westfall_eq2(tree_eq2)

tree_eq4 <- subset(snf_trees, model==4)
tree_eq4 <- westfall_eq4(tree_eq4)


# Format All Tree Biomass Data

snf_biomass <- bind_rows(tree_eq1, tree_eq2, tree_eq4) %>% 
  select(-c(DIVISION:c))



# Compare to JD Biomass ---------------------------------------------------
# Correct formatting 
snf_biomass_plot <- snf_biomass %>% 
  filter(JD_Biomass != "#NUM!") %>% 
  mutate(JD_Biomass = parse_number(JD_Biomass)) %>% 
  rename(Westfall_Biomass = biomass)

ggplot(snf_biomass_plot, aes(x=JD_Biomass, y=Westfall_Biomass, color=Common_Name))+
  geom_point()+
  theme_bw()+theme(panel.grid.major = element_blank(), 
                   panel.grid.minor = element_blank(), 
                   legend.position = "none")+
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "black", size=0.8)+
  facet_wrap(~Common_Name, scales="free")+
  labs(y="Westfall Biomass (lb)")+
  expand_limits(y = 0, x=0)







# Calculate Carbon Mass ---------------------------------------------------












