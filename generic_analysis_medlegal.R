install.packages(c("dplyr", "tidyverse", "eeptools", "readxl"))

  
library(dplyr)
library(tidyverse)
library(eeptools)
library(readxl)

# Assumes all files are in directory dir
dir <- "/Users/username/Downloads/normdata/"   # norm data path will be provided
FS6_Norm <- read_excel(paste0(dir,"FS6_Norm.xlsx"))
MGIControls <- read_excel(paste0(dir,"MGIControls.xlsx"))
oracle <- read_excel(paste0(dir,"datescan_oracle.xlsx"))

# please change the file paths and names according to your project
subjectname_aseg_volume <- read.delim("~/Desktop/projects/subjectname/fs_stats_csv/subjectname_aseg_volume.csv")
subjectname_aparc_lh <- read.delim("~/Desktop/projects/subjectname/fs_stats_csv/subjectname_lh_aparc_volume.csv")
subjectname_aparc_rh <- read.delim("~/Desktop/projects/subjectname/fs_stats_csv/subjectname_rh_aparc_volume.csv")

# Merge Norm Data with MGIControls, FS6Norm, and oracle scan date
Norm_Data_pre <- MGIControls %>% 
  inner_join(FS6_Norm) %>% 
  mutate(scanid = as.character(scanid))
Norm_Data <- oracle %>% 
  inner_join(Norm_Data_pre)

# Create age of scan variable 
# Make R read variables as Dates
Norm_Data$dob <- as.Date(Norm_Data$dob)
Norm_Data$DOSCAN <- as.Date(Norm_Data$DOSCAN)

# Create scanage variable
Norm_Data$ScanAge <- age_calc(Norm_Data$dob, Norm_Data$DOSCAN, units = "years", precise = TRUE)

# Remove duplicates when variables are present in multiple data sets
ClientData_Merge <- bind_cols(subjectname_aparc_lh %>% select(-eTIV), 
                              subjectname_aparc_rh %>% select(-BrainSegVolNotVent,-eTIV), 
                              subjectname_aseg_volume %>% select(-BrainSegVolNotVent)) %>% 
  select(-`Measure.volume`,-rh.aparc.volume,-lh.aparc.volume)

# Create variable for Age and Sex (1=male, 2=female)
ClientData_Merge$sex <- 1   # manual addition
ClientData_Merge$age <- 99  # manual addition

# Create age groups from scan age variable
Norm_Data <- Norm_Data %>% 
  mutate(agegroup = case_when(age < 99 & age > 30 ~ "over 30",
                              TRUE ~ "Not over 30"))

# Norm data has an extra X in front of the Ventricle columns -- remove it
colnames(Norm_Data) <- str_replace_all(colnames(Norm_Data),
                                       pattern = "^X([[:digit:]]..\\.Ventricle)",
                                       replacement = "\\1")
colnames(ClientData_Merge) <- str_replace_all(colnames(ClientData_Merge),
                                              pattern = "^X([[:digit:]]..\\.Ventricle)",
                                              replacement = "\\1")

# Create vectors which put regions into lobes
frontal <- c("lateralorbitofrontal","medialorbitofrontal","caudalmiddlefrontal","frontalpole","paracentral","parsopercularis","parsorbitalis","parstriangularis","precentral","rostralmiddlefrontal","superiorfrontal")
rh_frontal <- paste0("rh_",frontal,"_volume")
lh_frontal <- paste0("lh_",frontal,"_volume")

temporal <- c("bankssts","entorhinal","fusiform","inferiortemporal","middletemporal","superiortemporal","temporalpole","transversetemporal")
rh_temporal <- paste0("rh_",temporal,"_volume")
lh_temporal <- paste0("lh_",temporal,"_volume")

parietal <- c("inferiorparietal","postcentral","precuneus","superiorparietal","supramarginal")
rh_parietal <- paste0("rh_",parietal,"_volume")
lh_parietal <- paste0("lh_",parietal,"_volume")

occipital <- c("cuneus","lateraloccipital","lingual","pericalcarine")
rh_occipital <- paste0("rh_",occipital,"_volume")
lh_occipital <- paste0("lh_",occipital,"_volume")

cingulate <- c("caudalanteriorcingulate","isthmuscingulate","posteriorcingulate","rostralanteriorcingulate")
rh_cingulate <- paste0("rh_",cingulate,"_volume")
lh_cingulate <- paste0("lh_",cingulate,"_volume")

limbic <- c("Amygdala","Hippocampus","insula","parahippocampal","Accumbens")
right_limbic <- c("Right.Amygdala","Right.Hippocampus","rh_insula_volume","rh_parahippocampal_volume","Right.Accumbens.area")
left_limbic <- c("Left.Amygdala","Left.Hippocampus","lh_insula_volume","lh_parahippocampal_volume","Left.Accumbens.area")

right_bg <- c("Right.Thalamus.Proper","Right.Caudate","Right.Putamen","Right.Pallidum")
left_bg <- c("Left.Thalamus.Proper","Left.Caudate","Left.Putamen","Left.Pallidum")

cc <- c("CC_Posterior","CC_Mid_Posterior","CC_Central","CC_Mid_Anterior","CC_Anterior")

# Calculate means across lobes
ClientData_lobes <- ClientData_Merge %>% 
  rowwise() %>% 
  mutate(Frontal_right_mean = mean(c_across(cols = rh_frontal),na.rm = T)) %>% 
  mutate(Frontal_left_mean = mean(c_across(cols = lh_frontal),na.rm = T)) %>% 
  mutate(Temporal_right_mean = mean(c_across(cols = rh_temporal),na.rm = T)) %>% 
  mutate(Temporal_left_mean = mean(c_across(cols = lh_temporal),na.rm = T)) %>% 
  mutate(Parietal_right_mean = mean(c_across(cols = rh_parietal),na.rm = T)) %>% 
  mutate(Parietal_left_mean = mean(c_across(cols = lh_parietal),na.rm = T)) %>% 
  mutate(Occipital_right_mean = mean(c_across(cols = rh_occipital),na.rm = T)) %>% 
  mutate(Occipital_left_mean = mean(c_across(cols = lh_occipital),na.rm = T)) %>% 
  mutate(Cingulate_right_mean = mean(c_across(cols = rh_cingulate),na.rm = T)) %>% 
  mutate(Cingulate_left_mean = mean(c_across(cols = lh_cingulate),na.rm = T)) %>% 
  mutate(Limbic_right_mean = mean(c_across(cols = right_limbic),na.rm = T)) %>% 
  mutate(Limbic_left_mean = mean(c_across(cols = left_limbic),na.rm = T)) %>% 
  mutate(Basal_Ganglia_right_mean = mean(c_across(cols = right_bg),na.rm = T)) %>% 
  mutate(Basal_Ganglia_left_mean = mean(c_across(cols = left_bg),na.rm = T)) %>% 
  mutate(Corpus_Callosum_mean = mean(c_across(cols = cc),na.rm = T)) %>%
  ungroup()

# Calculate average and sd for each sex/age group, for all regions (including lobes)
Norm_Data_Final <- Norm_Data %>% 
  rowwise() %>% 
  mutate(Frontal_right_mean = mean(c_across(cols = rh_frontal),na.rm = T)) %>% 
  mutate(Frontal_left_mean = mean(c_across(cols = lh_frontal),na.rm = T)) %>% 
  mutate(Temporal_right_mean = mean(c_across(cols = rh_temporal),na.rm = T)) %>% 
  mutate(Temporal_left_mean = mean(c_across(cols = lh_temporal),na.rm = T)) %>% 
  mutate(Parietal_right_mean = mean(c_across(cols = rh_parietal),na.rm = T)) %>% 
  mutate(Parietal_left_mean = mean(c_across(cols = lh_parietal),na.rm = T)) %>% 
  mutate(Occipital_right_mean = mean(c_across(cols = rh_occipital),na.rm = T)) %>% 
  mutate(Occipital_left_mean = mean(c_across(cols = lh_occipital),na.rm = T)) %>% 
  mutate(Cingulate_right_mean = mean(c_across(cols = rh_cingulate),na.rm = T)) %>% 
  mutate(Cingulate_left_mean = mean(c_across(cols = lh_cingulate),na.rm = T)) %>% 
  mutate(Limbic_right_mean = mean(c_across(cols = right_limbic),na.rm = T)) %>% 
  mutate(Limbic_left_mean = mean(c_across(cols = left_limbic),na.rm = T)) %>% 
  mutate(Basal_Ganglia_right_mean = mean(c_across(cols = right_bg),na.rm = T)) %>% 
  mutate(Basal_Ganglia_left_mean = mean(c_across(cols = left_bg),na.rm = T)) %>% 
  mutate(Corpus_Callosum_mean = mean(c_across(cols = cc),na.rm = T)) %>%
  ungroup() %>% 
  relocate(ScanAge,.after = age) %>% 
  relocate(agegroup,.after = ScanAge) %>% 
  pivot_longer(cols = rh_bankssts_volume:last_col(),names_to = "Region",values_to = "Volume") %>% 
  group_by(sex,agegroup,Region) %>% 
  summarize(avg = mean(Volume,na.rm = T),sd = sd(Volume,na.rm = T),N = n()) 

# Merge norm data with the client's data; calculate Z-scores for client data
ClientData_final <- ClientData_lobes %>% 
  relocate(age) %>% 
  relocate(sex) %>% 
  mutate(agegroup = case_when(age < 99 & age > 30 ~ "over 30",TRUE ~ "Not over 30")) %>% # may need to change if you want to compare to a       different reference group
  relocate(agegroup,.after = age) %>% 
  pivot_longer(
    cols = lh_bankssts_volume:Corpus_Callosum_mean, 
    names_to = "Region", 
    values_to = "Volume"
  ) %>%
  left_join(Norm_Data_Final, by = c("sex","agegroup","Region")) %>%
  mutate(Volume_z = (Volume - avg)/sd) %>% 
  filter(!(Region %in% c("Left.WM.hypointensities","Right.WM.hypointensities","Left.non.WM.hypointensities","Right.non.WM.hypointensities","Right.vessel","Left.vessel","lhSurfaceHoles","rhSurfaceHoles","CortexVol","CerebralWhiteMatterVol"))) %>% # remove unwanted regions 
  mutate(Hemisphere = case_when(str_detect(Region,pattern = "^rh")|str_detect(Region,pattern = "^Right")|str_detect(Region,pattern = "_right_") ~ "Right",TRUE ~ "Left/Global")) %>% # add column for hemisphere
  mutate(Region = str_replace_all(Region,pattern = "^rh_|^lh_|^Right-|^Right.|^Left-|^Left.|^rh|^lh|_mean$|_right|_left",replacement = ""))  
#Remove hemisphere information in region since we now have a separate column for hemisphere designation



abbv_map <- data.frame(
  RoiOrder = c("CortexVol","CerebralWhiteMatterVol","EstimatedTotalIntraCranialVol",
               "Frontal","Temporal","Parietal","Occipital","Limbic","Basal_Ganglia",
               "Cingulate","Corpus_Callosum","frontalpole_volume","superiorfrontal_volume",
               "rostralmiddlefrontal_volume","caudalmiddlefrontal_volume",
               "lateralorbitofrontal_volume","medialorbitofrontal_volume",
               "paracentral_volume","parsopercularis_volume","parsorbitalis_volume",
               "parstriangularis_volume","precentral_volume","temporalpole_volume",
               "superiortemporal_volume","middletemporal_volume","inferiortemporal_volume",
               "bankssts_volume","entorhinal_volume","fusiform_volume",
               "transversetemporal_volume","superiorparietal_volume",
               "inferiorparietal_volume","precuneus_volume","supramarginal_volume",
               "postcentral_volume","cuneus_volume","lateraloccipital_volume",
               "lingual_volume","pericalcarine_volume","Amygdala","Hippocampus",
               "parahippocampal_volume","insula_volume","Accumbens.area","Caudate",
               "Thalamus.Proper","Putamen","Pallidum","caudalanteriorcingulate_volume",
               "rostralanteriorcingulate_volume","posteriorcingulate_volume",
               "isthmuscingulate_volume","CC_Anterior","CC_Mid_Anterior","CC_Central",
               "CC_Mid_Posterior","CC_Posterior","CSF","Lateral.Ventricle","Inf.Lat.Vent",
               "VentralDC","choroid.plexus","3rd.Ventricle","4th.Ventricle",
               "5th.Ventricle","WM.hypointensities","non.WM.hypointensities",
               "Optic.Chiasm","Cerebellum.White.Matter","Cerebellum.Cortex","Brain.Stem",
               "BrainSegVol","BrainSegVolNotVent","BrainSegVolNotVentSurf",
               "SubCortGrayVol","TotalGrayVol","SupraTentorialVol",
               "SupraTentorialVolNotVent","SupraTentorialVolNotVentVox","MaskVol",
               "BrainSegVol.to.eTIV","MaskVol.to.eTIV","SurfaceHoles"),
  
  abbs2 = c("Ctx","CbWm","TICv","FL","TL","PL","OL","LB","BG","CG","CC","FRP","SFG","RMF",
            "CmF","OrlFG","OrmFG","PrC","PrOp","PrOb","PrSt","PrG","TMP","STG","MTG","IT",
            "BKS","Ent","FuG","TTG","SPL","IP","Pcu","SMG","PoG","Cun","LO","LiG","PrCc",
            "AM","HP","PHG","INS","Acc","CD","TH","PT","Pd","ACgGc","ACgGr","PCgG","IsMC",
            "CC-1","CC-1m","CC-c","CC-2m","CC-2","CSF","Lt.Vt","I.Lt.Vt","VDC","ChPl","3V",
            "4V","5V","Wm.hyp","Nwm.hyp","OC","Crb-wm","Crb","BS","BSv","BSnv","Bsnv.s",
            "SCG","TtG","SpTt","SpTtnv","SpTtnvv","Msk","BSv.eTIV","Msk.eTIV","SH"),
  
  stringsAsFactors = FALSE
)


ClientData_final2 <- ClientData_final %>%
  left_join(abbv_map, by = c("Region" = "RoiOrder"))




ClientData_final2_missing<-ClientData_final2 %>%
  filter(is.na(abbs2)) %>%
  distinct(Region)




#abbv_map <- data.frame(Region = RoiOrder,Region_short = abbs2)

# Use command "View(abbv_map)" to ensure that all regions have the correct abbreviations

# Add abbreviated labels to data frame 
ClientData_final2 <- ClientData_final %>% 
  left_join(abbv_map, by = c("Region" = "RoiOrder")) %>% 
  rename(Region_short = abbs2) %>%  # Rename the abbreviation column
  mutate(Region_short = factor(Region_short, levels = abbv_map$abbs2)) 


# Create descriptive names for each abbreviation
descriptions <- c(
  "Cortex Volume","Cerebral White Matter Volume","Estimated Total IntraCranial Volume",
  "Frontal Lobe","Temporal Lobe","Parietal Lobe","Occipital Lobe","Limbic Area",
  "Basal Ganglia","Cingulate","Corpus Callosum","Frontal Pole","Superiorfrontal",
  "Rostralmiddlefrontal","Caudalmiddlefrontal","Lateralorbitofrontal","Medialorbitofrontal",
  "Paracentral","Parsopercularis","Parsorbitalis","Parstriangularis","Precentral",
  "Temporal Pole","Superiortemporal","Middletemporal","Inferiortemporal","Bankssts",
  "Entorhinal","Fusiform","Transversetemporal","Superiorparietal","Inferiorparietal",
  "Precuneus","Supramarginal","Postcentral","Cuneus","Lateraloccipital","Lingual",
  "Pericalcarine","Amygdala","Hippocampus","Parahippocampal","Insula","Accumbens Area",
  "Caudate","Thalamus","Putamen","Pallidum","Caudalanteriorcingulate","Rostralanteriorcingulate",
  "Posteriorcingulate","Isthmuscingulate","Corpus Callosum Anterior","Corpus Callosum Mid Anterior",
  "Corpus Callosum Central","Corpus Callosum Mid Posterior","Corpus Callosum Posterior",
  "Cerebral Spinal Fluid","Lateral Ventricle","Inferior Lateral Ventricle","VentralDC",
  "Choroid Plexus","3rd Ventricle","4th Ventricle","5th Ventricle","White Matter Hypointensities",
  "Non White Matter Hypointensities","Optic-Chiasm","Cerebellum White Matter","Cerebellum Cortex",
  "Brain Stem","BrainSegVol","BrainSegVolNotVent","BrainSegVolNotVentSurf","SubCortGrayVol",
  "TotalGrayVol","SupraTentorialVol","SupraTentorialVolNotVent","SupraTentorialVolNotVentVox",
  "MaskVol","BrainSegVol.to.eTIV","MaskVol.to.eTIV","SurfaceHoles"
)

# Combine abbreviations and descriptions into one string
caption_string <- paste(paste0(abbv_map$abbs2, " = ", descriptions), collapse = ", ")

# View the caption
cat(caption_string)

caption_string <- paste(paste0(abbv_map$abbs2, " = ", descriptions), collapse = ", ")

# Combine with your introductory text
cap <- paste(
  "Results are expressed as Z-scores relative to a comparison group of healthy males ages 30 years or older.", 
  caption_string
)








cap_wrapped <- str_wrap(cap, width = 200)
# Make plot
ClientData_final2 %>% 
  ggplot(aes(x = Region_short,y = Volume_z,color = Hemisphere)) + geom_point() + geom_line(aes(group = Hemisphere)) +          labs(x="Region",y="ZScore",color = "Hemisphere") +
  geom_rect(aes(xmin=0, xmax=Inf, ymin=-1, ymax=1), color= "light grey", alpha=.002) +
  geom_vline(xintercept = 3.5, color = "dark blue") +
  geom_vline(xintercept = 11.5, color = "dark blue") +
  geom_vline(xintercept = 22.5, color = "dark blue") +
  geom_vline(xintercept = 30.5, color = "dark blue") +
  geom_vline(xintercept = 35.5, color = "dark blue") +
  geom_vline(xintercept = 39.5, color = "dark blue") +
  geom_vline(xintercept = 44.5, color = "dark blue") +
  geom_vline(xintercept = 48.5, color = "dark blue") +
  geom_vline(xintercept = 52.5, color = "dark blue") +
  geom_vline(xintercept = 57.5, color = "dark blue") +
  geom_vline(xintercept = 67.5, color = "dark blue") +
  geom_vline(xintercept = 71.5, color = "dark blue") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 60, hjust = 1)) +
  labs(title = NULL, subtitle = "MRI Volumetric Values", caption = cap_wrapped) + 
  theme(plot.margin=unit(c(1,2,1.5,1.2),"cm"), plot.caption = element_text(hjust = 0)) +
  scale_y_continuous(breaks=seq(-3,8,1))


# Save the plot
ggsave("volumetric_analysis_plot.png", width = 14, height = 8, dpi = 300)