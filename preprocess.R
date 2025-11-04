# load package
library(sjPlot)
library(dplyr)
library(broom)

# Read data
data <- read.csv('raw_data.csv')
fsq <- read.csv('fsq.csv') 

# Combine uncorrected cog score on top of if 
merged_df <- merge(data, fsq, by = "Identifiers")

merged_df <- subset(merged_df, merged_df$Has_Diagnosis==0)
merged_df <- subset(merged_df, merged_df$PreInt_TxHx.Past_DX==0)

df <- merged_df[, c("Barratt.Barratt_Total", "Barratt.Barratt_Total_Edu",
               "Barratt.Barratt_Total_Occ", "FSQ.FSQ_04","FSQ.FSQ_02",
               "FSQ.FSQ_03","FSQ.FSQ_06", "FSQ.FSQ_08", 
              "PPS.PPS_F_Score",  "PPS.PPS_M_Score", "PhenX_Neighborhood.PhenX_NS_01",        
               "PhenX_Neighborhood.PhenX_NS_02", "PhenX_Neighborhood.PhenX_NS_03",        
               "Physical.Age", "Physical.Sex", "PreInt_Demos_Fam.Child_Ethnicity",
               "PreInt_Demos_Fam.Child_Race", "PreInt_EduHx.music",
              "NIH_Scores.NIH7_Card_P", "NIH_Scores.NIH7_Comp_P",
              "NIH_Scores.NIH7_Flanker_P" ,"NIH_Scores.NIH7_List_P", "NIH_Scores.NIH7_Pattern_P", 
              "NIH_final.NIH_Card_Sort_Age_Corr_Stnd","NIH_final.NIH_Flanker_Age_Corr_Stnd",
              "NIH_final.NIH_List_Sort_Age_Corr_Stnd", "NIH_final.NIH_Processing_Age_Corr_Stnd", 
              "WIAT.WIAT_LCODC_P", "WIAT.WIAT_LCRV_P", 
              "WIAT.WIAT_LC_P", "WIAT.WIAT_MP_P",                      
              "WIAT.WIAT_Num_P", "WIAT.WIAT_Pseudo_P",                  
              "WIAT.WIAT_RC_P" ,"WIAT.WIAT_Spell_P",                   
              "WIAT.WIAT_Word_P" , 
              "WISC.WISC_FRI_Percentile", 
              "WISC.WISC_PSI_Percentile", "WISC.WISC_VCI_Percentile",              
              "WISC.WISC_VSI_Percentile", "WISC.WISC_WMI_Percentile")]

# Change the column names
colnames(df) <- c("Barratt_Total", "Barratt_Total_Edu",
                  "Barratt_Total_Occ", "HHI", "FSQ_Q2", "FSQ_Q3",
                  "rent", "num_living", 
                  "PPS_F_Score", "PPS_M_Score", 
                  "PhenX_NS_01",  "PhenX_NS_02", "PhenX_NS_03",        
                  "Age", "Sex", "Ethnicity", "Race", "aftermusic",
                  "NIH7_card_p", "NIH7_comp_p" ,"NIH7_flanker_p", "NIH7_listsort_p",  
                  "NIH7_pattern_p", "NIH_cardsort_age_stnd", "NIH_flanker_age_stnd",
                  "NIH_listsort_age_stnd", "NIH_processing_age_stnd",
                  "WIAT_LCODC_P", "WIAT_LCRV_P", "WIAT_LC_P","WIAT_MP_P",                      
                  "WIAT_Num_P", "WIAT_Pseudo_P", "WIAT_RC_P" ,"WIAT_Spell_P",                   
                  "WIAT_Word_P", "WISC_FRI_P", "WISC_PSI_P", "WISC_VCI_P",
                  "WISC_VSI_P", "WISC_WMI_P")

# Put the puberty score into the categorical character, and convert 
# back to the numeric 
df <- df %>%
  mutate(puberty_stage = case_when(
    Sex == "M" & PPS_M_Score == 3 ~ 1,                      # Prepubertal
    Sex == "M" & PPS_M_Score %in% c(4, 5) ~ 2,              # Beginning Pubertal
    Sex == "M" & PPS_M_Score %in% c(6, 7, 8) ~ 3,           # Mid-Pubertal
    Sex == "M" & PPS_M_Score %in% c(9, 10, 11) ~ 4,         # Advanced Pubertal
    Sex == "M" & PPS_M_Score == 12 ~ 5,
    Sex == "F" & PPS_F_Score == 1 ~ 1,                      # Prepubertal
    Sex == "F" & PPS_F_Score %in% 2 ~ 2,              # Beginning Pubertal
    Sex == "F" & PPS_F_Score %in% 3 ~ 3,           # Mid-Pubertal
    Sex == "F" & PPS_F_Score %in% 4 ~ 4,         # Advanced Pubertal
    Sex == "F" & PPS_F_Score == 5 ~ 5 # Postpubertal
  ))

# convert everything except sex to numeric
df <- df %>%
  mutate(across(.cols = -Sex, ~as.numeric(as.character(.x))))

# sex coded M = 1 ; F = 2
df <- df %>%
  mutate(Sex = recode(Sex, "M" = 1, "F" = 2))

dfs <- df %>% select(-PPS_F_Score, -PPS_M_Score)

# Check the NA in the data
na_counts <- colSums(!is.na(dfs))

# Save the data file
write.csv(dfs, "final_data.csv")

df <- read.csv("final_data.csv")

# subset the data from 9 to 12.99
dfs <- subset(df, df$Age >= 9 & df$Age < 13)

# A total score can be obtained by computing the average of the three items. 
# Lower scores indicate more neighborhood safety.
dfs$phenx <- rowMeans(dfs[, c("PhenX_NS_01","PhenX_NS_02", 
                              "PhenX_NS_03")])

# Remove the unnecessary variable
dfs <- dfs %>% select(-X, -PhenX_NS_01,-PhenX_NS_02, -PhenX_NS_03)

# ---------------------------------- SES Composite Calculation -------------------------------
# Education Possible range 
dfs <- dfs %>%
  mutate(edu_group = case_when(
    Barratt_Total_Edu >= 3 & Barratt_Total_Edu < 6 ~ "Less than 7th grade",
    Barratt_Total_Edu >= 6 & Barratt_Total_Edu < 9 ~ "Junior High/Middle school (9th grade)",
    Barratt_Total_Edu >= 9 & Barratt_Total_Edu < 12 ~ "Partial high school (10th or 11th grade)",
    Barratt_Total_Edu >= 12 & Barratt_Total_Edu < 15 ~ "High school graduate",
    Barratt_Total_Edu >= 15 & Barratt_Total_Edu < 18 ~ "Partial college (at least one year)",
    Barratt_Total_Edu >= 18 & Barratt_Total_Edu < 21 ~ "College education",
    Barratt_Total_Edu == 21 ~ "Graduate degree",
    TRUE ~ NA_character_  # for values outside the expected range
  ))


dfs <- dfs %>%
  mutate(
    # Detailed education label
    Barratt_Edu_Label = case_when(
      Barratt_Total_Edu >= 3 & Barratt_Total_Edu < 6 ~ "Less than 7th grade",
      Barratt_Total_Edu >= 6 & Barratt_Total_Edu < 9 ~ "Junior High/Middle school (9th grade)",
      Barratt_Total_Edu >= 9 & Barratt_Total_Edu < 12 ~ "Partial high school (10th or 11th grade)",
      Barratt_Total_Edu >= 12 & Barratt_Total_Edu < 15 ~ "High school graduate",
      Barratt_Total_Edu >= 15 & Barratt_Total_Edu < 18 ~ "Partial college (at least one year)",
      Barratt_Total_Edu >= 18 & Barratt_Total_Edu < 21 ~ "College education",
      Barratt_Total_Edu == 21 ~ "Graduate degree",
      TRUE ~ NA_character_
    ),
    
    # Simplified education index
    Barratt_Edu_Index = case_when(
      Barratt_Total_Edu < 12 ~ 0,  # Less than high school
      Barratt_Total_Edu >= 12 & Barratt_Total_Edu < 18 ~ 1,  # High school, some college, associate’s
      Barratt_Total_Edu >= 18 & Barratt_Total_Edu < 21 ~ 2,  # Bachelor's degree
      Barratt_Total_Edu == 21 ~ 3,  # Graduate degree
      TRUE ~ NA_real_
    )
  )


# Employment range 
dfs <- dfs %>%
  mutate(employment_group = case_when(
    FSQ_Q2 == 0 & FSQ_Q3 == 0 ~ 0,
    FSQ_Q2 == 0 & FSQ_Q3 == 2 ~ 0,
    FSQ_Q2 == 0 & FSQ_Q3 == 1 ~ 1,
    FSQ_Q2 == 1 & FSQ_Q3 == 0 ~ 1,
    FSQ_Q2 == 1 & FSQ_Q3 == 1 ~ 1,
    FSQ_Q2 == 1 & FSQ_Q3 == 2 ~ 1
  ))

# HHI get lower and upper bounds
dfs <- dfs %>%
  mutate(HHI_LL = case_when(
    HHI == 1 ~ 10000,
    HHI == 2 ~ 20000,
    HHI == 3 ~ 30000,
    HHI == 4 ~ 40000,
    HHI == 5 ~ 50000,
    HHI == 6 ~ 60000,
    HHI == 7 ~ 70000,
    HHI == 8 ~ 80000,
    HHI == 9 ~ 90000,
    HHI == 10 ~ 100000,
    HHI == 11 ~ 150000
  ))

dfs <- dfs %>%
  mutate(HHI_UL = case_when(
    HHI == 0 ~ 9999,
    HHI == 1 ~ 19999,
    HHI == 2 ~ 29999,
    HHI == 3 ~ 39999,
    HHI == 4 ~ 49999,
    HHI == 5 ~ 59999,
    HHI == 6 ~ 69999,
    HHI == 7 ~ 79999,
    HHI == 8 ~ 89999,
    HHI == 9 ~ 99999,
    HHI == 10 ~ 149999
  ))

# Know the FPL based on the income number
dfs <- dfs %>%
  mutate(income_std = case_when(
    num_living == 1 ~ 15650,
    num_living == 2 ~ 21150,
    num_living == 3 ~ 26650,
    num_living == 4 ~ 32150,
    num_living == 5 ~ 37650,
    num_living == 6 ~ 43150,
    num_living == 7 ~ 48650,
    num_living == 8 ~ 54150,
    num_living == 9 ~ 59650
  ))

# Get FPL value LL and UL 
dfs <- dfs %>%
  mutate(
    # Calculate FPL percentages
    FPL_LL = (HHI_LL / income_std) * 100,
    FPL_UL = (HHI_UL / income_std) * 100,
    
    # Use average if both are available, otherwise fallback to whichever is available
    FPL_value = case_when(
      !is.na(FPL_LL) & !is.na(FPL_UL) ~ (FPL_LL + FPL_UL) / 2,
      !is.na(FPL_LL) ~ FPL_LL,
      !is.na(FPL_UL) ~ FPL_UL,
      TRUE ~ NA_real_
    ),
    
    # Categorize based on FPL_value
    FPL_category = case_when(
      FPL_value <= 100 ~ 0,
      FPL_value > 100 & FPL_value <= 200 ~ 1,
      FPL_value > 200 & FPL_value <= 400 ~ 2,
      FPL_value > 400 ~ 3,
      TRUE ~ NA_real_
    )
  )

# Rent vs own 
dfs <- dfs %>%
  mutate(
    rent_recode = case_when(
      rent == 1 ~ 0,  # Rent or no cash rent
      rent == 0 ~ 1,  # Own
      TRUE ~ NA_real_ # Choose not to disclose or missing
    )
  )

## Create SES composite score (index 1)
dfs <- dfs %>%
  mutate(
    SES_sum = rowSums(select(., FPL_category, rent_recode, employment_group, Barratt_Edu_Index), na.rm = TRUE)
  )

dfs <- dfs %>%
  mutate(
    SES_level = case_when(
      SES_sum >= 0 & SES_sum < 1 ~ 1,
      SES_sum >= 1 & SES_sum < 2 ~ 2,
      SES_sum >= 2 & SES_sum < 3 ~ 3,
      SES_sum >= 3 & SES_sum < 4 ~ 4,
      SES_sum >= 4 & SES_sum < 5 ~ 5,
      SES_sum >= 5 & SES_sum < 6 ~ 6,
      SES_sum >= 6 & SES_sum < 7 ~ 7,
      SES_sum >= 7 & SES_sum <= 8 ~ 8,
      TRUE ~ NA_real_
    )
  )

# Index 1
dfs <- dfs %>%
  mutate(
    SES = case_when(
      SES_level >= 1 & SES_level <= 3 ~ "Low",
      SES_level >= 4 & SES_level <= 6 ~ "Middle",
      SES_level >= 7 & SES_level <= 8 ~ "High",
      TRUE ~ NA_character_
    )
  )

# Check how many afterschool music 
dfs %>%
  group_by(SES, aftermusic) %>%
  summarise(count = n(), .groups = "drop")

write.csv(dfs, "data.csv")
