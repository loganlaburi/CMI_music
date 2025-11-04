# load package
library(tidyverse)
library(ggplot2)
library(psych)
library(dplyr)
library(sjPlot)
library(corrplot)
library(tidyr)
library(emmeans)
library(mediation)
options("scipen"=999)

# load the data
data <- read.csv('data.csv')

# Recategorize the SES 
data <- data %>%
  mutate(
    SES_code = case_when(
      SES == "Low" ~ 1,
      SES == "Middle" ~ 2,
      SES == "High" ~ 3
    )
  )

data$SES_code <- as.factor(data$SES_code)
data$SES_code <-relevel(factor(data$SES_code), ref=2)

# List of cognitive outcome variables
cog_vars <- c("NIH7_card_p", "NIH7_flanker_p", "NIH7_listsort_p",
              "NIH7_pattern_p", "NIH_cardsort_age_stnd", "NIH_flanker_age_stnd",
              "NIH_listsort_age_stnd", "NIH_processing_age_stnd", "WIAT_LCODC_P",
              "WIAT_LCRV_P", "WIAT_LC_P", "WIAT_MP_P", "WIAT_Num_P", "WIAT_Pseudo_P",
              "WIAT_RC_P", "WIAT_Spell_P", "WIAT_Word_P", "WISC_FRI_P", "WISC_PSI_P",
              "WISC_VCI_P", "WISC_VSI_P", "WISC_WMI_P")

## ---------------- Chi-square test
df <- subset(data, !is.na(data$aftermusic)) # Eliminate NA in the afterschool_music
table <- table(df$aftermusic, df$SES)
chi_result <- chisq.test(table) # run chi-square 

## -------------------- Correlation
tab_corr(data[, c(14, 15, 17:37, 55)], p.numeric = TRUE, triangle = "lower", na.deletion = c("pairwise"))

## -------------------- Moderation
# Create an empty list to store summaries
summary_list <- list()

# Loop through each cognitive outcome to get Beta estimate and p-value 
for (var in cog_vars) {
  # Create formula
  formula <- as.formula(paste(var, "~ aftermusic * SES_code"))
  
  # Run linear model
  model <- lm(formula, data = data)
  
  # Extract summary coefficients
  summary_table <- summary(model)$coefficients
  
  # Convert to data frame
  summary_df <- as.data.frame(summary_table)
  
  # Rename columns
  colnames(summary_df) <- c("Estimate", "Std.Error", "t.value", "p.value")
  
  # Add term names and outcome variable
  summary_df$Term <- rownames(summary_df)
  summary_df$Outcome <- var
  
  # Reorder columns
  summary_df <- summary_df[, c("Outcome", "Term", "Estimate", "Std.Error", "t.value", "p.value")]
  
  # Append to list
  summary_list[[var]] <- summary_df
}

# Combine all summaries into one data frame
all_summaries <- do.call(rbind, summary_list)


# Initialize list to store model fit stats
fit_stats_list <- list()

# Loop through each cognitive outcome
for (var in cog_vars) {
  # Create formula
  formula <- as.formula(paste(var, "~ aftermusic * SES_code"))
  
  # Run linear model
  model <- lm(formula, data = data)
  model_summary <- summary(model)
  
  # Extract model fit statistics
  adj_r_squared <- model_summary$adj.r.squared
  f_stat <- model_summary$fstatistic[1]
  df1 <- model_summary$fstatistic[2]
  df2 <- model_summary$fstatistic[3]
  p_value <- pf(f_stat, df1, df2, lower.tail = FALSE)
  
  # Create data frame for this outcome
  fit_stats_df <- data.frame(
    Outcome = var,
    Adj.R2 = adj_r_squared,
    F.stat = f_stat,
    df1 = df1,
    df2 = df2,
    F.p.value = p_value
  )
  
  # Append to list
  fit_stats_list[[var]] <- fit_stats_df
}

# Combine all fit stats into one data frame
all_fit_stats <- do.call(rbind, fit_stats_list)


# ------------- MANOVA
# MANOVA
run_manova <- function(dvs, group_var, data) {
  # Ensure group variable is a factor
  data[[group_var]] <- as.factor(data[[group_var]])
  
  # Create formula for MANOVA
  formula_text <- paste("cbind(", paste(dvs, collapse = ", "), ") ~", group_var)
  formula <- as.formula(formula_text)
  
  # Run MANOVA
  manova_model <- manova(formula, data = data)
  
  # Wilks' Lambda test
  summary_results <- summary(manova_model, test = "Wilks")
  print(summary_results)
  
  return(manova_model)
}

# Post hoc  SES

# Post hoc Music
run_posthoc_music <- function(dv, data) {
  # Remove rows with NA in group or DV
  clean_data <- data %>%
    filter(!is.na(aftermusic), !is.na(.data[[dv]])) %>%
    mutate(aftermusic = as.factor(aftermusic))
  
  # Check if aftermusic has at least 2 levels
  if (n_distinct(clean_data$aftermusic) < 2) {
    warning(paste("Skipping", dv, "- aftermusic has fewer than 2 levels"))
    return(NULL)
  }
  
  # Fit ANOVA model
  formula <- as.formula(paste(dv, "~ aftermusic"))
  model <- lm(formula, data = clean_data)
  
  # Estimated marginal means
  emms <- emmeans(model, ~ aftermusic)
  emms_df <- as.data.frame(summary(emms))
  emms_df$DV <- dv
  
  # Tukey post hoc comparisons
  posthoc <- pairs(emms, adjust = "tukey")
  posthoc_df <- as.data.frame(summary(posthoc))
  posthoc_df$DV <- dv
  
  # Separate contrast into group1 and group2
  posthoc_df <- posthoc_df %>%
    separate(contrast, into = c("group1", "group2"), sep = " - ", remove = FALSE) %>%
    mutate(group1 = trimws(group1),
           group2 = trimws(group2),
           group1 = as.character(group1),
           group2 = as.character(group2))
  
  # Group-wise mean and SD
  group_stats <- clean_data %>%
    mutate(aftermusic = as.character(aftermusic)) %>%
    group_by(aftermusic) %>%
    summarise(
      Mean = mean(.data[[dv]], na.rm = TRUE),
      SD = sd(.data[[dv]], na.rm = TRUE),
      .groups = "drop"
    )
  
  # Join group stats
  posthoc_df <- posthoc_df %>%
    left_join(group_stats %>% rename(group1 = aftermusic, Mean1 = Mean, SD1 = SD), by = "group1") %>%
    left_join(group_stats %>% rename(group2 = aftermusic, Mean2 = Mean, SD2 = SD), by = "group2")
  
  # Return results
  list(
    EMMs_df = emms_df,
    PostHoc_df = posthoc_df
  )
}

# Dependent variables
nih7 <- c("NIH7_card_p", "NIH7_flanker_p", "NIH7_listsort_p", "NIH7_pattern_p")
nih <- c("NIH_cardsort_age_stnd","NIH_flanker_age_stnd",   
          "NIH_listsort_age_stnd","NIH_processing_age_stnd")
wiat <- c("WIAT_LCODC_P", "WIAT_LCRV_P","WIAT_LC_P",                   
          "WIAT_MP_P", "WIAT_Num_P", "WIAT_Pseudo_P",
          "WIAT_RC_P", "WIAT_Spell_P","WIAT_Word_P" )
wisc <- c("WISC_FRI_P", "WISC_PSI_P",        
          "WISC_VSI_P", "WISC_VCI_P",         
          "WISC_WMI_P")

## Run the MANOVA - SES
nih7_mod_ses <- run_manova(nih7, group_var = "SES", data = data)
nih_mod_ses <- run_manova(nih, group_var = "SES", data = data)
wiat_mod_ses <- run_manova(wiat, group_var = "SES", data = data)
wisc_mod_ses <- run_manova(wisc, group_var = "SES", data = data)

## Post hoc
posthoc_nih7 <- lapply(nih7, function(dv) run_posthoc(dv, data))
posthoc_nih <- lapply(nih, function(dv) run_posthoc(dv, data))
posthoc_wiat <- lapply(wiat, function(dv) run_posthoc(dv, data))
posthoc_wisc <- lapply(wisc, function(dv) run_posthoc(dv, data))

# Combine all post hoc results
combined_posthoc <- bind_rows(
  lapply(posthoc_nih7, function(x) x$PostHoc_df),
  lapply(posthoc_nih, function(x) x$PostHoc_df),
  lapply(posthoc_wiat, function(x) x$PostHoc_df),
  lapply(posthoc_wisc, function(x) x$PostHoc_df)
)

# Save the TXT file
write.csv(combined_posthoc_music, "posthoc_result.csv")


## Run the MANOVA - Music
nih7_mod_music <- run_manova(nih7, group_var = "aftermusic", data = data)
nih_mod_music <- run_manova(nih, group_var = "aftermusic", data = data)
wiat_mod_music <- run_manova(wiat, group_var = "aftermusic", data = data)
wisc_mod_music <- run_manova(wisc, group_var = "aftermusic", data = data)

#T-test as follow up
run_ttest_music <- function(dv, data) {
  # Clean data
  clean_data <- data %>%
    filter(!is.na(aftermusic), !is.na(.data[[dv]])) %>%
    mutate(aftermusic = as.factor(aftermusic))
  
  # Check for two groups
  if (n_distinct(clean_data$aftermusic) != 2) {
    warning(paste("Skipping", dv, "- aftermusic does not have exactly 2 levels"))
    return(NULL)
  }
  
  # Run t-test
  formula <- as.formula(paste(dv, "~ aftermusic"))
  ttest <- t.test(formula, data = clean_data)
  
  # Group-wise stats
  group_stats <- clean_data %>%
    group_by(aftermusic) %>%
    summarise(
      Mean = mean(.data[[dv]], na.rm = TRUE),
      SD = sd(.data[[dv]], na.rm = TRUE),
      N = n(),
      .groups = "drop"
    ) %>%
    mutate(aftermusic = as.character(aftermusic))
  
  # Format output
  result <- tibble(
    DV = dv,
    group1 = group_stats$aftermusic[1],
    group2 = group_stats$aftermusic[2],
    Mean1 = group_stats$Mean[1],
    SD1 = group_stats$SD[1],
    Mean2 = group_stats$Mean[2],
    SD2 = group_stats$SD[2],
    t = ttest$statistic,
    df = ttest$parameter,
    p = ttest$p.value,
    CI_lower = ttest$conf.int[1],
    CI_upper = ttest$conf.int[2]
  )
  
  return(result)
}

# Run the t-test function
ttest_nih7 <- lapply(nih7, function(dv) run_ttest_music(dv, data))
ttest_nih <- lapply(nih, function(dv) run_ttest_music(dv, data))
ttest_wiat <- lapply(wiat, function(dv) run_ttest_music(dv, data))
ttest_wisc <- lapply(wisc, function(dv) run_ttest_music(dv, data))

# Combine all results
combined_ttest_music <- bind_rows(ttest_nih7, ttest_nih, ttest_wiat, ttest_wisc)



## ------------------------ Figures 
# Violin Plot
data <- subset(data, !is.na(data$aftermusic))
data$aftermusic <- as.character(data$aftermusic)

ggplot(data, aes(x = aftermusic, y = NIH7_pattern_p, fill = aftermusic)) +
  geom_violin(trim = FALSE, alpha = 0.5) +
  geom_boxplot(width = 0.1, alpha = 0.8, color = "black", size = 1.2, 
               outlier.shape = 1) +
  geom_jitter(aes(color = aftermusic), width = 0.1, size = 2, alpha = 0.7) +
  scale_color_manual(values = scales::alpha(c("#f98100", "#5b1049"), 
                                            0.5)) +
  scale_fill_manual(values = c("0" = "#ffc689", "1" = "#ed9bd9")) +
  theme_classic()

# Define custom order for 'MesureType'
desired_order <- c("Low", "Middle", "High")  # Modify these based on your actual categories

# Reorder 'MesureType' to match the desired order
data$MesureType <- factor(data$SES, levels = desired_order)

ggplot(data, aes(x = aftermusic, y = WIAT_Word_P, fill = aftermusic)) +
  geom_violin(trim = FALSE, alpha = 0.5) +
  geom_boxplot(width = 0.1, alpha = 0.8, color = "black", size = 1.2, 
               outlier.shape = 1) +
  geom_jitter(aes(color = aftermusic), width = 0.1, size = 2, alpha = 0.7) +
  scale_color_manual(values = scales::alpha(c("#0d3339", "#661304", "#482a72"), 
                                            0.5)) +
  scale_fill_manual(values = c("Low" = "#67cada", "Middle" = "#f8816c", 
                               "High" = "#bfa9df")) +
  theme_classic()
