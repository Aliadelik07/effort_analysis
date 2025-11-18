#importing modules =====================
library(readr)
library("readxl")
library(ggrepel)
require(ggplot2)
library(investr)
library(dplyr)
library(vroom)
library(vars)
library(tseries)
library(sjPlot)
library(patchwork) 
library(lmerTest)
library(mgcv)


#block_analysis ---------------------------------
# this function compute the Evoke Pupillary Response of 
# pupil size, microsaccade, blink, magnitude of each block 
# for all participants

# Min-Max normalization function
minmax_normalize <- function(x,a) {(x - min(a, na.rm = TRUE)) / (max(a, na.rm = TRUE) - min(a, na.rm = TRUE))}


# ----------------------- import after running the preprocessing pupil.R

# adding the participants info -------
sub_ids <- c("sub01", "sub06", "sub07", "sub08", "sub09","sub11","sub12")

# Initialize lists to store results for all participants
all_subjects_pupil <- list()
all_subjects_microsacc <- list()

# Loop through the participants ----------
for (isub in 1:length(sub_ids)) {
  
  sub <- sub_ids[isub]
  strategy <- 'rolling'
  
  # Read pupil data
  df <- read.csv(paste0("/Volumes/x9/INITIAL_DATABASE_MONEY/",sub,"/",sub,"-",strategy,"-test-pupil.csv"), encoding = "UTF-8")
  
  # Read behavioral file
  file_path <- paste0("/Volumes/x9/INITIAL_DATABASE_MONEY/", sub, "/", sub, "-", strategy, "-test.csv")
  first_line <- readLines(file_path, n = 1)
  sep <- if (grepl(";", first_line)) ";" else ","
  bf <- read.csv(file_path, sep = sep, encoding = "UTF-8")
  
  # Remove outliers above 3 SD
  df$psc[df$psc > (mean(df$psc, na.rm = TRUE) + 3 * sd(df$psc, na.rm = TRUE))] <- NA
  
  # Now normalize
  df$psc <- minmax_normalize(df$psc, df$psc)
  
  # Combine 10/20/30 with 9/11/12/13
  idx_main <- which(df$text %in% c("10", "20", "30"))
  idx_targets <- which(df$text %in% c("9", "11", "12", "13"))
  len <- min(length(idx_main), length(idx_targets))
  df$text[idx_main[1:len]] <- paste0(df$text[idx_main[1:len]], "_", df$text[idx_targets[1:len]])
  
  # Get unique stim values to process
  unique_stims <- na.omit(unique(df$text))
  unique_stims <- unique_stims[grepl("^(10|20|30)_", unique_stims)]
  
  # Initialize lists to store results for this subject
  pupil_subject <- list()
  microsacc_subject <- list()
  
  step_size <- 1000
  
  for (stim_val in unique_stims) {
    
    trial_indices <- which(df$text == stim_val)
    
    pupil_sizes <- vector("list", step_size + 1)
    microsacc <- vector("list", step_size + 1)
    
    for (j in 0:step_size) {
      pupil_sizes[[j+1]] <- mean(df$psc[trial_indices + j], na.rm = TRUE)
      microsacc[[j+1]] <- mean(df$ms[trial_indices + j], na.rm = TRUE)
    }
    
    pupil_subject[[stim_val]] <- pupil_sizes
    microsacc_subject[[stim_val]] <- microsacc
  }
  
  # Save subject results in the master lists
  all_subjects_pupil[[sub]] <- pupil_subject
  all_subjects_microsacc[[sub]] <- microsacc_subject
  
  # Progress bar
  cat('|', rep("#", isub), rep("-", length(sub_ids) - isub), '|\n', sep = "")
}

# Save results outside the loop
save(all_subjects_pupil, all_subjects_microsacc, file = "/Volumes/x9/INITIAL_DATABASE_MONEY/all_sub_pupil_EPR.RData")

#============================================= plotting =================

load("/Volumes/x9/INITIAL_DATABASE_MONEY/all_sub_pupil_EPR.RData")

library(ggplot2)
library(dplyr)
library(tidyr)
library(purrr)

# Define the main and target values
targets <- c("13", "12", "11", "9")
mains <- c("10", "20", "30")
time <- 0:1000

# ---- Combine data across all subjects ----
pupil_df <- data.frame()
ms_df <- data.frame()

for (sub in names(all_subjects_pupil)) {
  
  pupil_data <- all_subjects_pupil[[sub]]
  ms_data <- all_subjects_microsacc[[sub]]
  
  for (tgt in targets) {
    for (main in mains) {
      stim_val <- paste0(main, "_", tgt)
      
      # Pupil
      if (!is.null(pupil_data[[stim_val]])) {
        pupil_df <- rbind(
          pupil_df,
          data.frame(
            time = time,
            value = unlist(pupil_data[[stim_val]]),
            main = main,
            target = tgt,
            subject = sub
          )
        )
      }
      
      # Microsaccade
      if (!is.null(ms_data[[stim_val]])) {
        ms_df <- rbind(
          ms_df,
          data.frame(
            time = time,
            value = unlist(ms_data[[stim_val]]),
            main = main,
            target = tgt,
            subject = sub
          )
        )
      }
    }
  }
}

# Make target a factor for plotting order
pupil_df$target <- factor(pupil_df$target, levels = targets)
ms_df$target <- factor(ms_df$target, levels = targets)

#----- DOWNSAMPLING AND SMOOTHING -------
# converting to time and hz
pupil_df$time <- round(pupil_df$time/500,1)
pupil_agg <- pupil_df %>%
  group_by(time, main, target, subject) %>%
  summarize(value = mean(value, na.rm = TRUE))

ms_df$time <- round(ms_df$time/500,1)
ms_agg <- ms_df %>%
  group_by(time, main, target, subject) %>%
  summarize(value = mean(value, na.rm = TRUE)*100)


# ---- PUPIL GROUP PLOT ----
ggplot(pupil_agg, aes(x = time, y = value, color = main, group = interaction(main, subject))) +
  stat_summary(fun = mean, geom = "line", aes(group = main), size = 0.5) +
  stat_summary(
    fun.data = function(x) {
      mean_val <- mean(x, na.rm = TRUE)
      sd_val <- sd(x, na.rm = TRUE)
      ymin <- max(min(x, na.rm = TRUE), mean_val - 1.96*sd_val / sqrt(length(x)))
      ymax <- min(max(x, na.rm = TRUE), mean_val + 1.96*sd_val / sqrt(length(x)))
      return(data.frame(y = mean_val, ymin = ymin, ymax = ymax))
    },
    geom = "ribbon",
    aes(fill = main, group = main),
    alpha = 0.2,
    color = NA
  ) +
  facet_wrap(~target, ncol = 2) +
  labs(title = "Group-level Pupil Size (%)",
       x = "Time (ms)", y = "Normalized Pupil Size") +
  scale_color_manual(values = c("10" = "blue", "20" = "green" , "30" = "red")) +
  scale_fill_manual(values = c("10" = "blue", "20" = "green" , "30" = "red")) +
  theme_minimal(base_size = 14)


# ---- MICROSACCADE GROUP PLOT ----


# Aggregate across subjects
ms_mean <- ms_agg %>%
  group_by(target, main, time) %>%
  summarise(
    mean_value = mean(value, na.rm = TRUE),
    sd_value = sd(value, na.rm = TRUE),
    n = dplyr::n(),
    se_value = sd_value / sqrt(n)
  ) %>%
  ungroup()

# ---- MICROSACCADE GROUP PLOT ----
ggplot(ms_mean, aes(x = time, y = mean_value, color = main)) +
  geom_smooth(method = "loess", span = 0.3, se = TRUE, size = 0.5) +
  #geom_ribbon(aes(ymin = mean_value - se_value, ymax = mean_value + se_value, fill = main),alpha = 0.2, color = NA) +
  facet_wrap(~target, ncol = 2) +
  labs(title = "Group-level Microsaccade (mean ± SE)",
       x = "Time (ms)", y = "Microsaccade Rate (Hz)") +
  scale_color_manual(values = c("10" = "blue", "20" = "green", "30" = "red")) +
  scale_fill_manual(values = c("10" = "blue", "20" = "green", "30" = "red")) +
  theme_minimal(base_size = 14) + ylim(0, 1)
