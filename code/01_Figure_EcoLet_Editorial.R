###############################################################################
# Authors: 
#
# Alfredo Sanchez-Tojar (alfredo.tojar@gmail.com): original code

# Script first subsetted in December 2026

################################################################################
# Description of script and Instructions
################################################################################

# This script is to import the clean and one-row-per-study version of the data 
# collected by data editors to assess data and code sharing from papers 
# published between 2023 and 2025 at Ecology Letters. 

# The original data and complete processing will be part of a follow up study
# whose materials will be made fully available in the following GitHub 
# repository: https://github.com/ASanchez-Tojar/data_editor_FAIR_assessments

# The following script was develop to simply generate the figure for the EcoLet
# editorial

################################################################################
# Packages needed
################################################################################

# install.packages("pacman")
# load packages
pacman::p_load(dplyr,
               tidyverse,
               ggplot2,
               binom,
               stringr)

# cleaning up
rm(list = ls())

################################################################################
# Functions needed
################################################################################

# getting 95% CI for percentages

wilson_summary <- function(data, var) {
  
  tab <- table(data[[var]], useNA = "no")
  n_total <- sum(tab)
  
  data.frame(
    category = names(tab),
    n = as.numeric(tab)
  ) %>%
    mutate(
      variable = var,
      percent = round(n / n_total * 100, 1),
      ci = binom.confint(n, n_total, methods = "wilson"),
      lower = round(ci$lower * 100, 1),
      upper = round(ci$upper * 100, 1)
    ) %>%
    select(variable, category, n, percent, lower, upper, -ci)
}

################################################################################
# Data
################################################################################

# importing cleaned assessments
assessments.1row.analysis.DE <- read.csv("data/DE_Editorial_Eco_Let.csv", header=T)

head(assessments.1row.analysis.DE)

################################################################################
# Percentages
################################################################################

table(assessments.1row.analysis.DE$Data_Editor)


# start with the simple
vars_to_check <- c("Data_sharing", "Code_sharing", "Data_and_code_sharing",
                   "Data_dictionary_presence", "Code_instructions_presence")

results <- assessments.1row.analysis.DE %>%
  filter(!is.na(Data_Editor)) %>%
  group_by(Data_Editor) %>%
  group_modify(~ {
    
    bind_rows(
      lapply(vars_to_check, function(v) {
        wilson_summary(.x, v)
      })
    )
    
  }) %>%
  ungroup()

results

results_clean <- results %>%
  
  # keep only the "Yes" category (most interpretable)
  filter(category == "Yes") %>%
  
  # create formatted CI string
  mutate(value = paste0(percent, "% (", lower, "–", upper, ")")) %>%
  
  select(Data_Editor, variable, value) %>%
  
  # reshape wide
  pivot_wider(
    names_from = Data_Editor,
    values_from = value,
    names_prefix = "DE_"
  )

results_clean

################################################################################
# Figure
################################################################################

################################################################################
# Preparing data for figure
results_clean <- results[results$category=="Yes",]

# renaming
results_clean$Data_Editor <- ifelse(results_clean$Data_Editor=="Yes",
                                    "Data editing",
                                    "No data editing")

# proportion
results_clean$proportion <- results_clean$percent/100

results_clean$variable <- results_clean$variable %>%
  recode(
    Data_sharing = "Data sharing",
    Code_sharing = "Code sharing",
    Data_and_code_sharing =
      "Data AND Code sharing\n(reproducibility potential)",
    README_presence = "README present",
    Data_dictionary_presence =
      "Data dictionary\npresence",
    Code_instructions_presence =
      "Code instructions\npresence"
  )

# Order outcomes as they appear in results_clean
outcome_order <- results_clean$variable %>%
  recode(
    Data_sharing = "Data sharing",
    Code_sharing = "Code sharing",
    Data_and_code_sharing =
      "Code AND data sharing\n(reproducibility potential)",
    README_presence = "README present",
    Data_dictionary_presence =
      "Data dictionary present",
    Code_instructions_presence =
      "Code instructions present"
  )

results_clean <- results_clean %>%
  mutate(variable = factor(
    variable,
    levels = unique(outcome_order)
  ))

results_clean <- results_clean %>%
  mutate(Data_Editor = factor(
    Data_Editor,
    levels = c("Data editing", "No data editing")
  ))

################################################################################
# Generate grouped bar plot with 95% CIs
p <- ggplot(
  results_clean,
  aes(
    x = variable,
    y = proportion,
    fill = Data_Editor
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  geom_errorbar(
    aes(
      ymin = lower/100,
      ymax = upper/100
    ),
    position = position_dodge(width = 0.8),
    width = 0.18,
    linewidth = 0.6
  ) +
  scale_fill_manual(
    values = c(
      "Data editing" = "#0072B2",
      "No data editing" = "#999999"
    ),
    breaks = c("Data editing", "No data editing"),
    labels = c("Data editing", "No data editing")
  ) +
  scale_y_continuous(
    labels = scales::label_percent(accuracy = 1),
    breaks = seq(0, 1, by = 0.2),
    limits = c(0, 1),
    expand = expansion(
      mult = c(0, 0.02)
    )
  ) +
  labs(
    x = NULL,
    y = "Percentage of studies",
    fill = NULL
  ) +
  theme_classic(base_size = 14) +
  theme(
    axis.text.x = element_text(
      angle = 0,
      hjust = 0.5,
      vjust = 1
    ),
    legend.position = "top",
    panel.grid.major.y = element_line(
      colour = "grey90",
      linewidth = 0.3
    )
  )

print(p)

################################################################################
# Save high-resolution figure
ggsave(
  filename = "figures/Figure2.png",
  plot = p,
  width = 10,
  height = 6,
  dpi = 300
)


# > sessionInfo()
# R version 4.3.1 (2023-06-16 ucrt)
# Platform: x86_64-w64-mingw32/x64 (64-bit)
# Running under: Windows 10 x64 (build 19044)
# 
# Matrix products: default
# 
# 
# locale:
#   [1] LC_COLLATE=English_Germany.utf8  LC_CTYPE=English_Germany.utf8    LC_MONETARY=English_Germany.utf8
# [4] LC_NUMERIC=C                     LC_TIME=English_Germany.utf8    
# 
# time zone: Europe/London
# tzcode source: internal
# 
# attached base packages:
#   [1] stats     graphics  grDevices utils     datasets  methods   base     
# 
# other attached packages:
#   [1] binom_1.1-1.1   lubridate_1.9.4 forcats_1.0.0   stringr_1.5.1   purrr_1.2.1     readr_2.1.5    
# [7] tidyr_1.3.1     tibble_3.2.1    ggplot2_4.0.2   tidyverse_2.0.0 dplyr_1.1.4    
# 
# loaded via a namespace (and not attached):
#   [1] gtable_0.3.6       compiler_4.3.1     tidyselect_1.2.1   textshaping_1.0.0  systemfonts_1.2.1 
# [6] scales_1.4.0       R6_2.6.1           generics_0.1.3     pillar_1.10.1      RColorBrewer_1.1-3
# [11] tzdb_0.4.0         rlang_1.1.4        utf8_1.2.4         stringi_1.8.3      S7_0.2.1-1        
# [16] timechange_0.3.0   cli_3.6.1          withr_3.0.2        magrittr_2.0.3     grid_4.3.1        
# [21] rstudioapi_0.17.1  hms_1.1.3          lifecycle_1.0.4    vctrs_0.6.5        glue_1.8.0        
# [26] farver_2.1.2       ragg_1.3.3         pacman_0.5.1       tools_4.3.1        pkgconfig_2.0.3  