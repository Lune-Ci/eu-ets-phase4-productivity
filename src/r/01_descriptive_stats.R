
# 01_descriptive_stats.R
# Purpose: Generate Table 1 (Descriptive Statistics)

source("00_load_data.R")

cat("Generating Descriptive Statistics...\n")

# Select Variables
desc_vars <- c("ln_LP", "DID", "RD_Intensity", "Energy_Intensity")
if ("ETS_Exposure" %in% names(df)) desc_vars <- c(desc_vars, "ETS_Exposure")

# Calculate stats
desc_stats <- df %>%
  select(all_of(desc_vars)) %>%
  summarise(across(everything(), list(
    Obs = ~sum(!is.na(.)),
    Mean = ~mean(., na.rm = TRUE),
    Std_Dev = ~sd(., na.rm = TRUE),
    Min = ~min(., na.rm = TRUE),
    Max = ~max(., na.rm = TRUE)
  ))) %>%
  tidyr::pivot_longer(everything(), names_to = c("Variable", ".value"), names_pattern = "(.*)_(.*)")

# Create Flextable
ft_desc <- flextable(desc_stats) %>%
  theme_booktabs() %>%
  colformat_double(j = 3:6, digits = 3) %>%
  autofit() %>%
  set_caption("Table 1: Descriptive Statistics") %>%
  align(align = "center", part = "all") %>%
  align(j = 1, align = "left", part = "all")

# Output to Word
doc <- read_docx()
doc <- body_add_par(doc, "Empirical Analysis - Descriptive Statistics", style = "heading 1")
doc <- body_add_flextable(doc, ft_desc)

print(doc, target = "01_Descriptive_Statistics.docx")
cat("Saved to 01_Descriptive_Statistics.docx\n")
