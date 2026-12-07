
# Install/Load required packages
if (!require("pacman")) install.packages("pacman", repos = "https://cloud.r-project.org")
pacman::p_load(readxl, dplyr, fixest, officer, flextable, magrittr, ggplot2, tidyr)

# Set paths
data_path <- "../Database/final_panel_data.xlsx"
output_file <- "Empirical_Analysis_Report_R.docx"

# 1. Load Data
cat("Loading data...\n")
df <- read_excel(data_path)

# 2. Data Preparation
# Ensure Entity is defined
if (!"Entity" %in% names(df)) {
  df$Entity <- paste(df$Country, df$NACE, sep = "_")
}

# Lags
df <- df %>%
  group_by(Entity) %>%
  arrange(Year) %>%
  mutate(
    RD_Intensity_Lag1 = lag(RD_Intensity, 1),
    RD_Intensity_Lag2 = lag(RD_Intensity, 2)
  ) %>%
  ungroup()

# Event Study Dummies
# Base year 2020 (omitted)
years <- sort(unique(df$Year))
for (y in years) {
  if (y >= 2018) {
    col_name <- paste0("DID_", y)
    df[[col_name]] <- ifelse(df$Year == y & df$Treated == 1, 1, 0)
  }
}

# 3. Helper Function for Word Tables (Three-line style)
create_word_table <- function(doc, models, model_names, title, var_map) {
  
  # Extract results using etable (fixest)
  # We use a custom extraction to match the Python output format perfectly
  
  # Get all unique variables
  all_vars <- c()
  # Priority
  priority <- c("DID", "RD_Intensity", "RD_Intensity_Lag1", "RD_Intensity_Lag2", "Energy_Intensity")
  
  # Extract coeffs and SEs
  res_list <- list()
  for (i in seq_along(models)) {
    m <- models[[i]]
    res <- summary(m)
    co <- coef(res)
    se <- se(res)
    pv <- pvalue(res)
    
    # Add vars to list
    vars <- names(co)
    # Filter out Intercept if needed, but we keep it usually
    all_vars <- unique(c(all_vars, vars))
    
    res_list[[i]] <- list(coef=co, se=se, pval=pv, nobs=nobs(m), r2=r2(m)["r2"], fstat=fitstat(m, "f")$f[[1]])
  }
  
  # Sort variables
  sorted_vars <- c()
  for (p in priority) {
    if (p %in% all_vars) sorted_vars <- c(sorted_vars, p)
  }
  # Add event study vars
  es_vars <- sort(grep("DID_20", all_vars, value=TRUE))
  sorted_vars <- c(sorted_vars, es_vars)
  # Add constant
  if ("(Intercept)" %in% all_vars) sorted_vars <- c(sorted_vars, "(Intercept)")
  
  # Build Data Frame for Table
  tbl_data <- data.frame(Variables = character(), stringsAsFactors = FALSE)
  # Initialize columns
  for (name in model_names) {
    tbl_data[[name]] <- character()
  }
  
  # Helper to format
  fmt_coef <- function(val, p) {
    stars <- ""
    if (p < 0.01) stars <- "***"
    else if (p < 0.05) stars <- "**"
    else if (p < 0.1) stars <- "*"
    return(sprintf("%.3f%s", val, stars))
  }
  fmt_se <- function(val) sprintf("(%.3f)", val)
  
  # Fill rows
  row_idx <- 1
  for (v in sorted_vars) {
    # Coef row
    disp_name <- ifelse(v %in% names(var_map), var_map[[v]], v)
    tbl_data[row_idx, 1] <- disp_name
    
    # SE row
    tbl_data[row_idx + 1, 1] <- ""
    
    for (i in seq_along(models)) {
      res <- res_list[[i]]
      if (v %in% names(res$coef)) {
        tbl_data[row_idx, i+1] <- fmt_coef(res$coef[[v]], res$pval[[v]])
        tbl_data[row_idx+1, i+1] <- fmt_se(res$se[[v]])
      } else {
        tbl_data[row_idx, i+1] <- ""
        tbl_data[row_idx+1, i+1] <- ""
      }
    }
    row_idx <- row_idx + 2
  }
  
  # Add Stats
  # Entity FE
  tbl_data[row_idx, 1] <- "Entity FE"
  tbl_data[row_idx, 2:(length(models)+1)] <- "Yes"
  row_idx <- row_idx + 1
  
  # Year FE
  tbl_data[row_idx, 1] <- "Year FE"
  tbl_data[row_idx, 2:(length(models)+1)] <- "Yes"
  row_idx <- row_idx + 1
  
  # Obs
  tbl_data[row_idx, 1] <- "Observations"
  for (i in seq_along(models)) {
    tbl_data[row_idx, i+1] <- format(res_list[[i]]$nobs, big.mark=",")
  }
  row_idx <- row_idx + 1
  
  # R2
  tbl_data[row_idx, 1] <- "R-squared"
  for (i in seq_along(models)) {
    tbl_data[row_idx, i+1] <- sprintf("%.3f", res_list[[i]]$r2)
  }
  row_idx <- row_idx + 1
  
  # F-stat
  tbl_data[row_idx, 1] <- "F-statistic"
  for (i in seq_along(models)) {
    tbl_data[row_idx, i+1] <- sprintf("%.3f", res_list[[i]]$fstat)
  }
  
  # Create Flextable
  ft <- flextable(tbl_data) %>%
    theme_booktabs() %>%
    autofit() %>%
    align(align = "center", part = "all") %>%
    align(j = 1, align = "left", part = "all") %>%
    set_caption(title) %>%
    add_footer_lines("Note: Robust standard errors in parentheses. *** p<0.01, ** p<0.05, * p<0.1.")
    
  # Add to doc
  doc <- body_add_flextable(doc, ft)
  doc <- body_add_par(doc, "", style = "Normal") # Spacer
  
  return(doc)
}

# Initialize Doc
doc <- read_docx()
doc <- body_add_par(doc, "Empirical Analysis Report (R Replication)", style = "heading 1")

# --- Table 1: Descriptive Statistics ---
cat("Generating Descriptive Statistics...\n")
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

# Create Flextable for Desc Stats
ft_desc <- flextable(desc_stats) %>%
  theme_booktabs() %>%
  colformat_double(j = 3:6, digits = 3) %>%
  autofit() %>%
  set_caption("Table 1: Descriptive Statistics") %>%
  align(align = "center", part = "all") %>%
  align(j = 1, align = "left", part = "all")

doc <- body_add_flextable(doc, ft_desc)
doc <- body_add_par(doc, "", style = "Normal")

# --- Table 2: Main Results ---
cat("Running Main Models...\n")
var_map <- list(
  "DID" = "DID (Treat x Post)",
  "RD_Intensity" = "R&D Intensity",
  "RD_Intensity_Lag1" = "R&D Intensity (t-1)",
  "RD_Intensity_Lag2" = "R&D Intensity (t-2)",
  "Energy_Intensity" = "Energy Intensity",
  "(Intercept)" = "Constant"
)

# Baseline
m1 <- feols(ln_LP ~ DID + RD_Intensity + Energy_Intensity | Entity + Year, data = df, cluster = "Entity")
# Lag 1
m2a <- feols(ln_LP ~ DID + RD_Intensity_Lag1 + Energy_Intensity | Entity + Year, data = df, cluster = "Entity")
# Lag 2
m2b <- feols(ln_LP ~ DID + RD_Intensity_Lag2 + Energy_Intensity | Entity + Year, data = df, cluster = "Entity")
# Robustness (No 2022)
m3 <- feols(ln_LP ~ DID + RD_Intensity + Energy_Intensity | Entity + Year, data = df[df$Year != 2022, ], cluster = "Entity")

doc <- create_word_table(
  doc,
  list(m1, m2a, m2b, m3),
  c("(1)\nBaseline", "(2)\nLagged R&D (t-1)", "(3)\nLagged R&D (t-2)", "(4)\nExcl. 2022"),
  "Table 2: Main Regression Results & Mechanism",
  var_map
)

# --- Table 3: Heterogeneity ---
cat("Running Heterogeneity Models...\n")
# Steel Subsample: Steel (C24) + All Controls (Treated=0)
control_nace <- unique(df$NACE[df$Treated == 0])
steel_sample <- df %>% filter(NACE == "C24" | NACE %in% control_nace)
m_steel <- feols(ln_LP ~ DID + RD_Intensity + Energy_Intensity | Entity + Year, data = steel_sample, cluster = "Entity")

# Elec Subsample
elec_sample <- df %>% filter(NACE == "D35" | NACE %in% control_nace)
m_elec <- feols(ln_LP ~ DID + RD_Intensity + Energy_Intensity | Entity + Year, data = elec_sample, cluster = "Entity")

doc <- create_word_table(
  doc,
  list(m1, m_steel, m_elec),
  c("(1)\nFull Sample", "(2)\nSteel (C24)", "(3)\nElec. (D35)"),
  "Table 3: Heterogeneity Analysis (Sectoral)",
  var_map
)

# --- Table 4: Event Study (Transposed) ---
cat("Running Event Study...\n")
# Create formula for event study
es_vars <- grep("DID_20", names(df), value=TRUE)
es_vars <- es_vars[es_vars != "DID_2020"] # Exclude base if present (it's not in vars usually if constructed carefully)
# My loop excluded 2020, so we are good.

fml_es <- as.formula(paste("ln_LP ~", paste(c(es_vars, "RD_Intensity", "Energy_Intensity"), collapse = " + "), "| Entity + Year"))
m_es <- feols(fml_es, data = df, cluster = "Entity")

# Create Transposed Table manually
# Extract ES coefs
res_es <- summary(m_es)
es_years <- c(2018, 2019, 2021, 2022, 2023) # 2020 is base
# My python code output 2018-2023 excluding 2020.
# Check what vars are in model
# es_vars in python: DID_2018, DID_2019, DID_2021, DID_2022, DID_2023 (DID_2020 excluded)

# Build DF
es_data <- data.frame(
  Metric = c("Coef.", "Std. Err."),
  stringsAsFactors = FALSE
)

for (y in es_years) {
  v <- paste0("DID_", y)
  if (v %in% names(coef(res_es))) {
    c_val <- coef(res_es)[[v]]
    p_val <- pvalue(res_es)[[v]]
    se_val <- se(res_es)[[v]]
    
    stars <- ""
    if (p_val < 0.01) stars <- "***"
    else if (p_val < 0.05) stars <- "**"
    else if (p_val < 0.1) stars <- "*"
    
    es_data[[as.character(y)]] <- c(
      sprintf("%.3f%s", c_val, stars),
      sprintf("(%.3f)", se_val)
    )
  } else {
    es_data[[as.character(y)]] <- c("", "")
  }
}

# Add stats rows
stats_rows <- data.frame(
  Metric = c("Controls (RD, Energy)", "Entity FE", "Year FE", "Observations", "R-squared", "F-statistic"),
  Val = c("Yes", "Yes", "Yes", format(nobs(m_es), big.mark=","), sprintf("%.3f", r2(m_es)["r2"]), sprintf("%.3f", fitstat(m_es, "f")$f[[1]]))
)
# We need to span these across columns in Flextable, but for simple df, let's put Val in 2nd col and others NA
# Or just replicate Val?
# Flextable merging is better.

# Let's append stats to es_data
# We need same cols.
# Instead of putting it in the first data column (2018), we can merge across all columns
# Or put it in the middle column (e.g. 2021) to look better centered if not merged.
# But Flextable merge_h will handle the spanning.
# The user noticed Python put it in 2021 (middle).
# Let's put it in the 4th column (index 4 in es_data, which corresponds to '2021')
# es_data structure: Metric, 2018, 2019, 2021, 2022, 2023
# Index: 1, 2, 3, 4, 5, 6
target_col_idx <- 4 # This is the '2021' column

for (i in 1:nrow(stats_rows)) {
  new_row <- rep("", ncol(es_data))
  new_row[1] <- stats_rows$Metric[i]
  new_row[target_col_idx] <- stats_rows$Val[i] 
  es_data[nrow(es_data)+1, ] <- new_row
}

# Create Flextable for ES
ft_es <- flextable(es_data) %>%
  theme_booktabs() %>%
  autofit() %>%
  merge_h(i = 3:8, part = "body") %>% # Merge stats rows
  align(align = "center", part = "all") %>%
  align(j = 1, align = "left", part = "all") %>%
  set_caption("Table 4: Dynamic Effects (Event Study) - Year-by-Year Results") %>%
  add_footer_lines("Note: Robust standard errors in parentheses. *** p<0.01, ** p<0.05, * p<0.1.")

doc <- body_add_flextable(doc, ft_es)
doc <- body_add_par(doc, "", style = "Normal")


# --- Table 5: Placebo Test ---
cat("Running Placebo Test (Simulation)...\n")
n_iter <- 1000
real_coef <- coef(m1)[["DID"]]
fake_coefs <- numeric(n_iter)
entities <- unique(df$Entity)
n_treated <- df %>% distinct(Entity, Treated) %>% filter(Treated==1) %>% nrow()

set.seed(42) # Reproducibility

# Pre-calc Post
df$Post <- ifelse(df$Year >= 2021, 1, 0)

# We need a loop. fixest is fast.
# To make it even faster, we can use a simplified data structure
# But let's just run the loop
for (i in 1:n_iter) {
  fake_treated_entities <- sample(entities, n_treated)
  df$Fake_Treated <- ifelse(df$Entity %in% fake_treated_entities, 1, 0)
  df$Fake_DID <- df$Fake_Treated * df$Post
  
  # Run model (suppress output)
  # Use feols with 'sw' (stepwise) or just fast formula
  try({
    m_fake <- feols(ln_LP ~ Fake_DID + RD_Intensity + Energy_Intensity | Entity + Year, data = df)
    fake_coefs[i] <- coef(m_fake)[["Fake_DID"]]
  }, silent=TRUE)
  
  if (i %% 100 == 0) cat(sprintf("Iteration %d/%d\n", i, n_iter))
}

p_value <- mean(fake_coefs <= real_coef)

# Placebo Table
placebo_data <- data.frame(
  Statistic = c("True Coefficient", "Mean of Placebo Estimates", "SD of Placebo Estimates", "P-value", "Iterations"),
  Value = c(
    sprintf("%.4f", real_coef),
    sprintf("%.4f", mean(fake_coefs, na.rm=TRUE)),
    sprintf("%.4f", sd(fake_coefs, na.rm=TRUE)),
    sprintf("%.4f", p_value),
    as.character(n_iter)
  )
)

ft_p <- flextable(placebo_data) %>%
  theme_booktabs() %>%
  autofit() %>%
  align(align = "center", part = "all") %>%
  align(j = 1, align = "left", part = "all") %>%
  set_caption("Table 5: Placebo Test Statistics") %>%
  add_footer_lines(sprintf("Note: The placebo test randomizes the treatment group assignment %d times.", n_iter))

doc <- body_add_flextable(doc, ft_p)

# Save Doc
print(doc, target = output_file)
cat(sprintf("Report saved to %s\n", output_file))

# --- Parallel Trends Plot (Manual Construction) ---
cat("Generating Parallel Trends Plot...\n")

# Use fixest::iplot logic manually with ggplot2 for full control
# We already have m_es model which is the Event Study model
# But m_es in the report loop used a formula with strings. Let's re-run cleanly or extract.

# Re-run Event Study specifically for Plotting (ensure base is 2020)
# We need interactions: Treated * Year
# fixest syntax: i(Year, Treated, ref = 2020)
m_plot <- feols(ln_LP ~ i(Year, Treated, ref = 2020) + RD_Intensity + Energy_Intensity | Entity + Year, data = df, cluster = "Entity")

# Extract coefficients
coef_data <- broom::tidy(m_plot) %>%
  filter(grepl("Year::", term)) %>%
  mutate(
    year = as.numeric(gsub("Year::([0-9]+):.*", "\\1", term)),
    ci_lower = estimate - 1.96 * std.error,
    ci_upper = estimate + 1.96 * std.error
  )

# Add reference year 2020 (coef=0, se=0)
ref_row <- data.frame(term="ref", estimate=0, std.error=0, statistic=0, p.value=1, year=2020, ci_lower=0, ci_upper=0)
plot_data <- bind_rows(coef_data, ref_row) %>% arrange(year)

# Plot
p <- ggplot(plot_data, aes(x = year, y = estimate)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_vline(xintercept = 2020.5, linetype = "dashed", color = "red", alpha = 0.5) + # Policy start line
  geom_point(size = 3, color = "#2c3e50") +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.2, color = "#2c3e50") +
  labs(
    title = "Parallel Trends Check (Event Study)",
    subtitle = "Dependent Variable: Log Labor Productivity (ln_LP)",
    x = "Year",
    y = "Coefficient Estimate (95% CI)"
  ) +
  scale_x_continuous(breaks = seq(min(plot_data$year), max(plot_data$year), 1)) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    panel.grid.minor = element_blank()
  )

ggsave("parallel_trends_R.png", plot = p, width = 10, height = 6, dpi = 300)
cat("Saved parallel_trends_R.png\n")

# --- Placebo Test Plot ---
cat("Generating Placebo Test Plot...\n")
# We have fake_coefs from the loop
placebo_df <- data.frame(coef = fake_coefs)

p_placebo <- ggplot(placebo_df, aes(x = coef)) +
  geom_histogram(aes(y = ..density..), bins = 30, fill = "lightgray", color = "white") +
  geom_density(color = "#2c3e50", size = 1) +
  geom_vline(xintercept = real_coef, color = "red", linetype = "dashed", size = 1) +
  geom_vline(xintercept = mean(fake_coefs), color = "blue", linetype = "dashed", size = 0.8) +
  labs(
    title = "Placebo Test: Distribution of Fake DID Coefficients",
    subtitle = paste0("Based on ", n_iter, " Random Iterations"),
    x = "Estimated Coefficient",
    y = "Density"
  ) +
  annotate("text", x = real_coef, y = 0.5, label = paste0("True Coef: ", round(real_coef, 3)), color = "red", vjust = -1) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  )

ggsave("placebo_test_plot_R.png", plot = p_placebo, width = 8, height = 6, dpi = 300)
cat("Saved placebo_test_plot_R.png\n")

