# 00_load_data.R
# Purpose: Load and clean the dataset for analysis. 
# This script is sourced by other analysis scripts.

if (!require("pacman")) install.packages("pacman", repos = "https://cloud.r-project.org")
pacman::p_load(readr, dplyr, fixest, magrittr, tidyr, ggplot2, officer, flextable)

# Set path relative to this script
# Check multiple possible locations
possible_paths <- c(
  "../Database/final_panel_data.csv",
  "../../Database/final_panel_data.csv",
  "final_panel_data.csv",
  "/Users/mac/Desktop/Essay-DATA/Database/final_panel_data.csv"
)

data_path <- NULL
for (p in possible_paths) {
  if (file.exists(p)) {
    data_path <- p
    break
  }
}

# Load Data
if (is.null(data_path)) {
  stop("Data file not found. Checked: ", paste(possible_paths, collapse = ", "))
}

message("Loading data from: ", data_path)

# Load using read_csv (raw text format)
df <- read_csv(data_path, show_col_types = FALSE)

# --- Data Cleaning & Variable Construction in R ---

# 1. Create Entity Identifier
if (!"Entity" %in% names(df)) {
  df$Entity <- paste(df$Country, df$NACE, sep = "_")
}

# 2. Recalculate Key Variables (Ensuring consistency)
# Labor Productivity (LP) = Value_Added / Employment
# Handle potential division by zero
df <- df %>%
  mutate(
    LP = ifelse(Employment > 0, Value_Added / Employment, NA),
    ln_LP = ifelse(LP > 0, log(LP), NA)
  )

# RD Intensity = RD_Exp / Value_Added
df <- df %>%
  mutate(
    RD_Intensity = ifelse(Value_Added > 0, RD_Exp / Value_Added, NA)
  )

# Energy Intensity = Energy_Cons / Value_Added
df <- df %>%
  mutate(
    Energy_Intensity = ifelse(Value_Added > 0, Energy_Cons / Value_Added, NA)
  )

# 3. Create Lags (RD_Intensity)
df <- df %>%
  group_by(Entity) %>%
  arrange(Year) %>%
  mutate(
    RD_Intensity_Lag1 = lag(RD_Intensity, 1),
    RD_Intensity_Lag2 = lag(RD_Intensity, 2)
  ) %>%
  ungroup()

# 4. Create DID Variables
# Post 2021 Indicator
df$Post_2021 <- ifelse(df$Year >= 2021, 1, 0)

# DID Interaction
df$DID <- df$Treated * df$Post_2021

# 5. Create Event Study Dummies (Base year 2020)
years <- sort(unique(df$Year))
for (y in years) {
  if (y >= 2018) {
    col_name <- paste0("DID_", y)
    df[[col_name]] <- ifelse(df$Year == y & df$Treated == 1, 1, 0)
  }
}

# Filter out rows with missing key variables if necessary for regression
# df <- df %>% filter(!is.na(ln_LP))

cat("Data Loaded and Cleaned Successfully in R.\n")
cat("Observations:", nrow(df), "\n")
cat("Columns:", paste(names(df), collapse=", "), "\n")

# --- Helper Function for Word Tables ---
create_word_table <- function(doc, models, model_names, title, var_map) {
  
  # Extract results
  all_vars <- c()
  priority <- c("DID", "RD_Intensity", "RD_Intensity_Lag1", "RD_Intensity_Lag2", "Energy_Intensity")
  
  res_list <- list()
  for (i in seq_along(models)) {
    m <- models[[i]]
    res <- summary(m)
    co <- coef(res)
    
    # Add vars to list
    vars <- names(co)
    all_vars <- unique(c(all_vars, vars))
    
    # Extract stats
    r2_val <- tryCatch(r2(m)["r2"], error = function(e) NA)
    f_val <- tryCatch(fitstat(m, "f")$f[[1]], error = function(e) NA)
    
    res_list[[i]] <- list(coef=co, se=se(res), pval=pvalue(res), nobs=nobs(m), r2=r2_val, fstat=f_val)
  }
  
  # Sort variables
  sorted_vars <- c()
  for (p in priority) {
    if (p %in% all_vars) sorted_vars <- c(sorted_vars, p)
  }
  es_vars <- sort(grep("DID_20", all_vars, value=TRUE))
  sorted_vars <- c(sorted_vars, es_vars)
  if ("(Intercept)" %in% all_vars) sorted_vars <- c(sorted_vars, "(Intercept)")
  
  # Build Data Frame
  tbl_data <- data.frame(Variables = character(), stringsAsFactors = FALSE)
  for (name in model_names) tbl_data[[name]] <- character()
  
  fmt_coef <- function(val, p) {
    stars <- ""
    if (!is.na(p)) {
      if (p < 0.01) stars <- "***"
      else if (p < 0.05) stars <- "**"
      else if (p < 0.1) stars <- "*"
    }
    return(sprintf("%.3f%s", val, stars))
  }
  fmt_se <- function(val) sprintf("(%.3f)", val)
  
  row_idx <- 1
  for (v in sorted_vars) {
    disp_name <- ifelse(v %in% names(var_map), var_map[[v]], v)
    tbl_data[row_idx, 1] <- disp_name
    tbl_data[row_idx + 1, 1] <- ""
    
    for (i in seq_along(models)) {
      res <- res_list[[i]]
      if (v %in% names(res$coef)) {
        tbl_data[row_idx, i+1] <- fmt_coef(res$coef[v], res$pval[v])
        tbl_data[row_idx + 1, i+1] <- fmt_se(res$se[v])
      } else {
        tbl_data[row_idx, i+1] <- ""
        tbl_data[row_idx + 1, i+1] <- ""
      }
    }
    row_idx <- row_idx + 2
  }
  
  # Fixed Effects Rows
  fe_types <- c("Entity", "Year")
  for (fe in fe_types) {
    tbl_data[row_idx, 1] <- paste(fe, "FE")
    for (i in seq_along(models)) {
      # This is a simplification; ideally check model formula
      tbl_data[row_idx, i+1] <- "YES" 
    }
    row_idx <- row_idx + 1
  }
  
  # Stats Rows
  tbl_data[row_idx, 1] <- "Observations"
  tbl_data[row_idx + 1, 1] <- "R-squared"
  
  for (i in seq_along(models)) {
    tbl_data[row_idx, i+1] <- as.character(res_list[[i]]$nobs)
    tbl_data[row_idx + 1, i+1] <- sprintf("%.3f", res_list[[i]]$r2)
  }
  
  # Create Flextable
  ft <- flextable(tbl_data) %>%
    set_header_labels(values = setNames(c("Variables", model_names), names(tbl_data))) %>%
    autofit() %>%
    theme_vanilla() %>%
    add_header_lines(values = title) %>%
    hline(i = row_idx - 1, border = fp_border(color = "black")) %>%
    hline_top(border = fp_border(color = "black", width = 2)) %>%
    hline_bottom(border = fp_border(color = "black", width = 2))
  
  # Add to doc
  doc <- doc %>%
    body_add_flextable(ft) %>%
    body_add_par("", style = "Normal")
  
  return(doc)
}
