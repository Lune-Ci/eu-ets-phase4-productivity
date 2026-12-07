
# 02_main_regression.R
# Purpose: Run Main DID Models (Table 2)

source("00_load_data.R")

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

# Output
doc <- read_docx()
doc <- body_add_par(doc, "Empirical Analysis - Main Results", style = "heading 1")

doc <- create_word_table(
  doc,
  list(m1, m2a, m2b, m3),
  c("(1)\nBaseline", "(2)\nLagged R&D (t-1)", "(3)\nLagged R&D (t-2)", "(4)\nExcl. 2022"),
  "Table 2: Main Regression Results & Mechanism",
  var_map
)

print(doc, target = "02_Main_Results.docx")
cat("Saved to 02_Main_Results.docx\n")
