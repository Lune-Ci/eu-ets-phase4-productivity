
# 06_placebo_test.R
# Purpose: Run Placebo Test (Randomized Treatment)

source("00_load_data.R")

cat("Running Placebo Test (Simulation)...\n")

# Settings
n_iter <- 1000
set.seed(42)

# Get True Coefficient
m_true <- feols(ln_LP ~ DID + RD_Intensity + Energy_Intensity | Entity + Year, data = df, cluster = "Entity")
real_coef <- coef(m_true)[["DID"]]

# Prepare for Simulation
fake_coefs <- numeric(n_iter)
entities <- unique(df$Entity)
n_treated <- df %>% distinct(Entity, Treated) %>% filter(Treated==1) %>% nrow()

# Pre-calc Post
df$Post <- ifelse(df$Year >= 2021, 1, 0)

# Simulation Loop
for (i in 1:n_iter) {
  fake_treated_entities <- sample(entities, n_treated)
  df$Fake_Treated <- ifelse(df$Entity %in% fake_treated_entities, 1, 0)
  df$Fake_DID <- df$Fake_Treated * df$Post
  
  try({
    # Fast estimation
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

doc <- read_docx()
doc <- body_add_par(doc, "Empirical Analysis - Placebo Test", style = "heading 1")
doc <- body_add_flextable(doc, ft_p)

print(doc, target = "06_Placebo_Test_Table.docx")
cat("Saved to 06_Placebo_Test_Table.docx\n")

# Placebo Plot
placebo_df <- data.frame(coef = fake_coefs)

p_placebo <- ggplot(placebo_df, aes(x = coef)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "lightgray", color = "white") +
  geom_density(color = "#2c3e50", linewidth = 1) +
  geom_vline(xintercept = mean(fake_coefs, na.rm=TRUE), color = "blue", linetype = "dashed", linewidth = 0.8) +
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

ggsave("06_placebo_test_plot.png", plot = p_placebo, width = 8, height = 6, dpi = 300)
cat("Saved 06_placebo_test_plot.png\n")
