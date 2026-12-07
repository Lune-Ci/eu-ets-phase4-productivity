# 08_j_curve_story.R
# Purpose: Generate "Storytelling" plots for the report
# Plot A: Conceptual Model
# Plot B: Empirical Event Study

source("00_load_data.R")

library(ggplot2)
library(dplyr)
library(fixest)

# --- Plot A: Conceptual Model (J-Curve) ---
print("Generating Plot A: Conceptual J-Curve...")

# Create synthetic data
years <- 2010:2030
productivity <- numeric(length(years))

for(i in seq_along(years)) {
  y <- years[i]
  if(y < 2021) {
    productivity[i] <- 2.0 + rnorm(1, 0, 0.1) # Steady
  } else if(y >= 2021 && y <= 2023) {
    productivity[i] <- 2.0 - (y - 2020) * 1.5 # Drop
  } else if(y == 2024) {
    productivity[i] <- -1.0 # Turning point
  } else {
    productivity[i] <- -1.0 + (y - 2024) * 1.2 # Rise
  }
}

df_concept <- data.frame(Year = years, Productivity = productivity)
df_concept$Type <- ifelse(df_concept$Year > 2023, "Projected", "Historical")

p_concept <- ggplot(df_concept, aes(x = Year, y = Productivity)) +
  geom_line(aes(linetype = Type), size = 1.5) +
  scale_linetype_manual(values = c("Historical" = "solid", "Projected" = "dashed")) +
  
  # Annotations
  annotate("text", x = 2015, y = 2.5, label = "Phase III: Steady State", fontface = "italic") +
  annotate("text", x = 2018, y = -1.5, label = "2021-2023:\nIntangible Asset Investment\n& Crowding-out Effect", 
           color = "red", fontface = "bold", hjust = 0.5) +
  annotate("curve", x = 2018, y = -0.5, xend = 2022, yend = -1.0, 
           curvature = -0.3, arrow = arrow(length = unit(0.03, "npc")), color = "red") +
  
  annotate("text", x = 2026, y = 3.5, label = "2025+:\nInnovation Dividend\nRelease", 
           color = "darkgreen", fontface = "bold") +
  annotate("curve", x = 2026, y = 2.5, xend = 2028, yend = 3.5, 
           curvature = 0.3, arrow = arrow(length = unit(0.03, "npc")), color = "darkgreen") +
  
  geom_vline(xintercept = 2021, linetype = "dotted", color = "gray") +
  geom_hline(yintercept = 0, color = "gray", size = 0.5) +
  
  theme_minimal() +
  labs(title = "Conceptual Model: The Productivity J-Curve",
       x = "ETS Phases / Time",
       y = "Productivity Growth Rate") +
  scale_x_continuous(breaks = c(2010, 2015, 2020, 2021, 2025, 2030),
                     labels = c("2010", "2015", "2020", "Phase IV\nStart", "2025", "2030")) +
  theme(axis.text.y = element_blank(),
        legend.position = "none",
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(color = "black"))

ggsave("08_plot_A_conceptual_j_curve.png", p_concept, width = 10, height = 6)


# --- Plot B: Empirical Realization (Event Study) ---
print("Generating Plot B: Empirical Event Study...")

# Run Event Study Regression
# We need to replicate the model: ln_LP ~ i(Year, Treated, ref=2020) + Controls | Entity + Year
# Controls: RD_Intensity, Energy_Intensity

model_es <- feols(ln_LP ~ i(Year, Treated, ref = 2020) + RD_Intensity + Energy_Intensity | Entity + Year,
                  data = df, cluster = "Entity")

# Extract Coefficients
coef_data <- coeftable(model_es)
# Filter for interaction terms (Year::xxxx:Treated)
# fixest syntax for interaction: `Year::2018:Treated`
# Or `Treated:Year::2018` depending on version/syntax.
# Let's inspect row names if needed, but usually it's standard.

# Manual extraction for safety
years_plot <- c(2018, 2019, 2020, 2021, 2022, 2023)
res_df <- data.frame(
  Year = years_plot,
  Estimate = numeric(6),
  SE = numeric(6),
  CI_Lower = numeric(6),
  CI_Upper = numeric(6)
)

for(i in seq_along(years_plot)) {
  y <- years_plot[i]
  if(y == 2020) {
    res_df$Estimate[i] <- 0
    res_df$SE[i] <- 0
    res_df$CI_Lower[i] <- 0
    res_df$CI_Upper[i] <- 0
  } else {
    # Construct term name
    term <- paste0("Year::", y, ":Treated")
    # Check if term exists, if not try swapped
    if(!term %in% rownames(coef_data)) {
      term <- paste0("Treated:Year::", y)
    }
    
    if(term %in% rownames(coef_data)) {
      est <- coef_data[term, "Estimate"]
      se <- coef_data[term, "Std. Error"]
      res_df$Estimate[i] <- est
      res_df$SE[i] <- se
      res_df$CI_Lower[i] <- est - 1.96 * se
      res_df$CI_Upper[i] <- est + 1.96 * se
    } else {
      # Try simpler name if i() used different labels
      # Sometimes it's just `Year::2018` if Treated is implicit in interaction? No.
      # Let's try to match by grep
      idx <- grep(paste0(y, ".*Treated|Treated.*", y), rownames(coef_data))
      if(length(idx) > 0) {
        est <- coef_data[idx[1], "Estimate"]
        se <- coef_data[idx[1], "Std. Error"]
        res_df$Estimate[i] <- est
        res_df$SE[i] <- se
        res_df$CI_Lower[i] <- est - 1.96 * se
        res_df$CI_Upper[i] <- est + 1.96 * se
      } else {
        warning(paste("Coefficient for year", y, "not found."))
      }
    }
  }
}

p_empirical <- ggplot(res_df, aes(x = Year, y = Estimate)) +
  geom_hline(yintercept = 0, color = "black", linewidth = 0.8) +
  geom_vline(xintercept = 2020.5, color = "red", linetype = "dashed", alpha = 0.6) +
  
  # CI Ribbons
  geom_ribbon(aes(ymin = CI_Lower, ymax = CI_Upper), fill = "blue", alpha = 0.1) +
  
  # Line and Points
  geom_line(color = "darkblue", size = 1) +
  geom_point(color = "darkblue", size = 3) +
  geom_errorbar(aes(ymin = CI_Lower, ymax = CI_Upper), width = 0.1, color = "darkblue") +
  
  # Annotations
  geom_text(aes(label = sprintf("%.3f", Estimate)), vjust = -1.5, color = "darkblue", fontface = "bold", size = 3.5) +
  
  # Labels
  scale_x_continuous(breaks = years_plot, 
                     labels = c("2018\n(-3)", "2019\n(-2)", "2020\n(Base)", "2021\n(0)", "2022\n(+1)", "2023\n(+2)")) +
  
  theme_minimal() +
  labs(title = "Empirical Evidence: The Productivity J-Curve (Event Study)",
       y = "Impact on Log Labor Productivity (DiD Coefficient)",
       x = "Relative Time (Year)") +
  theme(panel.grid.minor = element_blank())

ggsave("08_plot_B_empirical_j_curve.png", p_empirical, width = 10, height = 6)

print("All R J-Curve plots generated successfully.")
