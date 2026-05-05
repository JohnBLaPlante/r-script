# ============================================================
# eda.R  —  Exploratory Data Analysis: Clinical Trial Dataset
# Packages: dplyr, ggplot2
# ============================================================

library(dplyr)
library(ggplot2)

# ----------------------------------------------------------
# 1. Load data
# ----------------------------------------------------------
df <- read.csv("data/clinical_trial.csv", stringsAsFactors = FALSE)

# Convert categorical columns to factors with meaningful level order
df <- df |>
  mutate(
    treatment_arm = factor(treatment_arm, levels = c("Placebo", "Low Dose", "High Dose")),
    response      = factor(response,      levels = c("CR", "PR", "SD", "PD")),
    sex           = factor(sex)
  )

# ----------------------------------------------------------
# 2. Structure & basic info
# ----------------------------------------------------------
cat("--- glimpse ---\n")
dplyr::glimpse(df)

cat("\n--- summary ---\n")
print(summary(df))

# ----------------------------------------------------------
# 3. Missing values
# ----------------------------------------------------------
cat("\n--- Missing values per column ---\n")
df |>
  summarise(across(everything(), ~ sum(is.na(.)))) |>
  print()

# ----------------------------------------------------------
# 4. Demographics by treatment arm
# ----------------------------------------------------------
cat("\n--- Demographics by treatment arm ---\n")
demographics <- df |>
  group_by(treatment_arm) |>
  summarise(
    n          = n(),
    mean_age   = round(mean(age), 1),
    sd_age     = round(sd(age), 1),
    pct_female = round(mean(sex == "F") * 100, 1),
    mean_bmi   = round(mean(bmi), 1),
    .groups    = "drop"
  )
print(demographics)

# ----------------------------------------------------------
# 5. Biomarker distributions by response
# ----------------------------------------------------------
cat("\n--- Biomarker A by response group ---\n")
biomarker_summary <- df |>
  group_by(response) |>
  summarise(
    n              = n(),
    mean_biomarkerA = round(mean(biomarker_A), 3),
    median_biomarkerA = round(median(biomarker_A), 3),
    sd_biomarkerA  = round(sd(biomarker_A), 3),
    mean_biomarkerB = round(mean(biomarker_B), 3),
    .groups        = "drop"
  )
print(biomarker_summary)

# ----------------------------------------------------------
# 6. Response rates by treatment arm
# ----------------------------------------------------------
cat("\n--- Response distribution by treatment arm ---\n")
response_counts <- df |>
  count(treatment_arm, response) |>
  group_by(treatment_arm) |>
  mutate(pct = round(n / sum(n) * 100, 1)) |>
  ungroup()
print(response_counts)

# ----------------------------------------------------------
# 7. Plots
# ----------------------------------------------------------

# Plot 1: Biomarker A by treatment arm (boxplot)
p1 <- ggplot(df, aes(x = treatment_arm, y = biomarker_A, fill = treatment_arm)) +
  geom_boxplot(alpha = 0.7, outlier.shape = 16, outlier.size = 1.5) +
  geom_jitter(width = 0.15, alpha = 0.3, size = 1) +
  scale_fill_manual(values = c("Placebo" = "#8ecae6", "Low Dose" = "#219ebc", "High Dose" = "#023047")) +
  labs(
    title    = "Biomarker A by Treatment Arm",
    x        = "Treatment Arm",
    y        = "Biomarker A",
    fill     = "Arm"
  ) +
  theme_bw() +
  theme(legend.position = "none")

print(p1)

# Plot 2: Response rate by treatment arm (stacked bar, proportional)
p2 <- ggplot(response_counts, aes(x = treatment_arm, y = pct, fill = response)) +
  geom_col(position = "stack", width = 0.65) +
  scale_fill_manual(
    values = c("CR" = "#2a9d8f", "PR" = "#8ecae6", "SD" = "#f4a261", "PD" = "#e63946"),
    labels = c("CR" = "Complete Response", "PR" = "Partial Response",
               "SD" = "Stable Disease",   "PD" = "Progressive Disease")
  ) +
  labs(
    title = "Response Rate by Treatment Arm",
    x     = "Treatment Arm",
    y     = "Percentage of Patients (%)",
    fill  = "Response"
  ) +
  theme_bw()

print(p2)

# Plot 3: Survival days by response (violin + box)
p3 <- ggplot(df, aes(x = response, y = survival_days, fill = response)) +
  geom_violin(alpha = 0.5, trim = FALSE) +
  geom_boxplot(width = 0.15, outlier.shape = NA, alpha = 0.8) +
  scale_fill_manual(
    values = c("CR" = "#2a9d8f", "PR" = "#8ecae6", "SD" = "#f4a261", "PD" = "#e63946")
  ) +
  labs(
    title = "Survival Days by Response Category",
    x     = "Response",
    y     = "Survival Days",
    fill  = "Response"
  ) +
  theme_bw() +
  theme(legend.position = "none")

print(p3)

cat("\nEDA complete.\n")
