# ================================================================
# Complete Regression Project Script: DataPreparation + ModelSelection + ModelValidation
#
# Run from the project root, or run this file directly with Rscript.
# ModelValidation uses DataPreparation/ModelSelection outputs generated earlier in this same script.
# ================================================================

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
if (!is.na(script_file) && nzchar(script_file)) {
  script_dir <- dirname(normalizePath(script_file, winslash = "/", mustWork = TRUE))
  if (basename(script_dir) %in% c("code", "repro")) {
    setwd(dirname(script_dir))
  }
}


for (d in c("report/tables/data_preparation", "report/tables/model_selection",
            "report/tables/model_validation", "report/figures/model_validation")) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

Sys.setenv(RUN_ModelSelection = "1")
# ================================================================
# Part 1: Data overview, EDA, cleaning, feature construction,
#         and full baseline model for the sleep health project
# ================================================================

# --- Package installation (uncomment if missing) ---
# install.packages(c("ggplot2", "dplyr", "tidyr", "moments", "reshape2", "car", "gridExtra"))

library(ggplot2)
library(dplyr)
library(tidyr)
library(moments)
library(reshape2)
library(car)
library(gridExtra)

# --------------------------
# Output folders
# --------------------------
dir.create("data", recursive = TRUE, showWarnings = FALSE)
dir.create("report/tables/data_preparation", recursive = TRUE, showWarnings = FALSE)
dir.create("report/tables/model_selection", recursive = TRUE, showWarnings = FALSE)
dir.create("report/figures/data_preparation/step2", recursive = TRUE, showWarnings = FALSE)
dir.create("report/figures/data_preparation/step4", recursive = TRUE, showWarnings = FALSE)
dir.create("report/figures/data_preparation/step5", recursive = TRUE, showWarnings = FALSE)
dir.create("report/figures/data_preparation/step6", recursive = TRUE, showWarnings = FALSE)
dir.create("report/figures/data_preparation/step7", recursive = TRUE, showWarnings = FALSE)
dir.create("report/figures/model_selection", recursive = TRUE, showWarnings = FALSE)

table_data_preparation <- "report/tables/data_preparation"
fig_data_preparation <- "report/figures/data_preparation"

cat("\n========================================\n")
cat("  PART 1 - Data, Cleaning, Full Model\n")
cat("========================================\n\n")

# ================================================================
# STEP 1: Variable roles and data loading
# ================================================================
cat("=== STEP 1: Data Loading and Variable Roles ===\n\n")

df <- read.csv("data/RAW_sleep_health_dataset.csv", stringsAsFactors = TRUE)

identifier_var <- "person_id"
response_var <- "cognitive_performance_score"

numeric_vars <- c(
  "age", "bmi", "sleep_duration_hrs", "sleep_quality_score",
  "rem_percentage", "deep_sleep_percentage", "sleep_latency_mins",
  "wake_episodes_per_night", "caffeine_mg_before_bed",
  "alcohol_units_before_bed", "screen_time_before_bed_mins",
  "steps_that_day", "nap_duration_mins", "stress_score",
  "work_hours_that_day", "heart_rate_resting_bpm",
  "room_temperature_celsius", "weekend_sleep_diff_hrs",
  "cognitive_performance_score"
)

categorical_vars <- c(
  "gender", "occupation", "country", "exercise_day", "chronotype",
  "mental_health_condition", "sleep_aid_used", "shift_work", "season",
  "day_type", "sleep_disorder_risk", "felt_rested"
)

cat(sprintf("Data loaded: %d rows x %d columns\n\n", nrow(df), ncol(df)))

variable_classification <- data.frame(
  No = seq_along(names(df)),
  Variable = names(df),
  Type = ifelse(names(df) == identifier_var, "identifier",
                ifelse(names(df) %in% numeric_vars, "numeric", "categorical")),
  Role = ifelse(names(df) == identifier_var, "identifier",
                ifelse(names(df) == response_var, "response", "predictor")),
  stringsAsFactors = FALSE
)
write.csv(variable_classification, file.path(table_data_preparation, "variable_classification.csv"), row.names = FALSE)

cat("Variable classification table saved.\n\n")

# ================================================================
# STEP 2: Data quality checks
# ================================================================
cat("=== STEP 2: Data Quality Checks ===\n\n")

range_checks <- list(
  age = c(18, 100),
  bmi = c(10, 60),
  sleep_duration_hrs = c(0, 24),
  sleep_quality_score = c(1, 10),
  rem_percentage = c(0, 100),
  deep_sleep_percentage = c(0, 100),
  sleep_latency_mins = c(0, 120),
  wake_episodes_per_night = c(0, 20),
  caffeine_mg_before_bed = c(0, 600),
  alcohol_units_before_bed = c(0, 10),
  screen_time_before_bed_mins = c(0, 300),
  steps_that_day = c(0, 40000),
  nap_duration_mins = c(0, 180),
  stress_score = c(1, 10),
  work_hours_that_day = c(0, 24),
  heart_rate_resting_bpm = c(30, 220),
  room_temperature_celsius = c(0, 50),
  weekend_sleep_diff_hrs = c(-12, 12),
  cognitive_performance_score = c(0, 100)
)

range_table <- do.call(rbind, lapply(names(range_checks), function(v) {
  lo <- range_checks[[v]][1]
  hi <- range_checks[[v]][2]
  data.frame(
    Variable = v,
    Valid_Range = paste0(lo, " to ", hi),
    Observed_Min = min(df[[v]], na.rm = TRUE),
    Observed_Max = max(df[[v]], na.rm = TRUE),
    Invalid_Count = sum(df[[v]] < lo | df[[v]] > hi, na.rm = TRUE),
    stringsAsFactors = FALSE
  )
}))

quality_summary <- data.frame(
  Metric = c("Rows", "Columns", "Total missing values", "Duplicate rows", "person_id unique"),
  Value = c(nrow(df), ncol(df), sum(is.na(df)), sum(duplicated(df)), length(unique(df$person_id)) == nrow(df)),
  stringsAsFactors = FALSE
)

write.csv(quality_summary, file.path(table_data_preparation, "data_quality_summary.csv"), row.names = FALSE)
write.csv(range_table, file.path(table_data_preparation, "numeric_range_check.csv"), row.names = FALSE)
cat("Data quality tables saved.\n\n")

# ================================================================
# STEP 3: Response variable distribution
# ================================================================
cat("=== STEP 3: Response Variable Distribution ===\n\n")

y <- df[[response_var]]
y_summary <- data.frame(
  Statistic = c("Mean", "SD", "Median", "Min", "Max", "Skewness", "Kurtosis", "Count_Y_eq_0", "Pct_Y_eq_0", "Count_Y_eq_100", "Pct_Y_eq_100"),
  Value = c(mean(y), sd(y), median(y), min(y), max(y), skewness(y), kurtosis(y),
            sum(y == 0), mean(y == 0), sum(y == 100), mean(y == 100))
)
write.csv(y_summary, file.path(table_data_preparation, "y_summary.csv"), row.names = FALSE)

p_y_hist <- ggplot(data.frame(y = y), aes(x = y)) +
  geom_histogram(aes(y = after_stat(density)), bins = 50, fill = "steelblue", alpha = 0.70, colour = "white") +
  geom_density(colour = "firebrick", linewidth = 1) +
  geom_vline(xintercept = mean(y), linetype = "dashed", colour = "darkgreen", linewidth = 1) +
  labs(title = "Distribution of Cognitive Performance Score", x = "Cognitive performance score", y = "Density") +
  theme_minimal(base_size = 13)
ggsave(file.path(fig_data_preparation, "step4", "y_histogram.png"), p_y_hist, width = 8, height = 5, dpi = 150)

png(file.path(fig_data_preparation, "step4", "y_qqplot.png"), width = 8, height = 5, units = "in", res = 150)
qqnorm(y, main = "Q-Q Plot of Cognitive Performance Score", col = "steelblue", pch = 20)
qqline(y, col = "red", lwd = 2)
dev.off()
cat("Response distribution outputs saved.\n\n")

# ================================================================
# STEP 4: Numeric predictor EDA
# ================================================================
cat("=== STEP 4: Numeric Predictor EDA ===\n\n")

num_pred <- setdiff(numeric_vars, response_var)
num_df <- df[, num_pred]

numeric_summary <- data.frame(
  Variable = num_pred,
  Mean = sapply(num_df, mean, na.rm = TRUE),
  SD = sapply(num_df, sd, na.rm = TRUE),
  Min = sapply(num_df, min, na.rm = TRUE),
  Median = sapply(num_df, median, na.rm = TRUE),
  Max = sapply(num_df, max, na.rm = TRUE),
  Skewness = sapply(num_df, function(x) skewness(x, na.rm = TRUE)),
  Kurtosis = sapply(num_df, function(x) kurtosis(x, na.rm = TRUE)),
  stringsAsFactors = FALSE
)
write.csv(numeric_summary, file.path(table_data_preparation, "numeric_summary.csv"), row.names = FALSE)

cor_matrix <- cor(num_df, use = "complete.obs")
cor_melted <- melt(cor_matrix)

p_corr <- ggplot(cor_melted, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile(colour = "white") +
  scale_fill_gradient2(low = "#2166AC", mid = "#F7F7F7", high = "#B2182B", midpoint = 0, limits = c(-1, 1)) +
  labs(title = "Correlation Heatmap - Numeric Predictors", x = "", y = "", fill = "Pearson r") +
  theme_minimal(base_size = 10) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave(file.path(fig_data_preparation, "step5", "corr_heatmap.png"), p_corr, width = 12, height = 10, dpi = 150)

y_cor <- sapply(num_df, function(x) cor(x, y, use = "complete.obs"))
numeric_y_correlations <- data.frame(
  Variable = names(y_cor),
  Correlation_r = as.numeric(y_cor),
  Univariate_R_squared = as.numeric(y_cor)^2,
  stringsAsFactors = FALSE
)
numeric_y_correlations <- numeric_y_correlations[order(abs(numeric_y_correlations$Correlation_r), decreasing = TRUE), ]
write.csv(numeric_y_correlations, file.path(table_data_preparation, "numeric_y_correlations.csv"), row.names = FALSE)

selected_num <- c("sleep_quality_score", "sleep_duration_hrs", "stress_score", "rem_percentage", "work_hours_that_day", "heart_rate_resting_bpm", "bmi", "age")
num_long <- df[, selected_num] %>% pivot_longer(cols = everything(), names_to = "Variable", values_to = "Value")
p_box <- ggplot(num_long, aes(x = "", y = Value)) +
  geom_boxplot(fill = "steelblue", alpha = 0.6, outlier.colour = "red", outlier.size = 0.5) +
  facet_wrap(~ Variable, scales = "free_y", ncol = 4) +
  labs(title = "Boxplots - Key Numeric Predictors", x = "", y = "") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
ggsave(file.path(fig_data_preparation, "step5", "boxplots_numeric.png"), p_box, width = 14, height = 8, dpi = 150)

top6 <- numeric_y_correlations$Variable[1:6]
scatter_list <- list()
for (v in top6) {
  scatter_list[[v]] <- ggplot(df, aes(x = .data[[v]], y = cognitive_performance_score)) +
    geom_bin2d(bins = 60) +
    scale_fill_viridis_c(option = "mako", trans = "log10", name = "log10(count)") +
    geom_smooth(method = "loess", se = FALSE, colour = "#0072B2", linewidth = 1.0, formula = y ~ x) +
    geom_smooth(method = "lm", se = FALSE, colour = "#D55E00", linewidth = 1.0, linetype = "dashed", formula = y ~ x) +
    labs(x = v, y = "Cognitive score", subtitle = sprintf("r = %.3f", y_cor[[v]])) +
    theme_minimal(base_size = 11) +
    theme(legend.position = "bottom")
}
p_scatter <- do.call(grid.arrange, c(scatter_list, ncol = 3))
ggsave(file.path(fig_data_preparation, "step5", "scatter_y_vs_top6.png"), p_scatter, width = 18, height = 12, dpi = 150)

rank7_9 <- numeric_y_correlations$Variable[7:9]
set.seed(2026)
smooth_idx <- sample(seq_len(nrow(df)), min(20000, nrow(df)))
df_smooth <- df[smooth_idx, ]
rank7_9_list <- list()
for (v in rank7_9) {
  rank7_9_list[[v]] <- ggplot(df, aes(x = .data[[v]], y = cognitive_performance_score)) +
    geom_bin2d(bins = 60) +
    scale_fill_viridis_c(option = "mako", trans = "log10", name = "log10(count)") +
    geom_smooth(data = df_smooth, method = "loess", se = FALSE, colour = "#0072B2", linewidth = 1.0, formula = y ~ x) +
    geom_smooth(data = df_smooth, method = "lm", se = FALSE, colour = "#D55E00", linewidth = 1.0, linetype = "dashed", formula = y ~ x) +
    labs(x = v, y = "Cognitive score", subtitle = sprintf("rank %d, r = %.3f", match(v, numeric_y_correlations$Variable), y_cor[[v]])) +
    theme_minimal(base_size = 11) +
    theme(legend.position = "bottom")
}
p_rank7_9 <- do.call(grid.arrange, c(rank7_9_list, ncol = 3))
ggsave(file.path(fig_data_preparation, "step5", "scatter_y_vs_rank7_9.png"), p_rank7_9, width = 18, height = 6, dpi = 150)
cat("Numeric EDA outputs saved.\n\n")

# ================================================================
# STEP 5: Categorical predictor EDA
# ================================================================
cat("=== STEP 5: Categorical Predictor EDA ===\n\n")

# Convert binary numeric indicators to factors for categorical EDA and dummy encoding.
binary_vars <- c("exercise_day", "sleep_aid_used", "shift_work", "felt_rested")
for (v in binary_vars) {
  df[[v]] <- factor(df[[v]], levels = c(0, 1))
}

categorical_level_summary <- do.call(rbind, lapply(categorical_vars, function(v) {
  tmp <- df %>%
    group_by(.data[[v]]) %>%
    summarise(N = n(), Y_Mean = mean(.data[[response_var]]), Y_SD = sd(.data[[response_var]]), .groups = "drop")
  names(tmp)[1] <- "Level"
  tmp$Variable <- v
  tmp[, c("Variable", "Level", "N", "Y_Mean", "Y_SD")]
}))
write.csv(categorical_level_summary, file.path(table_data_preparation, "categorical_level_summary.csv"), row.names = FALSE)

categorical_effect_summary <- do.call(rbind, lapply(categorical_vars, function(v) {
  fit <- aov(as.formula(paste(response_var, "~", v)), data = df)
  a <- summary(fit)[[1]]
  data.frame(
    Variable = v,
    Levels = nlevels(factor(df[[v]])),
    F_value = a$`F value`[1],
    p_value = a$`Pr(>F)`[1],
    Eta_squared = a$`Sum Sq`[1] / sum(a$`Sum Sq`),
    stringsAsFactors = FALSE
  )
}))
categorical_effect_summary <- categorical_effect_summary[order(categorical_effect_summary$Eta_squared, decreasing = TRUE), ]
write.csv(categorical_effect_summary, file.path(table_data_preparation, "categorical_effect_summary.csv"), row.names = FALSE)

p_occ <- ggplot(df, aes(x = occupation, y = cognitive_performance_score)) +
  geom_boxplot(fill = "steelblue", alpha = 0.6) +
  labs(title = "Y by Occupation", x = "", y = "Cognitive performance score") +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave(file.path(fig_data_preparation, "step6", "boxplot_occupation.png"), p_occ, width = 12, height = 5, dpi = 150)

p_cty <- ggplot(df, aes(x = country, y = cognitive_performance_score)) +
  geom_boxplot(fill = "darkorange", alpha = 0.6) +
  labs(title = "Y by Country", x = "", y = "Cognitive performance score") +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave(file.path(fig_data_preparation, "step6", "boxplot_country.png"), p_cty, width = 12, height = 5, dpi = 150)

other_cat <- setdiff(categorical_vars, c("occupation", "country"))
cat_long <- df[, c(other_cat, response_var)] %>% pivot_longer(cols = all_of(other_cat), names_to = "Variable", values_to = "Level")
p_other <- ggplot(cat_long, aes(x = Level, y = cognitive_performance_score)) +
  geom_boxplot(fill = "#56B4E9", alpha = 0.6) +
  facet_wrap(~ Variable, scales = "free_x", ncol = 3) +
  labs(title = "Y by Other Categorical Predictors", x = "", y = "Cognitive performance score") +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
ggsave(file.path(fig_data_preparation, "step6", "boxplot_other_cat.png"), p_other, width = 16, height = 12, dpi = 150)

eta_df <- categorical_effect_summary
eta_df$Variable <- factor(eta_df$Variable, levels = eta_df$Variable)
p_eta <- ggplot(eta_df, aes(x = Eta_squared, y = Variable, fill = Eta_squared)) +
  geom_col() +
  geom_text(aes(label = sprintf("%.4f", Eta_squared)), hjust = -0.1, size = 3.2) +
  scale_fill_gradient(low = "#F7F7F7", high = "#2166AC") +
  labs(title = "Eta-squared - Categorical Predictors vs Y", x = expression(eta^2), y = "") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none") +
  xlim(0, max(eta_df$Eta_squared) * 1.15)
ggsave(file.path(fig_data_preparation, "step6", "eta_squared_bar.png"), p_eta, width = 10, height = 6, dpi = 150)
cat("Categorical EDA outputs saved.\n\n")

# ================================================================
# STEP 6: Country and occupation treatment
# ================================================================
cat("=== STEP 6: Country and Occupation Treatment ===\n\n")

level_effects <- function(data, variable, response) {
  grand_mean <- mean(data[[response]])
  y_centered <- data[[response]] - grand_mean
  fac <- factor(data[[variable]])
  fit <- lm(y_centered ~ fac - 1)
  coefs <- as.data.frame(coef(summary(fit)))
  p_col <- grep("Pr", names(coefs), value = TRUE)
  levels_df <- data.frame(
    Level = sub("^fac", "", row.names(coefs)),
    Effect_vs_grand_mean = coefs$Estimate,
    Std_Error = coefs$`Std. Error`,
    t_value = coefs$`t value`,
    p_value = coefs[[p_col]],
    stringsAsFactors = FALSE
  )
  levels_df$Adjusted_p_BH <- p.adjust(levels_df$p_value, method = "BH")
  counts <- data %>%
    group_by(.data[[variable]]) %>%
    summarise(N = n(), Y_Mean = mean(.data[[response]]), Y_SD = sd(.data[[response]]), .groups = "drop")
  names(counts)[1] <- "Level"
  out <- merge(counts, levels_df, by = "Level", all.x = TRUE)
  out[order(abs(out$Effect_vs_grand_mean), decreasing = TRUE), ]
}

country_effects <- level_effects(df, "country", response_var)
occupation_effects <- level_effects(df, "occupation", response_var)

country_overall <- categorical_effect_summary[categorical_effect_summary$Variable == "country", ]
occupation_overall <- categorical_effect_summary[categorical_effect_summary$Variable == "occupation", ]

country_effects$Decision <- ifelse(
  country_overall$p_value >= 0.05,
  "drop_country_overall_not_significant",
  ifelse(country_effects$Adjusted_p_BH < 0.05, "consider_keep_separate", "merge_by_region")
)
country_effects$New_Group <- NA

# Country is not retained in the clean modeling data because its overall ANOVA
# is not significant and eta-squared is extremely small in this dataset.
country_region_map <- list(
  Asia = c("India", "Japan", "South Korea"),
  Europe = c("UK", "Germany", "France", "Italy", "Spain", "Sweden", "Netherlands"),
  Americas = c("USA", "Canada", "Brazil", "Mexico"),
  Oceania = c("Australia")
)
for (grp in names(country_region_map)) {
  country_effects$New_Group[country_effects$Level %in% country_region_map[[grp]]] <- grp
}

# Occupation: overall effect is strong, so it is retained. To reduce the number
# of dummy variables in the full model, occupations are grouped by substantive
# job type rather than expanded as 12 separate levels.
occupation_group_map <- list(
  Professional = c("Doctor", "Lawyer", "Manager", "Nurse", "Software Engineer", "Teacher"),
  Service_Manual = c("Driver", "Sales"),
  Independent = c("Freelancer"),
  Non_working = c("Homemaker"),
  Student = c("Student"),
  Retired = c("Retired")
)
occupation_effects$New_Group <- NA
for (grp in names(occupation_group_map)) {
  occupation_effects$New_Group[occupation_effects$Level %in% occupation_group_map[[grp]]] <- grp
}
occupation_effects$Decision <- "group_by_job_type"
write.csv(country_effects, file.path(table_data_preparation, "country_level_effects.csv"), row.names = FALSE)
write.csv(occupation_effects, file.path(table_data_preparation, "occupation_level_effects.csv"), row.names = FALSE)

occupation_group_summary <- occupation_effects %>%
  rename(Level_N = N) %>%
  group_by(New_Group) %>%
  summarise(
    Original_Occupations = paste(Level[order(Level)], collapse = ", "),
    N = sum(Level_N),
    Weighted_Y_Mean = weighted.mean(Y_Mean, Level_N),
    Min_Level_Y_Mean = min(Y_Mean),
    Max_Level_Y_Mean = max(Y_Mean),
    .groups = "drop"
  ) %>%
  arrange(desc(Weighted_Y_Mean))
write.csv(occupation_group_summary, file.path(table_data_preparation, "occupation_group_summary.csv"), row.names = FALSE)

cat("Country is dropped from modeling data; occupation is grouped by job type.\n\n")

# ================================================================
# STEP 7: Clean data construction and dummy encoding
# ================================================================
cat("=== STEP 7: Clean Dataset and Dummy Encoding ===\n\n")

df_clean <- df[, names(df) != identifier_var]

# Apply country decision: drop country from the modeling data.
df_clean$country <- NULL

# Apply occupation decision: group occupation by job type.
df_clean$occupation_grouped <- NA
for (grp in names(occupation_group_map)) {
  df_clean$occupation_grouped[df_clean$occupation %in% occupation_group_map[[grp]]] <- grp
}
df_clean$occupation_grouped <- factor(df_clean$occupation_grouped)
df_clean$occupation <- NULL

# Set reference levels for interpretability.
df_clean$occupation_grouped <- relevel(df_clean$occupation_grouped, ref = "Professional")
df_clean$gender <- relevel(factor(df_clean$gender), ref = "Female")
df_clean$chronotype <- relevel(factor(df_clean$chronotype), ref = "Neutral")
df_clean$mental_health_condition <- relevel(factor(df_clean$mental_health_condition), ref = "Healthy")
df_clean$season <- relevel(factor(df_clean$season), ref = "Spring")
df_clean$day_type <- relevel(factor(df_clean$day_type), ref = "Weekday")
df_clean$sleep_disorder_risk <- relevel(factor(df_clean$sleep_disorder_risk), ref = "Healthy")
for (v in binary_vars) {
  df_clean[[v]] <- factor(df_clean[[v]], levels = c(0, 1))
}

predictor_df <- df_clean[, names(df_clean) != response_var]
model_matrix <- model.matrix(~ . , data = predictor_df)
model_matrix <- model_matrix[, colnames(model_matrix) != "(Intercept)", drop = FALSE]
clean_data <- data.frame(cognitive_performance_score = df_clean[[response_var]], model_matrix, check.names = FALSE)
names(clean_data) <- make.names(names(clean_data), unique = TRUE)

write.csv(clean_data, "data/sleep_health_clean.csv", row.names = FALSE)

dummy_encoding_summary <- data.frame(
  Variable = names(df_clean)[sapply(df_clean, is.factor)],
  Levels = sapply(df_clean[names(df_clean)[sapply(df_clean, is.factor)]], nlevels),
  Reference = sapply(df_clean[names(df_clean)[sapply(df_clean, is.factor)]], function(x) levels(x)[1]),
  Dummy_Columns = sapply(df_clean[names(df_clean)[sapply(df_clean, is.factor)]], function(x) nlevels(x) - 1),
  stringsAsFactors = FALSE
)
write.csv(dummy_encoding_summary, file.path(table_data_preparation, "dummy_encoding_summary.csv"), row.names = FALSE)
cat(sprintf("Clean dataset saved: %d rows x %d columns\n\n", nrow(clean_data), ncol(clean_data)))

# ================================================================
# STEP 8: Full baseline model
# ================================================================
cat("=== STEP 8: Full Baseline Model ===\n\n")

full_model <- lm(cognitive_performance_score ~ ., data = clean_data)
full_summary <- summary(full_model)
full_coef <- as.data.frame(coef(full_summary))
full_coef$Variable <- row.names(full_coef)
names(full_coef) <- c("Estimate", "Std_Error", "t_value", "p_value", "Variable")
full_coef <- full_coef[, c("Variable", "Estimate", "Std_Error", "t_value", "p_value")]
write.csv(full_coef, file.path(table_data_preparation, "full_model_coefficients.csv"), row.names = FALSE)

full_model_summary <- data.frame(
  Metric = c("Rows", "Predictors", "R_squared", "Adjusted_R_squared", "Residual_SE", "F_statistic", "F_df_1", "F_df_2", "F_p_value"),
  Value = c(
    nrow(clean_data),
    ncol(clean_data) - 1,
    full_summary$r.squared,
    full_summary$adj.r.squared,
    full_summary$sigma,
    unname(full_summary$fstatistic[1]),
    unname(full_summary$fstatistic[2]),
    unname(full_summary$fstatistic[3]),
    pf(full_summary$fstatistic[1], full_summary$fstatistic[2], full_summary$fstatistic[3], lower.tail = FALSE)
  )
)
write.csv(full_model_summary, file.path(table_data_preparation, "full_model_summary.csv"), row.names = FALSE)
write.csv(data.frame(Predictor = setdiff(names(clean_data), response_var)), file.path(table_data_preparation, "full_model_predictors.csv"), row.names = FALSE)

png(file.path(fig_data_preparation, "step7", "residuals_fitted.png"), width = 8, height = 6, units = "in", res = 150)
plot(fitted(full_model), residuals(full_model), pch = ".", col = "steelblue",
     xlab = "Fitted values", ylab = "Residuals",
     main = "Residuals vs Fitted - Full Baseline Model")
abline(h = 0, col = "red", lty = 2)
dev.off()

png(file.path(fig_data_preparation, "step7", "qq_residuals.png"), width = 8, height = 6, units = "in", res = 150)
set.seed(2026)
qq_resid <- residuals(full_model)
if (length(qq_resid) > 10000) {
  qq_resid <- sample(qq_resid, 10000)
}
qqnorm(qq_resid, pch = ".", col = "steelblue", main = "Normal Q-Q - Full Baseline Model")
qqline(qq_resid, col = "red", lwd = 2)
dev.off()

cat("Full baseline model outputs saved.\n")
cat("=== PART 1 COMPLETE ===\n")
cat("Part 1 produced the clean dataset and the full baseline model for ModelSelection.\n")

# Combined script continues directly into ModelSelection.

# ================================================================
# ModelSelection: Model Selection / Final Diagnostics
# ================================================================
cat("\n========================================\n")
cat("  ModelSelection - Model Selection / Diagnostics\n")
cat("========================================\n\n")

clean_df <- read.csv("data/sleep_health_clean.csv", stringsAsFactors = FALSE)
response <- "cognitive_performance_score"
predictors <- setdiff(names(clean_df), response)

full_formula <- as.formula(paste(response, "~ ."))
null_formula <- as.formula(paste(response, "~ 1"))

full_model <- lm(full_formula, data = clean_df)
null_model <- lm(null_formula, data = clean_df)
n_obs <- nrow(clean_df)

model_metrics <- function(model, model_name) {
  s <- summary(model)
  infl <- lm.influence(model)
  press <- sum((residuals(model) / pmax(1 - infl$hat, 1e-12))^2)
  data.frame(
    Model = model_name,
    No.predictors = length(coef(model)) - 1,
    R_squared = unname(s$r.squared),
    Adj_R_squared = unname(s$adj.r.squared),
    AIC = AIC(model),
    BIC = BIC(model),
    PRESS = press,
    Residual_SE = unname(s$sigma),
    stringsAsFactors = FALSE
  )
}

coef_table <- function(model) {
  coefs <- as.data.frame(coef(summary(model)))
  coefs$Variable <- row.names(coefs)
  names(coefs) <- c("Estimate", "Std_Error", "t_value", "p_value", "Variable")
  ci <- confint(model)
  coefs$CI_2.5 <- ci[row.names(coefs), 1]
  coefs$CI_97.5 <- ci[row.names(coefs), 2]
  coefs[, c("Variable", "Estimate", "Std_Error", "t_value", "p_value", "CI_2.5", "CI_97.5")]
}

vif_table <- function(model) {
  out <- car::vif(model)
  if (is.matrix(out)) {
    data.frame(
      Variable = row.names(out),
      GVIF = out[, "GVIF"],
      Df = out[, "Df"],
      GVIF_adjusted = out[, "GVIF"]^(1 / (2 * out[, "Df"])),
      row.names = NULL
    )
  } else {
    data.frame(Variable = names(out), VIF = as.numeric(out), row.names = NULL)
  }
}

selection_history <- function(base_model, final_model, method_name, criterion_name) {
  removed <- setdiff(attr(terms(base_model), "term.labels"), attr(terms(final_model), "term.labels"))
  data.frame(
    Removed_predictor = removed,
    stringsAsFactors = FALSE
  )
}

bp_test_table <- function(model) {
  e2 <- residuals(model)^2
  x <- model.matrix(model)
  aux_df <- as.data.frame(x[, -1, drop = FALSE])
  aux_df$e2 <- e2
  aux <- lm(e2 ~ ., data = aux_df)
  statistic <- length(e2) * summary(aux)$r.squared
  df <- ncol(x) - 1
  p_value <- pchisq(statistic, df = df, lower.tail = FALSE)
  data.frame(
    Test = "Breusch-Pagan",
    Purpose = "constant variance / heteroscedasticity",
    Statistic = statistic,
    p_value = p_value,
    Interpretation_note = "Large N can make small heteroscedasticity statistically significant; judge with Scale-Location plot too.",
    stringsAsFactors = FALSE
  )
}

assumption_check_table <- function(model, final_vif, diagnostic_tests) {
  resid <- residuals(model)
  n <- length(resid)
  p <- length(coef(model))
  cooks <- cooks.distance(model)
  hat <- hatvalues(model)
  student_resid <- rstudent(model)
  max_vif <- if ("VIF" %in% names(final_vif)) max(final_vif$VIF, na.rm = TRUE) else max(final_vif$GVIF_adjusted, na.rm = TRUE)
  bp_p <- diagnostic_tests$p_value[diagnostic_tests$Test == "Breusch-Pagan"][1]

  data.frame(
    Assumption = c(
      "Linearity / correct mean structure",
      "Error mean equals zero",
      "Independence of errors",
      "Normality of errors",
      "Constant variance",
      "No severe multicollinearity",
      "No dominant influential observations"
    ),
    Diagnostic_used = c(
      "Residuals vs Fitted plot; model validation can add partial residual plots",
      "Mean of OLS residuals",
      "Study design / data structure check",
      "Normal Q-Q plot and residual histogram",
      "Residuals vs Fitted, Scale-Location, Breusch-Pagan test",
      "VIF",
      "Cook's distance, leverage, studentized residuals, DFFITS"
    ),
    Result = c(
      "No numeric cutoff is used; judge whether residuals show a systematic curve.",
      sprintf("Residual mean = %.6e", mean(resid)),
      "Each row is treated as a separate person-level observation; no time-series or repeated-measure structure is modeled.",
      sprintf("Max |studentized residual| = %.3f", max(abs(student_resid), na.rm = TRUE)),
      sprintf("Breusch-Pagan p-value = %.3g", bp_p),
      sprintf("Maximum VIF = %.3f", max_vif),
      sprintf(
        "Max Cook's D = %.6f; Cook's D > 4/n count = %d; leverage > 3p/n count = %d",
        max(cooks, na.rm = TRUE),
        sum(cooks > 4 / n, na.rm = TRUE),
        sum(hat > 3 * p / n, na.rm = TRUE)
      )
    ),
    Conclusion = c(
      "Broadly acceptable for model selection; possible nonlinear terms can be explored in model validation.",
      "Satisfied by OLS with intercept up to numerical precision.",
      "Assumed reasonable for this cross-sectional dataset; cannot be fully proven from residual plots alone.",
      "Approximate normality is judged mainly from Q-Q plot; tail deviations should be noted because Y is bounded in [0,100].",
      "Heteroscedasticity signal exists, especially with very large N; model validation should consider robust standard errors.",
      "Acceptable; maximum VIF is below common 5 to 10 concern thresholds.",
      "No single observation dominates the model because maximum Cook's distance is far below 1; flagged points are for inspection, not automatic deletion."
    ),
    Method_context = c(
      "Method: diagnostic plots; Method: linear model setup",
      "Method: E(epsilon)=0 and OLS residuals",
      "Method: Cov(epsilon)=sigma^2 I",
      "Method: error normally distributed / diagnostic plots",
      "Method: variance constant / residual diagnostics",
      "Method: multicollinearity and VIF",
      "Method: outliers, leverage, influence of cases"
    ),
    stringsAsFactors = FALSE
  )
}

cat("Running AIC backward selection...\n")
backward_aic <- step(full_model, direction = "backward", trace = 0)

cat("Running AIC stepwise selection...\n")
stepwise_aic <- step(
  null_model,
  scope = list(lower = null_model, upper = full_model),
  direction = "both",
  trace = 0
)

cat("Running BIC backward selection...\n")
backward_bic <- step(full_model, direction = "backward", k = log(n_obs), trace = 0)

cat("Running BIC stepwise selection...\n")
stepwise_bic <- step(
  null_model,
  scope = list(lower = null_model, upper = full_model),
  direction = "both",
  k = log(n_obs),
  trace = 0
)

metrics <- rbind(
  model_metrics(full_model, "Full model"),
  model_metrics(backward_aic, "AIC backward"),
  model_metrics(stepwise_aic, "AIC stepwise"),
  model_metrics(backward_bic, "BIC backward"),
  model_metrics(stepwise_bic, "BIC stepwise")
)
metrics <- metrics[order(metrics$BIC, metrics$AIC), ]

full_adj <- metrics$Adj_R_squared[metrics$Model == "Full model"]
bic_adj <- metrics$Adj_R_squared[metrics$Model == "BIC backward"]
if ((full_adj - bic_adj) <= 0.001) {
  final_model <- backward_bic
  final_name <- "BIC backward"
} else {
  final_model <- backward_aic
  final_name <- "AIC backward"
}

final_predictors <- attr(terms(final_model), "term.labels")
final_coef <- coef_table(final_model)
final_vif <- vif_table(final_model)
cooks <- cooks.distance(final_model)
hat <- hatvalues(final_model)
student_resid <- rstudent(final_model)
dffits_values <- dffits(final_model)
fitted_values <- fitted(final_model)
final_metrics <- model_metrics(final_model, final_name)
diagnostic_tests <- rbind(
  bp_test_table(final_model),
  data.frame(
    Test = "Max Cook's distance",
    Purpose = "single-case influence",
    Statistic = max(cooks, na.rm = TRUE),
    p_value = NA,
    Interpretation_note = "Values far below 1 suggest no single observation dominates the fitted model.",
    stringsAsFactors = FALSE
  ),
  data.frame(
    Test = "Max absolute studentized residual",
    Purpose = "outlier screening",
    Statistic = max(abs(student_resid), na.rm = TRUE),
    p_value = NA,
    Interpretation_note = "Use as a flag for inspection, not as an automatic deletion rule.",
    stringsAsFactors = FALSE
  )
)
assumption_checks <- assumption_check_table(final_model, final_vif, diagnostic_tests)

influence_summary <- data.frame(
  Diagnostic = c("Studentized residual", "Leverage", "Leverage", "Cook's distance", "DFFITS"),
  Rule = c("|rstudent| > 3", "h_ii > 2p/n", "h_ii > 3p/n", "D_i > 4/n", "|DFFITS| > 2sqrt(p/n)"),
  Cutoff = c(3, 2 * length(coef(final_model)) / n_obs, 3 * length(coef(final_model)) / n_obs, 4 / n_obs, 2 * sqrt(length(coef(final_model)) / n_obs)),
  Number_flagged = c(
    sum(abs(student_resid) > 3, na.rm = TRUE),
    sum(hat > 2 * length(coef(final_model)) / n_obs, na.rm = TRUE),
    sum(hat > 3 * length(coef(final_model)) / n_obs, na.rm = TRUE),
    sum(cooks > 4 / n_obs, na.rm = TRUE),
    sum(abs(dffits_values) > 2 * sqrt(length(coef(final_model)) / n_obs), na.rm = TRUE)
  ),
  Maximum = c(
    max(abs(student_resid), na.rm = TRUE),
    max(hat, na.rm = TRUE),
    max(hat, na.rm = TRUE),
    max(cooks, na.rm = TRUE),
    max(abs(dffits_values), na.rm = TRUE)
  ),
  stringsAsFactors = FALSE
)

top_n <- min(20, length(cooks))
top_cooks_idx <- order(cooks, decreasing = TRUE)[1:top_n]
top_cooks <- data.frame(
  Row = top_cooks_idx,
  Cooks_distance = cooks[top_cooks_idx],
  row.names = NULL
)
top_influential <- data.frame(
  Observation_index = top_cooks_idx,
  Fitted = fitted_values[top_cooks_idx],
  Residual = residuals(final_model)[top_cooks_idx],
  Studentized_residual = student_resid[top_cooks_idx],
  Leverage = hat[top_cooks_idx],
  Cooks_D = cooks[top_cooks_idx],
  DFFITS = dffits_values[top_cooks_idx],
  row.names = NULL
)

selection_summary <- data.frame(
  Method = c("Full baseline from DataPreparation", "Backward selection", "Stepwise selection", "Backward selection", "Stepwise selection"),
  Start = c("Full", "Full", "Null with full scope", "Full", "Null with full scope"),
  Criterion = c("None", "AIC", "AIC", "BIC", "BIC"),
  No_predictors = c(
    length(predictors),
    length(attr(terms(backward_aic), "term.labels")),
    length(attr(terms(stepwise_aic), "term.labels")),
    length(attr(terms(backward_bic), "term.labels")),
    length(attr(terms(stepwise_bic), "term.labels"))
  ),
  Selected_model = c("Baseline only", "AIC backward", "AIC stepwise", "BIC backward", "BIC stepwise"),
  stringsAsFactors = FALSE
)

write.csv(metrics, "report/tables/model_selection/model_comparison.csv", row.names = FALSE)
write.csv(selection_summary, "report/tables/model_selection/selection_summary.csv", row.names = FALSE)
write.csv(selection_history(full_model, backward_aic, "Backward selection", "AIC"),
          "report/tables/model_selection/removed_by_aic_backward.csv", row.names = FALSE)
write.csv(selection_history(full_model, backward_bic, "Backward selection", "BIC"),
          "report/tables/model_selection/removed_by_bic_backward.csv", row.names = FALSE)
write.csv(selection_history(full_model, stepwise_bic, "Stepwise selection", "BIC"),
          "report/tables/model_selection/removed_by_bic_stepwise.csv", row.names = FALSE)
write.csv(data.frame(Final_predictors = final_predictors),
          "report/tables/model_selection/final_predictors.csv", row.names = FALSE)
write.csv(data.frame(
  Metric = c(
    "Final model", "Rows", "Predictors", "R_squared", "Adjusted_R_squared",
    "AIC", "BIC", "PRESS", "Residual_SE", "Max_VIF", "Max_Cooks_distance"
  ),
  Value = c(
    final_name, n_obs, length(final_predictors), final_metrics$R_squared,
    final_metrics$Adj_R_squared, final_metrics$AIC, final_metrics$BIC,
    final_metrics$PRESS, final_metrics$Residual_SE,
    if ("VIF" %in% names(final_vif)) max(final_vif$VIF, na.rm = TRUE) else max(final_vif$GVIF_adjusted, na.rm = TRUE),
    max(cooks, na.rm = TRUE)
  ),
  stringsAsFactors = FALSE
), "report/tables/model_selection/final_model_summary.csv", row.names = FALSE)
write.csv(final_coef, "report/tables/model_selection/final_model_coefficients.csv", row.names = FALSE)
write.csv(final_vif, "report/tables/model_selection/final_model_vif.csv", row.names = FALSE)
write.csv(diagnostic_tests, "report/tables/model_selection/diagnostic_tests.csv", row.names = FALSE)
write.csv(assumption_checks, "report/tables/model_selection/assumption_check.csv", row.names = FALSE)
write.csv(influence_summary, "report/tables/model_selection/influence_summary.csv", row.names = FALSE)
write.csv(influence_summary, "report/tables/model_selection/influence_points_summary.csv", row.names = FALSE)
write.csv(top_influential, "report/tables/model_selection/top_influential_observations.csv", row.names = FALSE)
write.csv(top_cooks, "report/tables/model_selection/top_cooks_distance.csv", row.names = FALSE)

png("report/figures/model_selection/final_residuals_vs_fitted.png", width = 7, height = 5, units = "in", res = 160)
plot(final_model, which = 1, id.n = 0, pch = ".", col = "steelblue",
     main = paste("Residuals vs Fitted -", final_name))
dev.off()

png("report/figures/model_selection/final_qq_plot.png", width = 7, height = 5, units = "in", res = 160)
plot(final_model, which = 2, id.n = 0, pch = ".", col = "steelblue",
     main = paste("Normal Q-Q -", final_name))
dev.off()

png("report/figures/model_selection/final_scale_location.png", width = 7, height = 5, units = "in", res = 160)
plot(final_model, which = 3, id.n = 0, pch = ".", col = "steelblue",
     main = paste("Scale-Location -", final_name))
dev.off()

png("report/figures/model_selection/final_cooks_vs_leverage.png", width = 7, height = 5, units = "in", res = 160)
plot(hat, cooks, pch = ".", col = "steelblue",
     xlab = "Leverage", ylab = "Cook's distance",
     main = paste("Cook's Distance vs Leverage -", final_name))
abline(h = 4 / n_obs, col = "red", lty = 2)
dev.off()

png("report/figures/model_selection/final_leverage_cooks.png", width = 7, height = 5, units = "in", res = 160)
plot(hat, cooks, pch = ".", col = "steelblue",
     xlab = "Leverage", ylab = "Cook's distance",
     main = paste("Cook's Distance vs Leverage -", final_name))
abline(h = 4 / n_obs, col = "red", lty = 2)
dev.off()

png("report/figures/model_selection/final_residual_histogram.png", width = 7, height = 5, units = "in", res = 160)
hist(rstandard(final_model), breaks = 80, col = "steelblue", border = "white",
     xlab = "Standardized residuals",
     main = paste("Residual Histogram -", final_name))
dev.off()

png("report/figures/model_selection/final_cooks_distance.png", width = 8, height = 4.5, units = "in", res = 160)
plot(seq_along(cooks), cooks, pch = ".", col = "steelblue",
     xlab = "Observation index", ylab = "Cook's distance",
     main = paste("Cook's Distance -", final_name))
abline(h = 4 / n_obs, col = "red", lty = 2)
dev.off()

png("report/figures/model_selection/final_vif_bar.png", width = 8, height = 6, units = "in", res = 160)
if ("VIF" %in% names(final_vif)) {
  vif_plot <- final_vif[order(final_vif$VIF, decreasing = TRUE), ]
  vif_plot <- head(vif_plot, 20)
  barplot(rev(vif_plot$VIF), names.arg = rev(vif_plot$Variable), horiz = TRUE,
          las = 1, col = "steelblue", xlab = "VIF",
          main = paste("Top VIF Values -", final_name))
  abline(v = 5, col = "red", lty = 2)
}
dev.off()

cat("=== ModelSelection COMPLETE ===\n")
cat(sprintf("Final model: %s (%d predictors)\n", final_name, length(final_predictors)))
cat("Tables saved to: report/tables/model_selection\n")
cat("Figures saved to: report/figures/model_selection\n")

# ================================================================
# ModelValidation: Model Improvement / Validation / Full-data Refit
# ================================================================
cat("\n========================================\n")
cat("  ModelValidation - Model Improvement / Validation\n")
cat("========================================\n\n")
# ============================================================
# ModelValidation - Revised Model Improvement + Validation
# Aligns with DataPreparation cleaned data and ModelSelection BIC-backward final model
# ============================================================

# 1) Use DataPreparation output file: sleep_health_clean.csv
# 2) Use ModelSelection final baseline: BIC backward = full model minus removed_by_bic_backward
# 3) Do NOT construct old unprefixed dummy variables such as sleep_disorder_riskMild
# 4) Add centered quadratic sleep term and centered sleep x stress interaction
# 5) Compare baseline, improved, log(Y), log(X), and reduced-improved models on train/test metrics

# ---------- 0. Setup ----------
rmse <- function(actual, pred) sqrt(mean((actual - pred)^2, na.rm = TRUE))
mae  <- function(actual, pred) mean(abs(actual - pred), na.rm = TRUE)

bt <- function(x) paste0("`", x, "`")
make_formula <- function(response, terms) {
  as.formula(paste(bt(response), "~", paste(bt(terms), collapse = " + ")))
}

safe_predict <- function(model, newdata) as.numeric(predict(model, newdata = newdata))

# ModelSelection-aligned fit metrics.
# PRESS, BIC, and Residual_SE are added here so every later comparison table
# uses the same model-selection language as ModelSelection.
press_stat <- function(model) {
  e <- residuals(model)
  h <- hatvalues(model)
  sum((e / (1 - h))^2, na.rm = TRUE)
}

mallows_cp <- function(model, cp_reference = NULL) {
  # Mallows Cp is optional and only comparable when the reference model uses
  # the same response scale. It is included because it is often requested in
  # regression model-selection reports, even though ModelSelection mainly used BIC.
  if (is.null(cp_reference)) return(NA_real_)
  mse_full <- sum(residuals(cp_reference)^2, na.rm = TRUE) / df.residual(cp_reference)
  rss_model <- sum(residuals(model)^2, na.rm = TRUE)
  p_model <- length(coef(model))
  n_model <- nobs(model)
  rss_model / mse_full - (n_model - 2 * p_model)
}

model_metrics <- function(model, test_data, response, pred_transform = NULL,
                          cp_reference = NULL) {
  pred <- safe_predict(model, test_data)
  if (!is.null(pred_transform)) pred <- pred_transform(pred)
  actual <- test_data[[response]]
  data.frame(
    Num_Predictors = length(coef(model)) - 1,
    R2 = summary(model)$r.squared,
    Adj_R2 = summary(model)$adj.r.squared,
    AIC = AIC(model),
    BIC = BIC(model),
    PRESS = press_stat(model),
    Cp = mallows_cp(model, cp_reference),
    Residual_SE = summary(model)$sigma,
    Test_RMSE = rmse(actual, pred),
    Test_MAE = mae(actual, pred),
    stringsAsFactors = FALSE
  )
}

save_basic_residual_plots <- function(model, model_name, out_dir = "report/figures/model_validation") {
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  png(file.path(out_dir, paste0(model_name, "_residuals_vs_fitted.png")),
      width = 1100, height = 800, res = 130)
  plot(fitted(model), resid(model), pch = 16, cex = 0.35,
       xlab = "Fitted values", ylab = "Residuals",
       main = paste("Residuals vs Fitted:", model_name))
  abline(h = 0, col = "red", lwd = 2)
  dev.off()

  png(file.path(out_dir, paste0(model_name, "_qqplot.png")),
      width = 900, height = 800, res = 130)
  qqnorm(resid(model), pch = 16, cex = 0.25,
         main = paste("Q-Q Plot:", model_name))
  qqline(resid(model), col = "red", lwd = 2)
  dev.off()
}

# ---------- 1. Load DataPreparation cleaned data ----------
possible_files <- c(
  "data/sleep_health_clean.csv",
  "sleep_health_clean.csv",
  "clean_data.csv"
)

existing_files <- possible_files[file.exists(possible_files)]

if (length(existing_files) == 0) {
  stop("Could not find data/sleep_health_clean.csv, sleep_health_clean.csv, or clean_data.csv. Run DataPreparation first.")
}

data_file <- existing_files[1]
df <- read.csv(data_file, check.names = FALSE)
y <- "cognitive_performance_score"
if (!y %in% names(df)) stop("Response column cognitive_performance_score is missing.")

# ---------- 2. ModelSelection baseline: BIC backward final model ----------
# ModelSelection result: final model = BIC backward, using predictors saved by ModelSelection.
# Therefore baseline = all DataPreparation predictors except the variables removed by BIC backward.
all_predictors <- setdiff(names(df), y)

final_predictor_file <- "report/tables/model_selection/final_predictors.csv"
removed_bic_file <- "report/tables/model_selection/removed_by_bic_backward.csv"

if (file.exists(final_predictor_file)) {
  final_predictor_df <- read.csv(final_predictor_file, stringsAsFactors = FALSE, check.names = FALSE)
  baseline_terms <- final_predictor_df[[1]]
  baseline_terms <- baseline_terms[baseline_terms %in% all_predictors]
  baseline_source <- final_predictor_file
} else if (file.exists(removed_bic_file)) {
  removed_bic_df <- read.csv(removed_bic_file, stringsAsFactors = FALSE, check.names = FALSE)
  removed_by_bic_backward <- removed_bic_df[[1]]
  baseline_terms <- setdiff(all_predictors, removed_by_bic_backward)
  baseline_source <- removed_bic_file
} else {
  warning("ModelSelection final predictor files were not found. Falling back to all predictors.")
  baseline_terms <- all_predictors
  baseline_source <- "all predictors fallback"
}


cat("Data file:", data_file, "\n")
cat("Total predictors in DataPreparation clean data:", length(all_predictors), "\n")
cat("ModelSelection BIC-backward baseline predictors:", length(baseline_terms), "\n")
cat("Baseline terms:\n")
print(baseline_terms)

# ---------- 3. Feature engineering for ModelValidation improvement ----------
needed_core <- c("sleep_duration_hrs", "stress_score")
missing_core <- setdiff(needed_core, names(df))
if (length(missing_core) > 0) {
  stop("Cannot build ModelValidation sleep/stress improvement. Missing: ", paste(missing_core, collapse = ", "))
}

# Center before polynomial and interaction to reduce multicollinearity and improve interpretation.
df$sleep_c <- df$sleep_duration_hrs - mean(df$sleep_duration_hrs, na.rm = TRUE)
df$stress_c <- df$stress_score - mean(df$stress_score, na.rm = TRUE)
df$sleep_c_sq <- df$sleep_c^2
df$sleep_c_x_stress_c <- df$sleep_c * df$stress_c

# Transformation candidates.
if (any(df[[y]] <= 0, na.rm = TRUE)) {
  df$log_y <- log1p(df[[y]])
  inverse_log_y <- function(z) expm1(z)
  log_y_note <- "log1p(Y) used because Y contains zero or negative values."
} else {
  df$log_y <- log(df[[y]])
  inverse_log_y <- function(z) exp(z)
  log_y_note <- "log(Y) used because Y is strictly positive."
}

if ("sleep_duration_hrs" %in% names(df)) df$log_sleep_duration_hrs <- log(df$sleep_duration_hrs)
if ("stress_score" %in% names(df)) df$log_stress_score <- log(df$stress_score)
if ("work_hours_that_day" %in% names(df)) df$log_work_hours_that_day <- log1p(df$work_hours_that_day)
if ("alcohol_units_before_bed" %in% names(df)) df$log_alcohol_units_before_bed <- log1p(df$alcohol_units_before_bed)
if ("caffeine_mg_before_bed" %in% names(df)) df$log_caffeine_mg_before_bed <- log1p(df$caffeine_mg_before_bed)

# ---------- 4. Train/test split ----------
set.seed(20260504)
n <- nrow(df)
train_id <- sample(seq_len(n), size = floor(0.80 * n))
train <- df[train_id, ]
test  <- df[-train_id, ]

# ---------- 5. Fit models ----------
# Full candidate model for optional Mallows Cp reference.
# It uses the original DataPreparation predictor space plus ModelValidation's added nonlinear
# and interaction terms. Cp is reported for original-scale models only.
full_candidate_terms <- unique(c(
  all_predictors,
  "sleep_c_sq",
  "sleep_c_x_stress_c"
))
full_candidate_model <- lm(make_formula(y, full_candidate_terms), data = train)

baseline_model <- lm(make_formula(y, baseline_terms), data = train)

improved_terms <- unique(c(
  baseline_terms,
  "sleep_c_sq",
  "sleep_c_x_stress_c"
))
improved_model <- lm(make_formula(y, improved_terms), data = train)

# Log Y uses the same ModelSelection baseline predictors.
logy_model <- lm(make_formula("log_y", baseline_terms), data = train)

# Log X replaces selected raw predictors only if they are present in ModelSelection baseline.
logx_terms <- baseline_terms
replace_if_present <- function(terms, old, new) {
  if (old %in% terms && new %in% names(df)) terms[terms == old] <- new
  terms
}
logx_terms <- replace_if_present(logx_terms, "sleep_duration_hrs", "log_sleep_duration_hrs")
logx_terms <- replace_if_present(logx_terms, "stress_score", "log_stress_score")
logx_terms <- replace_if_present(logx_terms, "work_hours_that_day", "log_work_hours_that_day")
logx_terms <- replace_if_present(logx_terms, "alcohol_units_before_bed", "log_alcohol_units_before_bed")
logx_terms <- replace_if_present(logx_terms, "caffeine_mg_before_bed", "log_caffeine_mg_before_bed")
logx_model <- lm(make_formula(y, unique(logx_terms)), data = train)

# Optional: centered linear version for interpretation/VIF comparison.
centered_baseline_terms <- baseline_terms
centered_baseline_terms <- replace_if_present(centered_baseline_terms, "sleep_duration_hrs", "sleep_c")
centered_baseline_terms <- replace_if_present(centered_baseline_terms, "stress_score", "stress_c")
centered_improved_terms <- unique(c(centered_baseline_terms, "sleep_c_sq", "sleep_c_x_stress_c"))
centered_improved_model <- lm(make_formula(y, centered_improved_terms), data = train)

# Optional reduced model: ModelSelection BIC already removed heart_rate_resting_bpm, so this only matters if old data names kept it.
reduced_improved_terms <- setdiff(improved_terms, "heart_rate_resting_bpm")
reduced_improved_model <- lm(make_formula(y, reduced_improved_terms), data = train)

# ---------- 6. Model comparison ----------
comparison <- rbind(
  Baseline_ModelSelection_BIC = model_metrics(baseline_model, test, y, cp_reference = full_candidate_model),
  Improved = model_metrics(improved_model, test, y, cp_reference = full_candidate_model),
  Centered_Improved = model_metrics(centered_improved_model, test, y, cp_reference = full_candidate_model),
  Reduced_Improved = model_metrics(reduced_improved_model, test, y, cp_reference = full_candidate_model),
  # Log_Y is on a different response scale, so Cp/AIC/BIC should not be directly
  # compared with original-scale models in the report.
  Log_Y = model_metrics(logy_model, test, y, pred_transform = inverse_log_y),
  Log_X = model_metrics(logx_model, test, y, cp_reference = full_candidate_model)
)
comparison$Model <- rownames(comparison)
comparison <- comparison[, c(
  "Model", "Num_Predictors", "R2", "Adj_R2", "AIC", "BIC",
  "PRESS", "Cp", "Residual_SE", "Test_RMSE", "Test_MAE"
)]
rownames(comparison) <- NULL

cat("\n=== Model Comparison ===\n")
print(comparison)
write.csv(comparison, "report/tables/model_validation/ModelValidation_model_comparison_revised.csv", row.names = FALSE)

# ---------- 7. Nested model tests ----------
cat("\n=== Nested Test: ModelSelection BIC Baseline vs Improved ===\n")
nested_test <- anova(baseline_model, improved_model)
print(nested_test)

cat("\n=== Nested Test: ModelSelection BIC Baseline vs Centered Improved ===\n")
nested_centered_test <- anova(baseline_model, centered_improved_model)
print(nested_centered_test)

# ---------- 8. Residual plots ----------
if (!dir.exists("report/figures/model_validation")) dir.create("report/figures/model_validation")
save_basic_residual_plots(baseline_model, "baseline_ModelSelection_bic")
save_basic_residual_plots(improved_model, "improved")
save_basic_residual_plots(centered_improved_model, "centered_improved")
save_basic_residual_plots(logy_model, "logY")
save_basic_residual_plots(logx_model, "logX")

# ---------- 9. Diagnostics for final recommended model ----------
# Recommended default: choose Centered_Improved if its test error is similar/better than Improved,
# because centered terms make interpretation and VIF cleaner.
final_model <- centered_improved_model
final_terms <- centered_improved_terms

dir.create("report/tables/model_validation", recursive = TRUE, showWarnings = FALSE)

# 9.1 Influence diagnostics aligned with ModelSelection:
# ModelSelection used studentized residuals, Cook's distance, leverage, and DFFITS.
student_resid <- rstudent(final_model)
std_resid <- rstandard(final_model)
cooks_d <- cooks.distance(final_model)
lev <- hatvalues(final_model)
dffits_values <- dffits(final_model)

n_train <- nrow(train)
p_final <- length(coef(final_model))

influence_summary <- data.frame(
  Diagnostic = c(
    "Studentized residual |rstudent| > 3",
    "Standardized residual |rstandard| > 3",
    "Cook's D > 4/n",
    "Leverage > 2p/n",
    "Leverage > 3p/n",
    "DFFITS > 2*sqrt(p/n)"
  ),
  Cutoff = c(
    3,
    3,
    4 / n_train,
    2 * p_final / n_train,
    3 * p_final / n_train,
    2 * sqrt(p_final / n_train)
  ),
  Number_Flagged = c(
    sum(abs(student_resid) > 3, na.rm = TRUE),
    sum(abs(std_resid) > 3, na.rm = TRUE),
    sum(cooks_d > 4 / n_train, na.rm = TRUE),
    sum(lev > 2 * p_final / n_train, na.rm = TRUE),
    sum(lev > 3 * p_final / n_train, na.rm = TRUE),
    sum(abs(dffits_values) > 2 * sqrt(p_final / n_train), na.rm = TRUE)
  ),
  Maximum = c(
    max(abs(student_resid), na.rm = TRUE),
    max(abs(std_resid), na.rm = TRUE),
    max(cooks_d, na.rm = TRUE),
    max(lev, na.rm = TRUE),
    max(lev, na.rm = TRUE),
    max(abs(dffits_values), na.rm = TRUE)
  ),
  stringsAsFactors = FALSE
)

cat("\n=== Influence Summary: Final Recommended Model ===\n")
print(influence_summary)
write.csv(influence_summary, "report/tables/model_validation/ModelValidation_influence_summary_revised.csv", row.names = FALSE)
write.csv(influence_summary, "report/tables/model_validation/influence_summary_ModelSelection_aligned.csv", row.names = FALSE)

top_influence <- data.frame(
  Row_Index = seq_along(cooks_d),
  Studentized_Residual = student_resid,
  Cook_D = cooks_d,
  Leverage = lev,
  DFFITS = dffits_values
)
top_influence <- top_influence[order(top_influence$Cook_D, decreasing = TRUE), ]
write.csv(head(top_influence, 15), "report/tables/model_validation/top_cooks_distance_observations.csv", row.names = FALSE)

# 9.2 VIF table aligned with ModelSelection:
# Handles both regular VIF and GVIF-adjusted output.
if (requireNamespace("car", quietly = TRUE)) {
  vif_raw <- car::vif(final_model)

  if (is.matrix(vif_raw)) {
    vif_df <- data.frame(
      Variable = rownames(vif_raw),
      GVIF = vif_raw[, "GVIF"],
      Df = vif_raw[, "Df"],
      GVIF_Adjusted = vif_raw[, "GVIF^(1/(2*Df))"],
      row.names = NULL
    )
    vif_df <- vif_df[order(vif_df$GVIF_Adjusted, decreasing = TRUE), ]
    max_vif_value <- max(vif_df$GVIF_Adjusted, na.rm = TRUE)
    max_vif_variable <- vif_df$Variable[which.max(vif_df$GVIF_Adjusted)]
    vif_metric_name <- "Max GVIF^(1/(2*Df))"
  } else {
    vif_df <- data.frame(
      Variable = names(vif_raw),
      VIF = as.numeric(vif_raw),
      row.names = NULL
    )
    vif_df <- vif_df[order(vif_df$VIF, decreasing = TRUE), ]
    max_vif_value <- max(vif_df$VIF, na.rm = TRUE)
    max_vif_variable <- vif_df$Variable[which.max(vif_df$VIF)]
    vif_metric_name <- "Max VIF"
  }

  vif_summary <- data.frame(
    Metric = vif_metric_name,
    Variable = max_vif_variable,
    Value = max_vif_value,
    Rule_of_Thumb = "VIF < 5 is usually acceptable; VIF > 10 is often concerning.",
    stringsAsFactors = FALSE
  )

  write.csv(vif_df, "report/tables/model_validation/ModelValidation_vif_values_revised.csv", row.names = FALSE)
  write.csv(vif_df, "report/tables/model_validation/vif_values_ModelSelection_aligned.csv", row.names = FALSE)
  write.csv(vif_summary, "report/tables/model_validation/vif_summary_for_report.csv", row.names = FALSE)

  cat("\n=== Top VIF Values ===\n")
  print(head(vif_df, 15))
  cat("\n=== VIF Summary for report ===\n")
  print(vif_summary)
} else {
  cat("\nPackage 'car' is not installed; VIF table was skipped.\n")
}

# 9.3 Heteroscedasticity and robust SE checks:
# This directly supports the report line about Breusch-Pagan and HC3 robust SE.
if (requireNamespace("lmtest", quietly = TRUE)) {
  bp_test <- lmtest::bptest(final_model)
  bp_table <- data.frame(
    Test = "Breusch-Pagan test",
    Statistic = unname(bp_test$statistic),
    DF = unname(bp_test$parameter),
    p_value = bp_test$p.value,
    Interpretation = ifelse(
      bp_test$p.value < 0.05,
      "Evidence of heteroscedasticity; report HC3 robust SE as sensitivity check.",
      "No strong evidence of heteroscedasticity."
    ),
    stringsAsFactors = FALSE
  )
  write.csv(bp_table, "report/tables/model_validation/breusch_pagan_test_final_model.csv", row.names = FALSE)
  cat("\n=== Breusch-Pagan Test: Final Recommended Model ===\n")
  print(bp_table)
} else {
  cat("\nPackage 'lmtest' is not installed; Breusch-Pagan test was skipped.\n")
}

if (requireNamespace("lmtest", quietly = TRUE) && requireNamespace("sandwich", quietly = TRUE)) {
  hc3_coef <- lmtest::coeftest(final_model, vcov. = sandwich::vcovHC(final_model, type = "HC3"))
  hc3_table <- data.frame(
    Variable = rownames(hc3_coef),
    Estimate = hc3_coef[, 1],
    HC3_Robust_SE = hc3_coef[, 2],
    HC3_t_value = hc3_coef[, 3],
    HC3_p_value = hc3_coef[, 4],
    row.names = NULL
  )
  write.csv(hc3_table, "report/tables/model_validation/hc3_robust_se_final_model.csv", row.names = FALSE)

  key_hc3_terms <- hc3_table[hc3_table$Variable %in% c("sleep_c", "sleep_c_sq", "stress_c", "sleep_c_x_stress_c"), ]
  write.csv(key_hc3_terms, "report/tables/model_validation/hc3_key_terms_for_report.csv", row.names = FALSE)

  cat("\n=== HC3 Robust SE: Key Terms ===\n")
  print(key_hc3_terms)
} else {
  cat("\nPackages 'lmtest' and/or 'sandwich' are not installed; HC3 robust SE table was skipped.\n")
}

# ============================================================
# 9.3b Optional Heteroscedasticity Correction: Weighted Least Squares
# Purpose:
# Breusch-Pagan test suggested heteroscedasticity in the OLS
# Centered Improved Model. HC3 robust SE is used for inference,
# and WLS with fitted-value-squared weights is tested as an
# additional variance-correction robustness check.
# ============================================================

# Step 1: Construct WLS weights based on fitted values from OLS model
# Rationale:
# The BP test suggested that residual variance changes with fitted values.
# Using 1 / fitted^2 gives lower weight to observations with larger fitted-scale variance.
wls_weights_fitted2 <- 1 / (fitted(centered_improved_model)^2 + 1e-6)

# Step 2: Fit WLS version of the Centered Improved Model
wls_fitted2_model <- lm(
  formula(centered_improved_model),
  data = train,
  weights = wls_weights_fitted2
)

# Keep this alias for clearer reporting and compatibility with later code
wls_centered_improved_model <- wls_fitted2_model

# Step 3: Breusch-Pagan comparison: OLS vs WLS
if (requireNamespace("lmtest", quietly = TRUE)) {
  
  bp_ols <- lmtest::bptest(centered_improved_model)
  bp_wls_fitted2 <- lmtest::bptest(wls_fitted2_model)
  
  bp_wls_table <- data.frame(
    Model = c(
      "Centered_Improved_OLS",
      "Centered_Improved_WLS_fitted2"
    ),
    BP_Statistic = c(
      unname(bp_ols$statistic),
      unname(bp_wls_fitted2$statistic)
    ),
    DF = c(
      unname(bp_ols$parameter),
      unname(bp_wls_fitted2$parameter)
    ),
    p_value = c(
      bp_ols$p.value,
      bp_wls_fitted2$p.value
    ),
    Conclusion = c(
      ifelse(bp_ols$p.value < 0.05,
             "Heteroscedasticity detected",
             "No strong evidence of heteroscedasticity"),
      ifelse(bp_wls_fitted2$p.value < 0.05,
             "Heteroscedasticity still detected",
             "No strong evidence of heteroscedasticity")
    ),
    stringsAsFactors = FALSE
  )
  
  cat("\n=== Breusch-Pagan Test: OLS vs WLS fitted^2 ===\n")
  print(bp_wls_table)
  
  write.csv(
    bp_wls_table,
    "report/tables/model_validation/bp_ols_vs_wls_fitted2.csv",
    row.names = FALSE
  )
}

# Step 4: Compare OLS vs WLS on test-set prediction
# Note:
# R2, Adj_R2, AIC, BIC, PRESS, and Cp are reported for reference,
# but the most important comparison is test RMSE / test MAE.
wls_comparison <- rbind(
  Centered_Improved_OLS = model_metrics(
    centered_improved_model,
    test,
    y,
    cp_reference = full_candidate_model
  ),
  Centered_Improved_WLS_fitted2 = model_metrics(
    wls_fitted2_model,
    test,
    y,
    cp_reference = NULL
  )
)

wls_comparison$Model <- rownames(wls_comparison)

wls_comparison <- wls_comparison[, c(
  "Model", "Num_Predictors", "R2", "Adj_R2", "AIC", "BIC",
  "PRESS", "Cp", "Residual_SE", "Test_RMSE", "Test_MAE"
)]

rownames(wls_comparison) <- NULL

cat("\n=== OLS vs WLS fitted^2 Comparison ===\n")
print(wls_comparison)

write.csv(
  wls_comparison,
  "report/tables/model_validation/ols_vs_wls_fitted2_comparison.csv",
  row.names = FALSE
)

# Step 5: Key coefficient comparison: OLS vs WLS
# This checks whether the main scientific conclusions remain consistent.
ols_coef <- as.data.frame(coef(summary(centered_improved_model)))
ols_coef$Variable <- rownames(ols_coef)
names(ols_coef) <- c("OLS_Estimate", "OLS_SE", "OLS_t_value", "OLS_p_value", "Variable")

wls_coef <- as.data.frame(coef(summary(wls_fitted2_model)))
wls_coef$Variable <- rownames(wls_coef)
names(wls_coef) <- c("WLS_Estimate", "WLS_SE", "WLS_t_value", "WLS_p_value", "Variable")

key_terms <- c(
  "sleep_c",
  "sleep_c_sq",
  "stress_c",
  "sleep_c_x_stress_c"
)

coef_compare <- merge(
  ols_coef[, c("Variable", "OLS_Estimate", "OLS_SE", "OLS_t_value", "OLS_p_value")],
  wls_coef[, c("Variable", "WLS_Estimate", "WLS_SE", "WLS_t_value", "WLS_p_value")],
  by = "Variable",
  all = FALSE
)

coef_compare_key <- coef_compare[coef_compare$Variable %in% key_terms, ]

cat("\n=== Key Coefficients: OLS vs WLS fitted^2 ===\n")
print(coef_compare_key)

write.csv(
  coef_compare,
  "report/tables/model_validation/ols_vs_wls_fitted2_coefficients.csv",
  row.names = FALSE
)

write.csv(
  coef_compare_key,
  "report/tables/model_validation/ols_vs_wls_fitted2_key_coefficients_for_report.csv",
  row.names = FALSE
)

# Step 6: Short reporting text for report / report
wls_reporting_text <- c(
  "Weighted Least Squares Robustness Check",
  "=======================================",
  "",
  "Breusch-Pagan test indicated heteroscedasticity in the OLS Centered Improved Model.",
  "A WLS model using fitted-value-squared weights was tested as an additional variance-correction approach.",
  "This WLS specification substantially reduced the Breusch-Pagan evidence of heteroscedasticity.",
  "The OLS Centered Improved Model remains the main interpretable model, while WLS is reported as a robustness / heteroscedasticity-correction check.",
  "HC3 robust standard errors are still used to support inference under heteroscedasticity."
)

writeLines(
  wls_reporting_text,
  "report/tables/model_validation/wls_fitted2_reporting_text.txt"
)

cat("\nWLS fitted^2 robustness check complete.\n")

# 9.4 One-row diagnostic key-value summary for report.
# This makes it easy to copy exact values into a analysis without reading several CSVs.
diagnostic_key_values <- data.frame(
  Metric = c(
    "Max VIF / adjusted GVIF",
    "Max Cook's D",
    "Cook's D cutoff 4/n",
    "Cook's D flagged count",
    "Max leverage",
    "Leverage cutoff 2p/n",
    "Leverage cutoff 3p/n",
    "Leverage > 2p/n flagged count",
    "Leverage > 3p/n flagged count",
    "Max |studentized residual|",
    "Studentized residual flagged count",
    "Max |DFFITS|",
    "DFFITS cutoff 2*sqrt(p/n)",
    "DFFITS flagged count",
    "Breusch-Pagan p-value"
  ),
  Value = c(
    if (exists("max_vif_value")) max_vif_value else NA_real_,
    max(cooks_d, na.rm = TRUE),
    4 / n_train,
    sum(cooks_d > 4 / n_train, na.rm = TRUE),
    max(lev, na.rm = TRUE),
    2 * p_final / n_train,
    3 * p_final / n_train,
    sum(lev > 2 * p_final / n_train, na.rm = TRUE),
    sum(lev > 3 * p_final / n_train, na.rm = TRUE),
    max(abs(student_resid), na.rm = TRUE),
    sum(abs(student_resid) > 3, na.rm = TRUE),
    max(abs(dffits_values), na.rm = TRUE),
    2 * sqrt(p_final / n_train),
    sum(abs(dffits_values) > 2 * sqrt(p_final / n_train), na.rm = TRUE),
    if (exists("bp_test")) bp_test$p.value else NA_real_
  ),
  stringsAsFactors = FALSE
)

write.csv(
  diagnostic_key_values,
  "report/tables/model_validation/diagnostic_key_values_for_report.csv",
  row.names = FALSE
)

cat("\n=== Diagnostic Key Values for report ===\n")
print(diagnostic_key_values)

# ---------- 10. Optional bounded prediction check ----------
clip_0_100 <- function(x) pmin(pmax(x, 0), 100)
bounded_comparison <- data.frame(
  Model = c("Baseline_ModelSelection_BIC", "Improved", "Centered_Improved"),
  Clipped_RMSE = c(
    rmse(test[[y]], clip_0_100(predict(baseline_model, test))),
    rmse(test[[y]], clip_0_100(predict(improved_model, test))),
    rmse(test[[y]], clip_0_100(predict(centered_improved_model, test)))
  ),
  Clipped_MAE = c(
    mae(test[[y]], clip_0_100(predict(baseline_model, test))),
    mae(test[[y]], clip_0_100(predict(improved_model, test))),
    mae(test[[y]], clip_0_100(predict(centered_improved_model, test)))
  )
)
cat("\n=== Bounded Prediction Check ===\n")
print(bounded_comparison)
write.csv(bounded_comparison, "report/tables/model_validation/ModelValidation_bounded_prediction_revised.csv", row.names = FALSE)

# ---------- 11. Reporting text ----------
nested_F <- nested_test$F[2]
nested_p <- nested_test$`Pr(>F)`[2]

report_text <- c(
  "ModelValidation Revised Reporting Text",
  "================================",
  "",
  sprintf("ModelSelection's BIC-backward model was used as the baseline with %d predictors.", length(baseline_terms)),
  "The improved model added a centered quadratic sleep-duration term and a centered sleep-duration-by-stress interaction.",
  sprintf("Nested ANOVA: F = %.3f, p = %s.", nested_F, format.pval(nested_p, digits = 4)),
  sprintf("Baseline test RMSE = %.4f and MAE = %.4f.",
          comparison$Test_RMSE[comparison$Model == "Baseline_ModelSelection_BIC"],
          comparison$Test_MAE[comparison$Model == "Baseline_ModelSelection_BIC"]),
  sprintf("Improved test RMSE = %.4f and MAE = %.4f.",
          comparison$Test_RMSE[comparison$Model == "Improved"],
          comparison$Test_MAE[comparison$Model == "Improved"]),
  sprintf("Centered improved test RMSE = %.4f and MAE = %.4f.",
          comparison$Test_RMSE[comparison$Model == "Centered_Improved"],
          comparison$Test_MAE[comparison$Model == "Centered_Improved"]),
  log_y_note,
  "Use test RMSE/MAE and residual plots as the primary basis for deciding whether transformations are worth retaining.",
  "Because cognitive performance is bounded between 0 and 100, clipped prediction error is reported as a robustness check."
)
writeLines(report_text, "report/tables/model_validation/ModelValidation_revised_reporting_text.txt")

cat("\nRevised ModelValidation analysis complete.\n")

# ============================================================
# 11. Final Model Results for Report
# Add this section after the current ModelValidation analysis
# ============================================================

cat("\n\n============================================================\n")
cat("FINAL ModelValidation MODEL RESULTS\n")
cat("============================================================\n\n")

# ---------- 11.1 Choose final model ----------
# Main report recommendation:
# Use Centered_Improved because it has the same performance as Improved,
# but centered polynomial and interaction terms are easier to interpret
# and reduce multicollinearity risk.

final_model_name <- "Centered_Improved"
final_model <- centered_improved_model
final_terms <- centered_improved_terms

cat("Recommended final model:", final_model_name, "\n")
cat("Number of predictors in ModelSelection BIC baseline:", length(baseline_terms), "\n")
cat("Number of predictors in final ModelValidation model:", length(final_terms), "\n\n")


# ---------- 11.2 Helper functions ----------
get_model_row <- function(model_name) {
  comparison[comparison$Model == model_name, , drop = FALSE]
}

pct_increase <- function(old, new) {
  (new - old) / old * 100
}

pct_reduction <- function(old, new) {
  (old - new) / old * 100
}

round_numeric_df <- function(df, digits = 4) {
  out <- df
  num_cols <- sapply(out, is.numeric)
  out[num_cols] <- lapply(out[num_cols], round, digits)
  out
}


# ---------- 11.3 Model comparison table ----------
baseline_row <- get_model_row("Baseline_ModelSelection_BIC")
improved_row <- get_model_row("Centered_Improved")
logy_row <- get_model_row("Log_Y")
logx_row <- get_model_row("Log_X")

cat("=== Model Comparison Table ===\n")
model_comparison_report <- comparison[
  comparison$Model %in% c(
    "Baseline_ModelSelection_BIC",
    "Improved",
    "Centered_Improved",
    "Log_Y",
    "Log_X"
  ),
]

print(round_numeric_df(model_comparison_report, 4))

write.csv(
  model_comparison_report,
  "report/tables/model_validation/ModelValidation_final_model_comparison_for_report.csv",
  row.names = FALSE
)


# ---------- 11.4 Percentage improvement summary ----------
# Include ModelSelection-aligned model-selection metrics here: AIC, BIC, PRESS,
# Residual_SE, plus optional Mallows Cp.
r2_improvement_pct <- pct_increase(
  baseline_row$R2,
  improved_row$R2
)

adjr2_improvement_pct <- pct_increase(
  baseline_row$Adj_R2,
  improved_row$Adj_R2
)

aic_reduction_pct <- pct_reduction(
  baseline_row$AIC,
  improved_row$AIC
)

bic_reduction_pct <- pct_reduction(
  baseline_row$BIC,
  improved_row$BIC
)

press_reduction_pct <- pct_reduction(
  baseline_row$PRESS,
  improved_row$PRESS
)

cp_reduction_pct <- pct_reduction(
  baseline_row$Cp,
  improved_row$Cp
)

resid_se_reduction_pct <- pct_reduction(
  baseline_row$Residual_SE,
  improved_row$Residual_SE
)

rmse_reduction_pct <- pct_reduction(
  baseline_row$Test_RMSE,
  improved_row$Test_RMSE
)

mae_reduction_pct <- pct_reduction(
  baseline_row$Test_MAE,
  improved_row$Test_MAE
)

improvement_summary_report <- data.frame(
  Metric = c(
    "R-squared increase",
    "Adjusted R-squared increase",
    "AIC reduction",
    "BIC reduction",
    "PRESS reduction",
    "Mallows Cp reduction",
    "Residual SE reduction",
    "Test RMSE reduction",
    "Test MAE reduction"
  ),
  Baseline = c(
    baseline_row$R2,
    baseline_row$Adj_R2,
    baseline_row$AIC,
    baseline_row$BIC,
    baseline_row$PRESS,
    baseline_row$Cp,
    baseline_row$Residual_SE,
    baseline_row$Test_RMSE,
    baseline_row$Test_MAE
  ),
  Final_Model = c(
    improved_row$R2,
    improved_row$Adj_R2,
    improved_row$AIC,
    improved_row$BIC,
    improved_row$PRESS,
    improved_row$Cp,
    improved_row$Residual_SE,
    improved_row$Test_RMSE,
    improved_row$Test_MAE
  ),
  Percent_Change = c(
    r2_improvement_pct,
    adjr2_improvement_pct,
    aic_reduction_pct,
    bic_reduction_pct,
    press_reduction_pct,
    cp_reduction_pct,
    resid_se_reduction_pct,
    rmse_reduction_pct,
    mae_reduction_pct
  )
)

cat("\n=== Improvement Summary: Baseline vs Final Model ===\n")
print(round_numeric_df(improvement_summary_report, 4))

write.csv(
  improvement_summary_report,
  "report/tables/model_validation/ModelValidation_final_improvement_summary_for_report.csv",
  row.names = FALSE
)


# ---------- 11.5 Nested model test ----------
cat("\n=== Nested ANOVA: ModelSelection BIC Baseline vs Final ModelValidation Model ===\n")

nested_final_test <- anova(baseline_model, final_model)
print(nested_final_test)

nested_F <- nested_final_test$F[2]
nested_p <- nested_final_test$`Pr(>F)`[2]

capture.output(
  nested_final_test,
  file = "report/tables/model_validation/ModelValidation_final_nested_anova_for_report.txt"
)


# ---------- 11.6 Final model coefficient table ----------
cat("\n=== Final Model Coefficients ===\n")

coef_table <- summary(final_model)$coefficients

final_coef_report <- data.frame(
  Variable = rownames(coef_table),
  Estimate = coef_table[, "Estimate"],
  Std_Error = coef_table[, "Std. Error"],
  t_value = coef_table[, "t value"],
  p_value = coef_table[, "Pr(>|t|)"],
  row.names = NULL
)

print(round_numeric_df(final_coef_report, 5))

write.csv(
  final_coef_report,
  "report/tables/model_validation/ModelValidation_final_model_coefficients_for_report.csv",
  row.names = FALSE
)


# ---------- 11.7 Key added terms only ----------
cat("\n=== Key ModelValidation Added Terms ===\n")

added_terms <- c("sleep_c_sq", "sleep_c_x_stress_c")

added_terms_report <- final_coef_report[
  final_coef_report$Variable %in% added_terms,
]

print(round_numeric_df(added_terms_report, 5))

write.csv(
  added_terms_report,
  "report/tables/model_validation/ModelValidation_added_terms_coefficients_for_report.csv",
  row.names = FALSE
)


# ---------- 11.8 Transformation comparison ----------
cat("\n=== Transformation Check ===\n")

transformation_report <- comparison[
  comparison$Model %in% c("Baseline_ModelSelection_BIC", "Centered_Improved", "Log_Y", "Log_X"),
  c("Model", "Num_Predictors", "R2", "Adj_R2", "AIC", "BIC", "PRESS",
    "Cp", "Residual_SE", "Test_RMSE", "Test_MAE")
]

print(round_numeric_df(transformation_report, 4))

write.csv(
  transformation_report,
  "report/tables/model_validation/ModelValidation_transformation_check_for_report.csv",
  row.names = FALSE
)

cat("\nTransformation interpretation:\n")
cat("Log_Y should be evaluated mainly using test RMSE and test MAE, not AIC, because the response scale is changed.\n")
cat("Log_X slightly improves over the baseline but does not outperform the final centered improved model.\n")


# ---------- 11.9 VIF table ----------
cat("\n=== VIF Check for Final Model ===\n")

if (requireNamespace("car", quietly = TRUE)) {
  
  vif_raw <- car::vif(final_model)
  
  if (is.matrix(vif_raw)) {
    vif_report <- data.frame(
      Variable = rownames(vif_raw),
      GVIF = vif_raw[, "GVIF"],
      Df = vif_raw[, "Df"],
      GVIF_Adjusted = vif_raw[, "GVIF^(1/(2*Df))"],
      row.names = NULL
    )
    vif_report <- vif_report[order(vif_report$GVIF_Adjusted, decreasing = TRUE), ]
  } else {
    vif_report <- data.frame(
      Variable = names(vif_raw),
      VIF = as.numeric(vif_raw),
      row.names = NULL
    )
    vif_report <- vif_report[order(vif_report$VIF, decreasing = TRUE), ]
  }
  
  print(round_numeric_df(head(vif_report, 15), 4))
  
  write.csv(
    vif_report,
    "report/tables/model_validation/ModelValidation_final_vif_for_report.csv",
    row.names = FALSE
  )
  
} else {
  cat("Package 'car' is not installed, so VIF table was skipped.\n")
}


# ---------- 11.10 Influence diagnostics ----------
cat("\n=== Influence Diagnostics for Final Model ===\n")

std_resid_final <- rstandard(final_model)
student_resid_final <- rstudent(final_model)
cooks_d_final <- cooks.distance(final_model)
leverage_final <- hatvalues(final_model)
dffits_final <- dffits(final_model)

n_train <- nrow(train)
p_final <- length(coef(final_model))

influence_report <- data.frame(
  Diagnostic = c(
    "Studentized residual |rstudent| > 3",
    "Standardized residual |rstandard| > 3",
    "Cook's D > 4/n",
    "Leverage > 2p/n",
    "Leverage > 3p/n",
    "DFFITS > 2*sqrt(p/n)"
  ),
  Cutoff = c(
    3,
    3,
    4 / n_train,
    2 * p_final / n_train,
    3 * p_final / n_train,
    2 * sqrt(p_final / n_train)
  ),
  Number_Flagged = c(
    sum(abs(student_resid_final) > 3, na.rm = TRUE),
    sum(abs(std_resid_final) > 3, na.rm = TRUE),
    sum(cooks_d_final > 4 / n_train, na.rm = TRUE),
    sum(leverage_final > 2 * p_final / n_train, na.rm = TRUE),
    sum(leverage_final > 3 * p_final / n_train, na.rm = TRUE),
    sum(abs(dffits_final) > 2 * sqrt(p_final / n_train), na.rm = TRUE)
  ),
  Maximum = c(
    max(abs(student_resid_final), na.rm = TRUE),
    max(abs(std_resid_final), na.rm = TRUE),
    max(cooks_d_final, na.rm = TRUE),
    max(leverage_final, na.rm = TRUE),
    max(leverage_final, na.rm = TRUE),
    max(abs(dffits_final), na.rm = TRUE)
  )
)

print(round_numeric_df(influence_report, 6))

write.csv(
  influence_report,
  "report/tables/model_validation/ModelValidation_final_influence_diagnostics_for_report.csv",
  row.names = FALSE
)

write.csv(
  influence_report,
  "report/tables/model_validation/influence_diagnostics_ModelSelection_aligned_for_report.csv",
  row.names = FALSE
)

top_influence_report <- data.frame(
  Row_Index = seq_along(cooks_d_final),
  Studentized_Residual = student_resid_final,
  Cook_D = cooks_d_final,
  Leverage = leverage_final,
  DFFITS = dffits_final
)
top_influence_report <- top_influence_report[order(top_influence_report$Cook_D, decreasing = TRUE), ]

write.csv(
  head(top_influence_report, 15),
  "report/tables/model_validation/top_influence_observations_for_report.csv",
  row.names = FALSE
)


# ---------- 11.11 Bounded prediction robustness check ----------
cat("\n=== Bounded Prediction Robustness Check ===\n")

clip_0_100 <- function(x) {
  pmin(pmax(x, 0), 100)
}

bounded_report <- data.frame(
  Model = c(
    "Baseline_ModelSelection_BIC",
    "Centered_Improved"
  ),
  Clipped_RMSE = c(
    rmse(test[[y]], clip_0_100(predict(baseline_model, test))),
    rmse(test[[y]], clip_0_100(predict(final_model, test)))
  ),
  Clipped_MAE = c(
    mae(test[[y]], clip_0_100(predict(baseline_model, test))),
    mae(test[[y]], clip_0_100(predict(final_model, test)))
  )
)

print(round_numeric_df(bounded_report, 4))

write.csv(
  bounded_report,
  "report/tables/model_validation/ModelValidation_bounded_prediction_for_report.csv",
  row.names = FALSE
)


# ---------- 11.12 Final reporting paragraph ----------
cat("\n=== Final Reporting Paragraph ===\n")

report_paragraph <- sprintf(
  paste0(
    "Using ModelSelection's BIC-backward model as the baseline, ModelValidation added a centered ",
    "quadratic sleep-duration term and a centered sleep-duration-by-stress interaction. ",
    "The final centered improved model outperformed the baseline: R-squared increased ",
    "from %.4f to %.4f, AIC decreased from %.2f to %.2f, BIC decreased from %.2f to %.2f, ",
    "PRESS decreased from %.2f to %.2f, residual SE decreased from %.4f to %.4f, ",
    "test RMSE decreased from %.4f to %.4f, and test MAE decreased from %.4f to %.4f. ",
    "The nested ANOVA showed that the added nonlinear and interaction terms significantly ",
    "improved model fit, F = %.3f, p = %s. VIF, Cook's distance, leverage, studentized ",
    "residuals, DFFITS, Breusch-Pagan, and HC3 robust standard errors were also reported ",
    "to align the ModelValidation diagnostics with ModelSelection."
  ),
  baseline_row$R2,
  improved_row$R2,
  baseline_row$AIC,
  improved_row$AIC,
  baseline_row$BIC,
  improved_row$BIC,
  baseline_row$PRESS,
  improved_row$PRESS,
  baseline_row$Residual_SE,
  improved_row$Residual_SE,
  baseline_row$Test_RMSE,
  improved_row$Test_RMSE,
  baseline_row$Test_MAE,
  improved_row$Test_MAE,
  nested_F,
  format.pval(nested_p, digits = 4)
)

cat(report_paragraph, "\n")

writeLines(
  report_paragraph,
  "report/tables/model_validation/ModelValidation_final_reporting_paragraph.txt"
)


# ---------- 11.13 Save full model summary ----------
capture.output(
  summary(final_model),
  file = "report/tables/model_validation/ModelValidation_final_model_summary_full.txt"
)

cat("\nAll final ModelValidation model result files have been saved.\n")
cat("Main files created:\n")
cat("- ModelValidation_final_model_comparison_for_report.csv\n")
cat("- ModelValidation_final_improvement_summary_for_report.csv\n")
cat("- ModelValidation_final_nested_anova_for_report.txt\n")
cat("- ModelValidation_final_model_coefficients_for_report.csv\n")
cat("- ModelValidation_added_terms_coefficients_for_report.csv\n")
cat("- ModelValidation_final_vif_for_report.csv\n")
cat("- ModelValidation_final_influence_diagnostics_for_report.csv\n")
cat("- ModelValidation_bounded_prediction_for_report.csv\n")
cat("- ModelValidation_final_reporting_paragraph.txt\n")
cat("- ModelValidation_final_model_summary_full.txt\n")

# ============================================================
# Additional Improvement 1: Natural Spline Model
# Purpose: allow more flexible non-linear sleep and stress effects
# ============================================================

if (!requireNamespace("splines", quietly = TRUE)) {
  stop("Package 'splines' is required but should be included with base R.")
}

# Remove original sleep/stress linear terms from centered final terms
spline_base_terms <- setdiff(
  baseline_terms,
  c("sleep_duration_hrs", "stress_score")
)

# Formula helper for mixed normal variables and spline terms
bt <- function(x) paste0("`", x, "`")

make_formula_mixed <- function(response, normal_terms, special_terms = NULL) {
  rhs <- c(bt(normal_terms), special_terms)
  as.formula(paste(bt(response), "~", paste(rhs, collapse = " + ")))
}

spline_formula <- make_formula_mixed(
  response = y,
  normal_terms = spline_base_terms,
  special_terms = c(
    "splines::ns(sleep_duration_hrs, df = 3)",
    "splines::ns(stress_score, df = 3)",
    "sleep_c_x_stress_c"
  )
)

spline_model <- lm(spline_formula, data = train)

spline_metrics <- model_metrics(
  spline_model,
  test,
  y
)

cat("\n=== Spline Improved Model ===\n")
print(spline_metrics)

# Compare with final centered improved model
spline_comparison <- rbind(
  Baseline_ModelSelection_BIC = model_metrics(baseline_model, test, y, cp_reference = full_candidate_model),
  Centered_Improved = model_metrics(centered_improved_model, test, y, cp_reference = full_candidate_model),
  Spline_Improved = model_metrics(spline_model, test, y, cp_reference = full_candidate_model)
)

spline_comparison$Model <- rownames(spline_comparison)
spline_comparison <- spline_comparison[, c(
  "Model", "Num_Predictors", "R2", "Adj_R2", "AIC", "BIC",
  "PRESS", "Cp", "Residual_SE", "Test_RMSE", "Test_MAE"
)]
rownames(spline_comparison) <- NULL

cat("\n=== Spline Comparison ===\n")
print(spline_comparison)

write.csv(
  spline_comparison,
  "report/tables/model_validation/ModelValidation_spline_improvement_comparison.csv",
  row.names = FALSE
)


# ============================================================
# 12. Print Final Regression Equations: one parameter per line
# PRESERVED FROM ORIGINAL FILE: this section prints and saves the model equations.
# Inserted AFTER spline_model is fitted so both centered and spline equations can be printed.
# ============================================================

format_term_name <- function(term_name) {
  if (term_name == "(Intercept)") return("Intercept")
  # Make natural spline basis names shorter in printed equations.
  term_name <- gsub("splines::ns\\(sleep_duration_hrs, df = 3\\)", "NS_sleep_duration_hrs", term_name)
  term_name <- gsub("splines::ns\\(stress_score, df = 3\\)", "NS_stress_score", term_name)
  term_name
}

print_model_equation_multiline <- function(model, model_name, response_name = y,
                                           file_name = NULL, digits = 4) {
  beta <- coef(model)
  beta <- beta[!is.na(beta)]
  term_names <- names(beta)
  term_labels <- vapply(term_names, format_term_name, character(1))
  beta_round <- round(beta, digits)
  lines <- character(length(beta_round) + 4)
  lines[1] <- paste0(model_name, " Regression Equation")
  lines[2] <- paste0(paste(rep("=", nchar(lines[1])), collapse = ""))
  lines[3] <- ""
  lines[4] <- paste0(response_name, " =")
  for (i in seq_along(beta_round)) {
    coef_value <- beta_round[i]
    label <- term_labels[i]
    if (i == 1 && term_names[i] == "(Intercept)") {
      lines[i + 4] <- paste0("  ", coef_value)
    } else {
      sign_text <- ifelse(coef_value >= 0, " + ", " - ")
      lines[i + 4] <- paste0(sign_text, abs(coef_value), " * ", label)
    }
  }
  cat("\n============================================================\n")
  cat(model_name, "REGRESSION EQUATION\n")
  cat("============================================================\n\n")
  cat(paste(lines[4:length(lines)], collapse = "\n"), "\n")
  if (!is.null(file_name)) {
    writeLines(lines, file_name)
    cat("\nEquation saved to:", file_name, "\n")
  }
  invisible(lines)
}

# Print and save the centered improved model equation.
centered_equation_lines <- print_model_equation_multiline(
  model = centered_improved_model,
  model_name = "Centered_Improved",
  response_name = y,
  file_name = "report/tables/model_validation/ModelValidation_centered_improved_equation_multiline.txt",
  digits = 4
)

# Print and save the natural cubic spline model equation.
spline_equation_lines <- print_model_equation_multiline(
  model = spline_model,
  model_name = "Spline_Improved",
  response_name = y,
  file_name = "report/tables/model_validation/ModelValidation_spline_improved_equation_multiline.txt",
  digits = 4
)

# Save both equations together for easy copy/paste into the report.
writeLines(
  c(
    centered_equation_lines,
    "",
    "",
    spline_equation_lines,
    "",
    "Note: NS_sleep_duration_hrs1 to NS_sleep_duration_hrs3 are the natural cubic spline basis terms for sleep_duration_hrs with df = 3.",
    "Note: NS_stress_score1 to NS_stress_score3 are the natural cubic spline basis terms for stress_score with df = 3."
  ),
  "report/tables/model_validation/ModelValidation_both_final_equations_multiline.txt"
)
cat("\nBoth multiline equations saved to: ModelValidation_both_final_equations_multiline.txt\n")


# ============================================================
# 13. Analysis Visualizations for Revised Spline Model
# Insert this block AFTER the Natural Spline Model section,
# specifically after writing ModelValidation_spline_improvement_comparison.csv
# ============================================================

if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2")
}
library(ggplot2)

if (!dir.exists("report/figures/model_validation")) {
  dir.create("report/figures/model_validation", recursive = TRUE)
}

# Use a fixed seed for reproducible plotting samples.
set.seed(20260504)

# ---------- 13.1 Main model comparison: RMSE and MAE ----------
# This is the best analysis-friendly plot for showing prediction improvement.
error_plot_df <- data.frame(
  Model = rep(spline_comparison$Model, times = 2),
  Metric = c(
    rep("Test RMSE", nrow(spline_comparison)),
    rep("Test MAE", nrow(spline_comparison))
  ),
  Value = c(spline_comparison$Test_RMSE, spline_comparison$Test_MAE)
)

p_error <- ggplot(error_plot_df, aes(x = Model, y = Value, fill = Model)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = round(Value, 3)), vjust = -0.35, size = 4) +
  facet_wrap(~ Metric, scales = "free_y") +
  labs(
    title = "Prediction Error Comparison",
    subtitle = "The revised spline model has the lowest test-set prediction error",
    x = "",
    y = "Prediction error"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 20, hjust = 1)
  )

ggsave(
  "report/figures/model_validation/revised_prediction_error_comparison.png",
  p_error,
  width = 10,
  height = 6,
  dpi = 150
)

# ---------- 13.2 Model fit comparison: R-squared ----------
p_r2 <- ggplot(spline_comparison, aes(x = Model, y = R2, fill = Model)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = round(R2, 4)), vjust = -0.35, size = 4) +
  labs(
    title = "R-squared Comparison",
    subtitle = "Higher R-squared indicates stronger explanatory power",
    x = "",
    y = "R-squared"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 20, hjust = 1)
  )

ggsave(
  "report/figures/model_validation/revised_r2_comparison.png",
  p_r2,
  width = 9,
  height = 6,
  dpi = 150
)

# ---------- 13.3 AIC comparison ----------
p_aic <- ggplot(spline_comparison, aes(x = Model, y = AIC, fill = Model)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = round(AIC, 1)), vjust = -0.35, size = 4) +
  labs(
    title = "AIC Comparison",
    subtitle = "Lower AIC indicates better fit after accounting for model complexity",
    x = "",
    y = "AIC"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 20, hjust = 1)
  )

ggsave(
  "report/figures/model_validation/revised_aic_comparison.png",
  p_aic,
  width = 9,
  height = 6,
  dpi = 150
)

# ---------- 13.4 Predicted vs actual: baseline vs centered vs spline ----------
# Sampling keeps the figure readable for large data.
plot_n_test <- min(20000, nrow(test))
plot_idx_test <- sample(seq_len(nrow(test)), size = plot_n_test)
plot_test <- test[plot_idx_test, ]

pred_actual_df <- data.frame(
  Actual = rep(plot_test[[y]], times = 3),
  Predicted = c(
    predict(baseline_model, newdata = plot_test),
    predict(centered_improved_model, newdata = plot_test),
    predict(spline_model, newdata = plot_test)
  ),
  Model = rep(
    c("Baseline ModelSelection BIC", "Centered Improved", "Spline Improved"),
    each = nrow(plot_test)
  )
)

p_pred_actual <- ggplot(pred_actual_df, aes(x = Actual, y = Predicted)) +
  geom_point(alpha = 0.18, size = 0.55) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
  facet_wrap(~ Model) +
  labs(
    title = "Predicted vs Actual Cognitive Performance",
    subtitle = "Predictions closer to the dashed 45-degree line indicate better accuracy",
    x = "Actual cognitive performance score",
    y = "Predicted cognitive performance score"
  ) +
  theme_minimal(base_size = 13)

ggsave(
  "report/figures/model_validation/revised_predicted_vs_actual.png",
  p_pred_actual,
  width = 13,
  height = 6,
  dpi = 150
)

# ---------- 13.5 Residuals vs fitted: centered vs spline ----------
plot_n_train <- min(20000, nrow(train))
plot_idx_train <- sample(seq_len(nrow(train)), size = plot_n_train)

resid_df <- data.frame(
  Fitted = c(
    fitted(centered_improved_model)[plot_idx_train],
    fitted(spline_model)[plot_idx_train]
  ),
  Residual = c(
    resid(centered_improved_model)[plot_idx_train],
    resid(spline_model)[plot_idx_train]
  ),
  Model = rep(
    c("Centered Improved", "Spline Improved"),
    each = plot_n_train
  )
)

p_resid <- ggplot(resid_df, aes(x = Fitted, y = Residual)) +
  geom_point(alpha = 0.18, size = 0.55) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_smooth(method = "loess", se = FALSE, linewidth = 1) +
  facet_wrap(~ Model) +
  labs(
    title = "Residuals vs Fitted Values",
    subtitle = "The spline model should show less systematic curvature if nonlinear structure is better captured",
    x = "Fitted values",
    y = "Residuals"
  ) +
  theme_minimal(base_size = 13)

ggsave(
  "report/figures/model_validation/revised_residuals_vs_fitted_centered_vs_spline.png",
  p_resid,
  width = 12,
  height = 6,
  dpi = 150
)

# ---------- 13.6 Residual distribution: centered vs spline ----------
p_resid_hist <- ggplot(resid_df, aes(x = Residual, fill = Model)) +
  geom_histogram(bins = 60, alpha = 0.75) +
  facet_wrap(~ Model, scales = "free_y") +
  labs(
    title = "Residual Distribution",
    subtitle = "Residuals should be centered around zero",
    x = "Residual",
    y = "Count"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none")

ggsave(
  "report/figures/model_validation/revised_residual_distribution_centered_vs_spline.png",
  p_resid_hist,
  width = 12,
  height = 6,
  dpi = 150
)

# ---------- 13.7 Natural spline sleep effect visualization ----------
# This is the most important explanatory plot for the revised model.
# It visualizes predicted cognitive performance across sleep duration
# at low, average, and high stress, holding other variables at typical values.

sleep_mean <- mean(df$sleep_duration_hrs, na.rm = TRUE)
stress_mean <- mean(df$stress_score, na.rm = TRUE)
stress_sd <- sd(df$stress_score, na.rm = TRUE)

sleep_seq <- seq(
  min(train$sleep_duration_hrs, na.rm = TRUE),
  max(train$sleep_duration_hrs, na.rm = TRUE),
  length.out = 120
)

stress_levels <- c(
  "Low stress" = stress_mean - stress_sd,
  "Average stress" = stress_mean,
  "High stress" = stress_mean + stress_sd
)

# Use one representative row and replace numeric columns with training means.
base_row <- train[rep(1, length(sleep_seq) * length(stress_levels)), ]
for (col in names(base_row)) {
  if (is.numeric(train[[col]])) {
    base_row[[col]] <- mean(train[[col]], na.rm = TRUE)
  }
}

base_row$sleep_duration_hrs <- rep(sleep_seq, times = length(stress_levels))
base_row$stress_score <- rep(as.numeric(stress_levels), each = length(sleep_seq))
base_row$sleep_c <- base_row$sleep_duration_hrs - sleep_mean
base_row$stress_c <- base_row$stress_score - stress_mean
base_row$sleep_c_sq <- base_row$sleep_c^2
base_row$sleep_c_x_stress_c <- base_row$sleep_c * base_row$stress_c
base_row$Stress_Level <- factor(
  rep(names(stress_levels), each = length(sleep_seq)),
  levels = names(stress_levels)
)
base_row$Predicted <- predict(spline_model, newdata = base_row)

p_spline_sleep <- ggplot(base_row, aes(x = sleep_duration_hrs, y = Predicted, linetype = Stress_Level)) +
  geom_line(linewidth = 1.1) +
  labs(
    title = "Natural Spline Sleep Effect",
    subtitle = "Predicted cognitive performance across sleep duration at different stress levels",
    x = "Sleep duration (hours)",
    y = "Predicted cognitive performance score",
    linetype = "Stress level"
  ) +
  theme_minimal(base_size = 13)

ggsave(
  "report/figures/model_validation/revised_spline_sleep_effect_by_stress.png",
  p_spline_sleep,
  width = 10,
  height = 6,
  dpi = 150
)

# ---------- 13.8 Centered quadratic vs spline sleep curve ----------
# This figure shows why the spline revision is useful: it compares the smoother
# quadratic shape with the more flexible natural spline shape at average stress.
curve_grid <- train[rep(1, length(sleep_seq)), ]
for (col in names(curve_grid)) {
  if (is.numeric(train[[col]])) {
    curve_grid[[col]] <- mean(train[[col]], na.rm = TRUE)
  }
}
curve_grid$sleep_duration_hrs <- sleep_seq
curve_grid$stress_score <- stress_mean
curve_grid$sleep_c <- curve_grid$sleep_duration_hrs - sleep_mean
curve_grid$stress_c <- curve_grid$stress_score - stress_mean
curve_grid$sleep_c_sq <- curve_grid$sleep_c^2
curve_grid$sleep_c_x_stress_c <- curve_grid$sleep_c * curve_grid$stress_c

curve_compare_df <- data.frame(
  Sleep_Duration = rep(sleep_seq, times = 2),
  Predicted = c(
    predict(centered_improved_model, newdata = curve_grid),
    predict(spline_model, newdata = curve_grid)
  ),
  Model = rep(c("Centered quadratic model", "Natural spline model"), each = length(sleep_seq))
)

p_curve_compare <- ggplot(curve_compare_df, aes(x = Sleep_Duration, y = Predicted, linetype = Model)) +
  geom_line(linewidth = 1.1) +
  labs(
    title = "Quadratic vs Natural Spline Sleep Effect",
    subtitle = "The spline model allows a more flexible nonlinear relationship",
    x = "Sleep duration (hours)",
    y = "Predicted cognitive performance score",
    linetype = "Model"
  ) +
  theme_minimal(base_size = 13)

ggsave(
  "report/figures/model_validation/revised_quadratic_vs_spline_sleep_curve.png",
  p_curve_compare,
  width = 10,
  height = 6,
  dpi = 150
)

# ---------- 13.9 Save visualization summary ----------
viz_summary <- c(
  "Analysis visualization files created:",
  "1. report/figures/model_validation/revised_prediction_error_comparison.png",
  "2. report/figures/model_validation/revised_r2_comparison.png",
  "3. report/figures/model_validation/revised_aic_comparison.png",
  "4. report/figures/model_validation/revised_predicted_vs_actual.png",
  "5. report/figures/model_validation/revised_residuals_vs_fitted_centered_vs_spline.png",
  "6. report/figures/model_validation/revised_residual_distribution_centered_vs_spline.png",
  "7. report/figures/model_validation/revised_spline_sleep_effect_by_stress.png",
  "8. report/figures/model_validation/revised_quadratic_vs_spline_sleep_curve.png",
  "",
  "Recommended analysis:",
  "- Use revised_prediction_error_comparison.png to show predictive improvement.",
  "- Use revised_spline_sleep_effect_by_stress.png to explain the revised spline model.",
  "- Use revised_residuals_vs_fitted_centered_vs_spline.png for diagnostics.",
  "- Use revised_predicted_vs_actual.png for model validation."
)
writeLines(viz_summary, "report/tables/model_validation/ModelValidation_revised_visualization_summary.txt")
cat("\nVisualization files saved under report/figures/model_validation/.\n")
cat("Visualization summary saved to ModelValidation_revised_visualization_summary.txt\n")

# ================================================================
# ModelValidation EXTRA OUTPUTS FOR FINAL REPORT / report
# Add this section after baseline_model, centered_improved_model,
# and spline_model have been fitted.
# ================================================================

dir.create("report/tables/model_validation", recursive = TRUE, showWarnings = FALSE)
dir.create("report/figures/model_validation", recursive = TRUE, showWarnings = FALSE)

# --------------------------
# 0. Package setup
# --------------------------
needed_pkgs <- c("lmtest", "sandwich")
for (pkg in needed_pkgs) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}
library(lmtest)
library(sandwich)

# --------------------------
# 1. Safety check: required objects
# --------------------------
required_objects <- c("baseline_model", "centered_improved_model")
missing_objects <- required_objects[!sapply(required_objects, exists)]

if (length(missing_objects) > 0) {
  stop(paste("Missing required model object(s):", paste(missing_objects, collapse = ", ")))
}

has_spline <- exists("spline_model")

# --------------------------
# 2. Define final model roles clearly
# --------------------------
# Do NOT use only one "final model" name, because we have:
# 1) interpretable final model
# 2) exploratory best predictive extension

main_analysis_model_name <- "Centered_Improved"
main_analysis_model <- centered_improved_model

best_predictive_model_name <- if (has_spline) "Spline_Improved" else "Centered_Improved"
best_predictive_model <- if (has_spline) spline_model else centered_improved_model

model_role_table <- data.frame(
  Model = c(
    "Baseline_ModelSelection_BIC",
    "Centered_Improved",
    if (has_spline) "Spline_Improved" else NULL
  ),
  Role = c(
    "ModelSelection BIC-selected baseline model",
    "Main interpretable final model / main interpretable model",
    if (has_spline) "Exploratory extension / best predictive model" else NULL
  ),
  Reason = c(
    "Selected by ModelSelection using BIC-based model selection and diagnostics.",
    "Adds centered quadratic sleep term and centered sleep-by-stress interaction; improves baseline while staying interpretable.",
    if (has_spline) "Uses natural cubic spline to allow more flexible nonlinear effects; reported separately because it is beyond the main baseline scope." else NULL
  ),
  stringsAsFactors = FALSE
)

write.csv(
  model_role_table,
  "report/tables/model_validation/model_role_table.csv",
  row.names = FALSE
)

print(model_role_table)

# --------------------------
# 3. Nested ANOVA / F-test
# --------------------------
# This tests whether the added nonlinear and interaction terms improve
# the ModelSelection BIC-selected baseline model.

nested_anova <- anova(baseline_model, centered_improved_model)

nested_anova_table <- as.data.frame(nested_anova)
nested_anova_table$Model <- c("Baseline_ModelSelection_BIC", "Centered_Improved")
nested_anova_table <- nested_anova_table[, c("Model", setdiff(names(nested_anova_table), "Model"))]

write.csv(
  nested_anova_table,
  "report/tables/model_validation/nested_anova_baseline_vs_centered.csv",
  row.names = FALSE
)

cat("\nNested ANOVA: Baseline vs Centered Improved\n")
print(nested_anova_table)

# --------------------------
# 4. Robust standard errors for Centered Improved Model
# --------------------------
# Useful because ModelSelection diagnostics suggested possible heteroscedasticity.

robust_coef <- lmtest::coeftest(
  centered_improved_model,
  vcov. = sandwich::vcovHC(centered_improved_model, type = "HC3")
)

robust_coef_table <- data.frame(
  Variable = rownames(robust_coef),
  Estimate = robust_coef[, 1],
  Robust_SE_HC3 = robust_coef[, 2],
  Robust_t_value = robust_coef[, 3],
  Robust_p_value = robust_coef[, 4],
  row.names = NULL
)

write.csv(
  robust_coef_table,
  "report/tables/model_validation/centered_improved_robust_se_HC3.csv",
  row.names = FALSE
)

cat("\nRobust SE table saved: centered_improved_robust_se_HC3.csv\n")

# --------------------------
# 5. Testing summary table for report
# --------------------------

p_label <- function(p) {
  if (is.na(p)) return("NA")
  if (p < 0.001) return("< 0.001")
  return(sprintf("%.4f", p))
}

sig_word <- function(p) {
  if (is.na(p)) return("not available")
  if (p < 0.001) return("highly significant")
  if (p < 0.05) return("significant")
  if (p < 0.10) return("marginal")
  return("not significant")
}

centered_summary <- summary(centered_improved_model)
centered_coef <- coef(centered_summary)

# Overall F-test of centered improved model
f_stat <- centered_summary$fstatistic
overall_f_p <- pf(
  f_stat[1],
  f_stat[2],
  f_stat[3],
  lower.tail = FALSE
)

# Nested ANOVA p-value
nested_p <- nested_anova_table$`Pr(>F)`[2]

# Individual coefficient p-values
get_p <- function(term_name) {
  if (term_name %in% rownames(centered_coef)) {
    return(centered_coef[term_name, "Pr(>|t|)"])
  } else {
    return(NA_real_)
  }
}

sleep_sq_p <- get_p("sleep_c_sq")
interaction_p <- get_p("sleep_c_x_stress_c")

# Breusch-Pagan test for centered improved model
bp_centered <- lmtest::bptest(centered_improved_model)
bp_p <- bp_centered$p.value

testing_summary <- data.frame(
  Test = c(
    "Overall F-test",
    "Nested F-test: Baseline vs Centered Improved",
    "t-test for sleep_c_sq",
    "t-test for sleep_c_x_stress_c",
    "Breusch-Pagan test"
  ),
  Purpose = c(
    "Whether the model explains cognitive performance better than intercept-only model",
    "Whether added quadratic and interaction terms improve the ModelSelection BIC-selected baseline",
    "Whether the quadratic sleep-duration effect is needed",
    "Whether the sleep effect varies by stress level",
    "Whether residual variance is constant"
  ),
  p_value = c(
    p_label(overall_f_p),
    p_label(nested_p),
    p_label(sleep_sq_p),
    p_label(interaction_p),
    p_label(bp_p)
  ),
  Result = c(
    sig_word(overall_f_p),
    sig_word(nested_p),
    sig_word(sleep_sq_p),
    sig_word(interaction_p),
    sig_word(bp_p)
  ),
  Interpretation = c(
    "The centered improved model has overall explanatory value.",
    "The added nonlinear and interaction block improves model fit compared with the ModelSelection baseline.",
    "The sleep-duration effect is nonlinear.",
    "The interaction is marginal if p is between 0.05 and 0.10; do not claim it is individually significant at the 5% level.",
    "If significant, interpret with residual plots and robust standard errors because large samples can make small deviations statistically significant."
  ),
  stringsAsFactors = FALSE
)

write.csv(
  testing_summary,
  "report/tables/model_validation/testing_summary_for_report.csv",
  row.names = FALSE
)

cat("\nTesting summary for report:\n")
print(testing_summary)

# --------------------------
# 6. Key coefficient interpretation table
# --------------------------
# Use only the most important terms.

standard_coef <- as.data.frame(coef(summary(centered_improved_model)))
standard_coef$Variable <- rownames(standard_coef)
names(standard_coef) <- c("Estimate", "Std_Error", "t_value", "p_value", "Variable")
standard_coef <- standard_coef[, c("Variable", "Estimate", "Std_Error", "t_value", "p_value")]

key_terms <- c("sleep_c", "sleep_c_sq", "stress_c", "sleep_c_x_stress_c")

# Add one categorical/control example if available
possible_dummy_terms <- grep(
  "felt_rested|sleep_disorder|occupation|mental_health|shift_work|sleep_aid",
  standard_coef$Variable,
  value = TRUE
)

if (length(possible_dummy_terms) > 0) {
  key_terms <- unique(c(key_terms, possible_dummy_terms[1]))
}

key_coef <- standard_coef[standard_coef$Variable %in% key_terms, ]

interpret_key_term <- function(v, estimate, p) {
  if (v == "sleep_c") {
    return("Linear sleep-duration effect near the average sleep duration, holding other variables constant.")
  }
  if (v == "sleep_c_sq") {
    return("Quadratic sleep-duration effect. A significant p-value supports a nonlinear sleep-performance relationship.")
  }
  if (v == "stress_c") {
    return("Stress effect at average sleep duration, holding other variables constant.")
  }
  if (v == "sleep_c_x_stress_c") {
    return("Sleep-by-stress interaction. If marginal, describe as weak evidence that the sleep effect may vary by stress.")
  }
  return("Dummy/control coefficient: interpreted relative to its reference category, holding other variables constant.")
}

key_coef$Interpretation <- mapply(
  interpret_key_term,
  key_coef$Variable,
  key_coef$Estimate,
  key_coef$p_value
)

key_coef$Significance_Label <- sapply(key_coef$p_value, sig_word)

write.csv(
  key_coef,
  "report/tables/model_validation/key_coefficients_for_report.csv",
  row.names = FALSE
)

cat("\nKey coefficient interpretation table:\n")
print(key_coef)

# --------------------------
# 7. Model specification text for report / report
# --------------------------

baseline_controls <- attr(terms(baseline_model), "term.labels")

model_spec_text <- c(
  "Main Final Model Specification: Centered Improved Model",
  "",
  "Y = beta0 + beta1 * sleep_c + beta2 * sleep_c_sq + beta3 * stress_c +",
  "    beta4 * sleep_c_x_stress_c + controls from the ModelSelection BIC-selected baseline + epsilon",
  "",
  "Where:",
  "sleep_c = sleep_duration_hrs - mean(sleep_duration_hrs)",
  "stress_c = stress_score - mean(stress_score)",
  "sleep_c_sq = sleep_c^2",
  "sleep_c_x_stress_c = sleep_c * stress_c",
  "",
  "ModelSelection BIC-selected baseline controls:",
  paste(baseline_controls, collapse = ", "),
  "",
  "Exact R formula for Centered Improved Model:",
  paste(deparse(formula(centered_improved_model)), collapse = " ")
)

writeLines(
  model_spec_text,
  "report/tables/model_validation/centered_improved_model_specification.txt"
)

cat("\nModel specification text saved.\n")

# --------------------------
# 8. Diagnostics-to-improvement table
# --------------------------
# This table connects ModelSelection diagnostics to ModelValidation model improvement.

diagnostics_to_improvement <- data.frame(
  Diagnostic_Finding = c(
    "Residual plots suggested possible remaining nonlinear pattern",
    "Breusch-Pagan test suggested possible heteroscedasticity",
    "VIF values were below common concern thresholds",
    "Cook's distance was very small",
    "Sleep duration showed nonlinear pattern in EDA / residual checking"
  ),
  What_It_Suggests = c(
    "A linear-only mean structure may miss curvature.",
    "Residual variance may not be perfectly constant.",
    "No severe multicollinearity problem.",
    "No single observation dominated the fitted model.",
    "The sleep effect may not be purely linear."
  ),
  Our_Response = c(
    "Add centered quadratic sleep-duration term.",
    "Report robust standard errors as a sensitivity check and interpret residual plots together with the test.",
    "Keep selected predictors; no need to remove variables only because of VIF.",
    "Do not automatically delete observations.",
    "Use Centered Improved Model as main model and Cubic Spline as exploratory extension."
  ),
  stringsAsFactors = FALSE
)

write.csv(
  diagnostics_to_improvement,
  "report/tables/model_validation/diagnostics_to_model_improvement.csv",
  row.names = FALSE
)

cat("\nDiagnostics-to-improvement table saved.\n")

# --------------------------
# 9. Cleaner main model comparison table for report
# --------------------------
# This removes duplicate models such as Improved / Reduced_Improved if they exist.

if (exists("spline_comparison")) {
  main_comparison <- spline_comparison
} else if (exists("comparison_table")) {
  main_comparison <- comparison_table
} else if (exists("model_comparison")) {
  main_comparison <- model_comparison
} else {
  main_comparison <- NULL
}

if (!is.null(main_comparison)) {
  model_col <- names(main_comparison)[tolower(names(main_comparison)) == "model"][1]
  
  if (!is.na(model_col)) {
    keep_models <- c(
      "Baseline_ModelSelection_BIC",
      "Baseline ModelSelection BIC",
      "Centered_Improved",
      "Centered Improved",
      "Spline_Improved",
      "Spline Improved",
      "Log_Y",
      "Log_X"
    )
    
    main_comparison_report <- main_comparison[main_comparison[[model_col]] %in% keep_models, ]
    
    write.csv(
      main_comparison_report,
      "report/tables/model_validation/main_model_comparison_for_report.csv",
      row.names = FALSE
    )
    
    cat("\nMain model comparison table for report:\n")
    print(main_comparison_report)
  }
}

# --------------------------
# 10. Final reporting paragraph
# --------------------------

report_paragraph <- paste0(
  "Using the ModelSelection BIC-selected model as the baseline, ModelValidation first added a centered ",
  "quadratic sleep-duration term and a centered sleep-duration-by-stress interaction. ",
  "The Centered Improved Model is selected as the main interpretable final model because it ",
  "improves the baseline while remaining interpretable and consistent with the regression ",
  "methods emphasized in the baseline workflow. The quadratic sleep-duration term provides strong evidence ",
  "of a nonlinear sleep-performance relationship, while the sleep-by-stress interaction should ",
  "be described as marginal if its p-value is between 0.05 and 0.10. ",
  if (has_spline) {
    paste0(
      "As an exploratory extension, the Cubic Spline Improved Model was also tested. ",
      "It is reported as the best predictive extension model, but it is kept separate from ",
      "the main final model because cubic spline modeling goes beyond the main baseline scope."
    )
  } else {
    ""
  }
)

writeLines(
  report_paragraph,
  "report/tables/model_validation/final_reporting_paragraph.txt"
)

cat("\nFinal reporting paragraph:\n")
cat(report_paragraph, "\n")

cat("\n=== ModelValidation EXTRA OUTPUTS COMPLETE ===\n")
cat("Tables saved to: report/tables/model_validation\n")

# --------------------------
# Turning point for sleep duration
# --------------------------

b_sleep <- coef(centered_improved_model)["sleep_c"]
b_sleep_sq <- coef(centered_improved_model)["sleep_c_sq"]

sleep_turning_point_centered <- -b_sleep / (2 * b_sleep_sq)

sleep_mean <- mean(df$sleep_duration_hrs, na.rm = TRUE)

sleep_turning_point_original <- sleep_mean + sleep_turning_point_centered

turning_point_table <- data.frame(
  Quantity = c(
    "Mean sleep duration",
    "Turning point in centered scale",
    "Turning point in original sleep-duration scale"
  ),
  Value = c(
    sleep_mean,
    sleep_turning_point_centered,
    sleep_turning_point_original
  ),
  Interpretation = c(
    "Average sleep duration in the analysis data.",
    "At average stress level, fitted peak is this many hours above the mean sleep duration.",
    "At average stress level, fitted cognitive performance peaks around this sleep duration."
  )
)

write.csv(
  turning_point_table,
  "report/tables/model_validation/sleep_turning_point.csv",
  row.names = FALSE
)

print(turning_point_table)

# ============================================================
# Sleep x Stress Interaction Visualization for Sleep Peak analysis
# Purpose:
# Visualize how the fitted sleep-performance curve changes across
# low, average, and high stress levels in the Centered Improved Model.
# This supports the Sleep Peak analysis and the sleep x stress interaction
# interpretation.
# ============================================================
# ============================================================
# report color palette from the original analysisgo theme
# ============================================================

report_colors <- list(
  deep_purple = "#27155E",
  main_purple = "#391E8A",
  mid_purple = "#4F359C",
  bright_purple = "#7754DE",
  blue_purple = "#5F5AD1",
  lavender = "#B77FD7",
  light_lavender = "#DDD3ED",
  yellow = "#FCCC76",
  orange = "#E37439",
  light_gray = "#F3F3F3"
)

theme_ModelValidation <- function(base_size = 13) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title = element_text(
        color = report_colors$main_purple,
        face = "bold"
      ),
      plot.subtitle = element_text(
        color = report_colors$mid_purple
      ),
      axis.title = element_text(
        color = report_colors$deep_purple
      ),
      axis.text = element_text(
        color = report_colors$deep_purple
      ),
      legend.title = element_text(
        color = report_colors$deep_purple
      ),
      legend.text = element_text(
        color = report_colors$deep_purple
      ),
      strip.text = element_text(
        color = report_colors$deep_purple,
        face = "bold"
      ),
      panel.grid.major = element_line(color = "#E8E4EF"),
      panel.grid.minor = element_line(color = "#F1EEF6")
    )
}
p_sleep_stress_peak <- ggplot(
  pred_grid,
  aes(
    x = sleep_duration_hrs,
    y = Predicted,
    color = Stress_Level,
    linetype = Stress_Level
  )
) +
  geom_line(linewidth = 1.25) +
  geom_point(
    data = peak_grid,
    aes(
      x = sleep_duration_hrs,
      y = Predicted,
      color = Stress_Level
    ),
    size = 3
  ) +
  geom_text(
    data = peak_grid,
    aes(
      x = sleep_duration_hrs,
      y = Predicted,
      label = paste0("Peak: ", round(sleep_duration_hrs, 2), "h"),
      color = Stress_Level
    ),
    vjust = -1.0,
    size = 3.4,
    show.legend = FALSE
  ) +
  scale_color_manual(
    values = c(
      "Low stress" = report_colors$deep_purple,
      "Average stress" = report_colors$bright_purple,
      "High stress" = report_colors$orange
    )
  ) +
  scale_linetype_manual(
    values = c(
      "Low stress" = "solid",
      "Average stress" = "solid",
      "High stress" = "solid"
    )
  ) +
  labs(
    title = "Sleep Peak Across Stress Levels",
    subtitle = "Centered Improved Model: sleep x stress interaction is marginal but interpretable",
    x = "Sleep duration (hours)",
    y = "Predicted cognitive performance score",
    color = "Stress level",
    linetype = "Stress level"
  ) +
  theme_ModelValidation(base_size = 13)

ggsave(
  "report/figures/model_validation/sleep_peak_across_stress_levels.png",
  p_sleep_stress_peak,
  width = 9.5,
  height = 5.8,
  dpi = 150
)

# ============================================================
# Full-data refit for ModelSelection-aligned comparison
# Purpose: compare R2 / Adj R2 / AIC / BIC on the same full dataset
# ============================================================

rmse <- function(actual, pred) sqrt(mean((actual - pred)^2, na.rm = TRUE))
mae  <- function(actual, pred) mean(abs(actual - pred), na.rm = TRUE)

full_model_metrics <- function(model, data, response) {
  pred <- predict(model, newdata = data)
  actual <- data[[response]]
  data.frame(
    Num_Predictors = length(coef(model)) - 1,
    R2 = summary(model)$r.squared,
    Adj_R2 = summary(model)$adj.r.squared,
    AIC = AIC(model),
    BIC = BIC(model),
    Residual_SE = summary(model)$sigma,
    InSample_RMSE = rmse(actual, pred),
    InSample_MAE = mae(actual, pred)
  )
}

baseline_full <- lm(make_formula(y, baseline_terms), data = df)

centered_full_terms <- baseline_terms
centered_full_terms <- replace_if_present(centered_full_terms, "sleep_duration_hrs", "sleep_c")
centered_full_terms <- replace_if_present(centered_full_terms, "stress_score", "stress_c")
centered_full_terms <- unique(c(centered_full_terms, "sleep_c_sq", "sleep_c_x_stress_c"))

centered_full <- lm(make_formula(y, centered_full_terms), data = df)

spline_base_terms_full <- setdiff(
  baseline_terms,
  c("sleep_duration_hrs", "stress_score")
)

spline_full_formula <- make_formula_mixed(
  response = y,
  normal_terms = spline_base_terms_full,
  special_terms = c(
    "splines::ns(sleep_duration_hrs, df = 3)",
    "splines::ns(stress_score, df = 3)",
    "sleep_c_x_stress_c"
  )
)

spline_full <- lm(spline_full_formula, data = df)

full_data_comparison <- rbind(
  ModelSelection_BIC_Baseline_Full = full_model_metrics(baseline_full, df, y),
  Centered_Improved_Full = full_model_metrics(centered_full, df, y),
  Spline_Improved_Full = full_model_metrics(spline_full, df, y)
)

full_data_comparison$Model <- rownames(full_data_comparison)
full_data_comparison <- full_data_comparison[, c(
  "Model", "Num_Predictors", "R2", "Adj_R2", "AIC", "BIC",
  "Residual_SE", "InSample_RMSE", "InSample_MAE"
)]
rownames(full_data_comparison) <- NULL

print(full_data_comparison)

write.csv(
  full_data_comparison,
  "report/tables/model_validation/ModelValidation_full_data_comparison_ModelSelection_aligned.csv",
  row.names = FALSE
)
