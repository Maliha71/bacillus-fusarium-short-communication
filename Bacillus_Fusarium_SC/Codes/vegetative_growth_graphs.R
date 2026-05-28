# ============================================================
# Smart Graphical Presentation of Treatment Effects in R
# Creates: Heatmap, Overall ranking, Dumbbell plot, Radar chart,
# ranking CSV, and Word report.
#
# IMPORTANT:
# 1. "parameters" must use the EXACT column names from Veg.csv.
# 2. "parameter_labels" is only for graph display names.
# ============================================================

# Install packages once if needed:
# install.packages(c("tidyverse", "officer", "flextable", "scales"))

library(tidyverse)
library(officer)
library(flextable)
library(scales)
library(readr)

# -----------------------------
# 0. File paths
# -----------------------------
# CHANGE THIS FOLDER ONLY if your files are somewhere else.
OUT_DIR <- "D:/Foundation Training 33rd/Assignments-2/M 18 Short Communcaiton/1/Writiing/2"

# Veg.csv must be inside OUT_DIR.
INPUT_CSV <- file.path(OUT_DIR, "Veg.csv")

# Create output folder if it does not exist.
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

# Output files
heatmap_path <- file.path(OUT_DIR, "01_heatmap_treatment_effects.png")
ranking_path <- file.path(OUT_DIR, "02_overall_treatment_ranking.png")
dumbbell_path <- file.path(OUT_DIR, "03_dumbbell_30_vs_60_DAS.png")
radar_path <- file.path(OUT_DIR, "04_radar_selected_treatments_60_DAS.png")
ranking_csv_path <- file.path(OUT_DIR, "overall_treatment_ranking.csv")
report_path <- file.path(OUT_DIR, "Treatment_Effect_Graphical_Report_R.docx")

# -----------------------------
# 1. Load and prepare the data
# -----------------------------
df <- read_csv(INPUT_CSV, show_col_types = FALSE)

# Check loaded data
print(head(df))
print(names(df))

# -----------------------------
# REAL CSV COLUMN NAMES
# -----------------------------
# Do NOT write full names here.
# These names must match your Veg.csv column names exactly.
parameters <- c(
  "PH Mean",
  "Leaf length",
  "Leaf num",
  "Leaf Diameter",
  "Stem length",
  "Stem dia (mm)"
)

# -----------------------------
# DISPLAY NAMES FOR FIGURES
# -----------------------------
# You can change these full names/units.
# These are only used for x-axis/radar labels.
parameter_labels <- c(
  "PH Mean" = "Plant height (cm)",
  "Leaf length" = "Leaf length (cm)",
  "Leaf num" = "Number of leaves",
  "Leaf Diameter" = "Leaf diameter (cm)",
  "Stem length" = "Stem length (cm)",
  "Stem dia (mm)" = "Stem diameter (mm)"
)

# Letter columns from Veg.csv
letter_cols <- c(
  "PH Mean" = "PH Letter",
  "Leaf length" = "Leaf length Letter",
  "Leaf num" = "Leaf num Letter",
  "Leaf Diameter" = "Leaf Diameter Letter",
  "Stem length" = "Stem length Letter",
  "Stem dia (mm)" = "Stem dia Letter"
)

selected_radar <- c("T7", "T8", "T11", "T12", "T1", "T0")

# Check required CSV columns before plotting.
# This checks ONLY real CSV column names, not display labels.
required_cols <- c("Treatment", "DAS", parameters, unname(letter_cols))
missing_cols <- setdiff(required_cols, names(df))

if (length(missing_cols) > 0) {
  stop(
    paste0(
      "These required columns are missing from Veg.csv: ",
      paste(missing_cols, collapse = ", ")
    )
  )
}

# Sort treatments naturally: T0, T1, ..., T13
treatment_key <- function(x) {
  as.numeric(str_remove(as.character(x), "^T"))
}

treatments <- df %>%
  distinct(Treatment) %>%
  mutate(key = treatment_key(Treatment)) %>%
  arrange(key) %>%
  pull(Treatment)

das_values <- sort(unique(df$DAS))

# Min-max normalization within each DAS and each parameter.
# This lets variables with different units contribute fairly.
norm_df <- df

# Create score columns first.
for (p in parameters) {
  norm_df[[paste0(p, "_score")]] <- NA_real_
}

for (das in das_values) {
  for (p in parameters) {
    score_col <- paste0(p, "_score")

    vals <- norm_df %>%
      filter(DAS == das) %>%
      pull(all_of(p))

    mn <- min(vals, na.rm = TRUE)
    mx <- max(vals, na.rm = TRUE)

    if (mx == mn) {
      norm_df[[score_col]][norm_df$DAS == das] <- 50
    } else {
      norm_df[[score_col]][norm_df$DAS == das] <-
        (norm_df[[p]][norm_df$DAS == das] - mn) / (mx - mn) * 100
    }
  }
}

score_cols <- paste0(parameters, "_score")

norm_df <- norm_df %>%
  rowwise() %>%
  mutate(`Overall score` = mean(c_across(all_of(score_cols)), na.rm = TRUE)) %>%
  ungroup()

ranking <- norm_df %>%
  group_by(Treatment) %>%
  summarise(`Overall score` = mean(`Overall score`, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(`Overall score`)) %>%
  mutate(Rank = row_number())

# -----------------------------
# 2. Graph 1: Heatmap with mean values + letters
# -----------------------------
heat_list <- list()

for (p in parameters) {
  score_col <- paste0(p, "_score")
  letter_col <- letter_cols[[p]]

  heat_list[[p]] <- norm_df %>%
    transmute(
      Treatment = Treatment,
      DAS = DAS,
      Parameter = p,
      Mean = .data[[p]],
      Letter = .data[[letter_col]],
      Score = .data[[score_col]],
      Label = paste0(sprintf("%.1f", .data[[p]]), "\n", .data[[letter_col]])
    )
}

heat_df <- bind_rows(heat_list)

# Correct x-axis order:
# All parameters for 30 DAS, then all parameters for 60 DAS
# Uses full display labels, but keeps real CSV column names internally.
heat_x_levels <- c()

for (das in das_values) {
  for (p in parameters) {
    heat_x_levels <- c(
      heat_x_levels,
      paste0(parameter_labels[[p]], "\n", das, " DAS")
    )
  }
}

heat_df <- heat_df %>%
  mutate(
    Treatment = factor(Treatment, levels = treatments),
    Parameter = factor(Parameter, levels = parameters),
    ParameterLabel = parameter_labels[as.character(Parameter)],
    XLabel = paste0(ParameterLabel, "\n", DAS, " DAS"),
    XLabel = factor(XLabel, levels = heat_x_levels)
  )

heatmap_plot <- ggplot(heat_df, aes(x = XLabel, y = Treatment, fill = Score)) +

  # Heatmap box/grid
  geom_tile(color = "white", linewidth = 0.35) +

  # Inside heatmap mean + ANOVA letters
  # CHANGE size = 4.2 to 4.5/4.8 if you want larger inside letters.
  geom_text(
    aes(label = Label, color = Score > 60),
    size = 4.2,
    fontface = "bold",
    lineheight = 0.95
  ) +

  scale_color_manual(values = c("black", "white"), guide = "none") +

  # Professional agriculture-friendly palette
  scale_fill_gradientn(
    colours = c("#F7FCF0", "#C7E9B4", "#41B6C4", "#225EA8", "#081D58"),
    limits = c(0, 100),
    name = "Normalized score\n(0-100 within DAS)"
  ) +

  labs(
    title = "Treatment Effect Heatmap: normalized intensity with mean and ANOVA letter",
    x = "Growth parameters at observation dates",
    y = "Treatment"
  ) +

  theme_minimal(base_size = 15) +
  theme(
    plot.title = element_text(face = "bold", size = 20, hjust = 0.5),

    # X-axis labels
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      size = 14,
      face = "bold"
    ),

    # Y-axis labels
    axis.text.y = element_text(
      size = 14,
      face = "bold"
    ),

    # Axis titles
    axis.title.x = element_text(
      size = 15,
      face = "bold",
      margin = margin(t = 12)
    ),
    axis.title.y = element_text(
      size = 15,
      face = "bold",
      margin = margin(r = 12)
    ),

    # Legend
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 11),

    panel.grid = element_blank()
  )

ggsave(
  heatmap_path,
  heatmap_plot,
  width = 18,
  height = 10,
  dpi = 300
)

# -----------------------------
# 3. Graph 2: Overall treatment ranking
# -----------------------------
rank_plot_df <- ranking %>%
  arrange(`Overall score`) %>%
  mutate(Treatment = factor(Treatment, levels = Treatment))

ranking_plot <- ggplot(rank_plot_df, aes(x = `Overall score`, y = Treatment)) +
  geom_col(width = 0.72, fill = "#225EA8") +
  geom_text(
    aes(label = paste0("Rank ", Rank, " | ", sprintf("%.1f", `Overall score`))),
    hjust = -0.05,
    size = 3.8,
    fontface = "bold"
  ) +
  scale_x_continuous(limits = c(0, 105), breaks = pretty_breaks(n = 8)) +
  labs(
    title = "Overall Treatment Ranking across 30 and 60 DAS",
    x = "Average normalized score across all six parameters",
    y = "Treatment"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 18, hjust = 0.5),
    axis.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )

ggsave(ranking_path, ranking_plot, width = 12, height = 7, dpi = 300)

# -----------------------------
# 4. Graph 3: Dumbbell plot 30 vs 60 DAS overall score
# -----------------------------
start_das <- as.character(min(das_values))
end_das <- as.character(max(das_values))

pivot_score <- norm_df %>%
  select(Treatment, DAS, `Overall score`) %>%
  pivot_wider(names_from = DAS, values_from = `Overall score`) %>%
  mutate(Change = .data[[end_das]] - .data[[start_das]]) %>%
  arrange(Change) %>%
  mutate(Treatment = factor(Treatment, levels = Treatment))

dumbbell_plot <- ggplot(pivot_score, aes(y = Treatment)) +
  geom_segment(
    aes(x = .data[[start_das]], xend = .data[[end_das]], yend = Treatment),
    linewidth = 1.1,
    alpha = 0.65
  ) +
  geom_point(aes(x = .data[[start_das]], shape = paste0(start_das, " DAS")), size = 3.8) +
  geom_point(aes(x = .data[[end_das]], shape = paste0(end_das, " DAS")), size = 3.8) +
  geom_text(
    aes(
      x = pmax(.data[[start_das]], .data[[end_das]]) + 1.2,
      label = sprintf("%+.1f", Change)
    ),
    size = 3.6,
    hjust = 0,
    fontface = "bold"
  ) +
  scale_x_continuous(limits = c(0, 105), breaks = pretty_breaks(n = 8)) +
  labs(
    title = paste0("Dumbbell Plot: treatment score shift from ", start_das, " DAS to ", end_das, " DAS"),
    x = "Overall normalized score",
    y = "Treatment",
    shape = "Observation date"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 18, hjust = 0.5),
    axis.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

ggsave(dumbbell_path, dumbbell_plot, width = 12, height = 7.5, dpi = 300)

# -----------------------------
# 5. Graph 4: Radar chart for selected treatments at 60 DAS
# -----------------------------
# Radar chart labels also use full display names.
radar_categories <- unname(parameter_labels[parameters])

radar_df <- norm_df %>%
  filter(DAS == max(das_values), Treatment %in% selected_radar) %>%
  mutate(Treatment = factor(Treatment, levels = selected_radar)) %>%
  arrange(Treatment) %>%
  select(Treatment, all_of(score_cols)) %>%
  pivot_longer(
    cols = all_of(score_cols),
    names_to = "Parameter",
    values_to = "Score"
  ) %>%
  mutate(
    Parameter = str_remove(Parameter, "_score$"),
    Parameter = factor(Parameter, levels = parameters, labels = radar_categories),
    AxisID = as.numeric(Parameter)
  )

# Close each treatment polygon by repeating first point at the end.
radar_closed <- radar_df %>%
  group_by(Treatment) %>%
  arrange(AxisID, .by_group = TRUE) %>%
  group_modify(~ bind_rows(.x, slice(.x, 1) %>% mutate(AxisID = max(.x$AxisID) + 1))) %>%
  ungroup() %>%
  mutate(
    ParameterLabel = if_else(
      AxisID == length(parameters) + 1,
      radar_categories[1],
      as.character(Parameter)
    )
  )

radar_axis_labels <- tibble(
  AxisID = seq_along(radar_categories),
  ParameterLabel = radar_categories
)

radar_plot <- ggplot(radar_closed, aes(x = AxisID, y = Score, group = Treatment)) +
  geom_polygon(aes(fill = Treatment), alpha = 0.08, linewidth = 0.4) +
  geom_line(aes(color = Treatment), linewidth = 1.1) +
  geom_point(aes(color = Treatment), size = 2) +
  coord_polar(start = 0) +
  scale_x_continuous(
    breaks = radar_axis_labels$AxisID,
    labels = radar_axis_labels$ParameterLabel,
    limits = c(1, length(parameters) + 1)
  ) +
  scale_y_continuous(limits = c(0, 100), breaks = c(20, 40, 60, 80, 100)) +
  labs(
    title = paste0("Radar Chart: selected treatments at ", max(das_values), " DAS"),
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 17, hjust = 0.5),
    axis.text = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    legend.position = "right"
  )

ggsave(radar_path, radar_plot, width = 8.5, height = 8.5, dpi = 300)



# -----------------------------
# 6. Export calculated ranking table
# -----------------------------

# -----------------------------
# 5. Graph 4: Radar chart for selected treatments using average of 30 and 60 DAS
# -----------------------------

# Radar chart labels use full display names.
radar_categories <- unname(parameter_labels[parameters])

radar_df <- norm_df %>%
  filter(Treatment %in% selected_radar) %>%
  group_by(Treatment) %>%
  summarise(
    across(all_of(score_cols), ~ mean(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  mutate(Treatment = factor(Treatment, levels = selected_radar)) %>%
  arrange(Treatment) %>%
  pivot_longer(
    cols = all_of(score_cols),
    names_to = "Parameter",
    values_to = "Score"
  ) %>%
  mutate(
    Parameter = str_remove(Parameter, "_score$"),
    Parameter = factor(Parameter, levels = parameters, labels = radar_categories),
    AxisID = as.numeric(Parameter)
  )

# Close each treatment polygon by repeating first point at the end.
radar_closed <- radar_df %>%
  group_by(Treatment) %>%
  arrange(AxisID, .by_group = TRUE) %>%
  group_modify(~ bind_rows(.x, slice(.x, 1) %>% mutate(AxisID = max(.x$AxisID) + 1))) %>%
  ungroup() %>%
  mutate(
    ParameterLabel = if_else(
      AxisID == length(parameters) + 1,
      radar_categories[1],
      as.character(Parameter)
    )
  )

radar_axis_labels <- tibble(
  AxisID = seq_along(radar_categories),
  ParameterLabel = radar_categories
)

radar_plot <- ggplot(radar_closed, aes(x = AxisID, y = Score, group = Treatment)) +
  geom_polygon(aes(fill = Treatment), alpha = 0.08, linewidth = 0.4) +
  geom_line(aes(color = Treatment), linewidth = 1.1) +
  geom_point(aes(color = Treatment), size = 2) +
  coord_polar(start = 0) +
  scale_x_continuous(
    breaks = radar_axis_labels$AxisID,
    labels = radar_axis_labels$ParameterLabel,
    limits = c(1, length(parameters) + 1)
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = c(20, 40, 60, 80, 100)
  ) +
  labs(
    title = "Radar Chart: selected treatments based on average performance across 30 and 60 DAS",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 17, hjust = 0.5),
    axis.text = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    legend.position = "right"
  )

ggsave(radar_path, radar_plot, width = 8.5, height = 8.5, dpi = 300)







# -----------------------------
# 6. Export calculated ranking table
# -----------------------------
write_csv(ranking, ranking_csv_path)







# -----------------------------
# 8. Show where files were saved
# -----------------------------

cat("\n==============================\n")
cat("FILES SAVED SUCCESSFULLY\n")
cat("==============================\n\n")

cat("Output folder:\n")
cat(OUT_DIR, "\n\n")

cat("Word report saved at:\n")
cat(normalizePath(report_path, winslash = "/", mustWork = FALSE), "\n\n")

cat("Heatmap saved at:\n")
cat(normalizePath(heatmap_path, winslash = "/", mustWork = FALSE), "\n\n")

cat("Ranking plot saved at:\n")
cat(normalizePath(ranking_path, winslash = "/", mustWork = FALSE), "\n\n")

cat("Dumbbell plot saved at:\n")
cat(normalizePath(dumbbell_path, winslash = "/", mustWork = FALSE), "\n\n")

cat("Radar chart saved at:\n")
cat(normalizePath(radar_path, winslash = "/", mustWork = FALSE), "\n\n")

cat("Ranking CSV saved at:\n")
cat(normalizePath(ranking_csv_path, winslash = "/", mustWork = FALSE), "\n\n")