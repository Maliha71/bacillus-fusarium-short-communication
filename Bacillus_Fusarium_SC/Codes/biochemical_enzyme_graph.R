# ============================================================
# Biochemical Data: Publication-style Faceted Lollipop Plot
# Enzymes: Catalase, Peroxidase, PPO
# With wider treatment spacing, smaller circles, and cleaner labels
# ============================================================

# Install once if needed:
# install.packages(c("tidyverse", "scales"))

library(tidyverse)
library(scales)

# -----------------------------
# 1. File path
# -----------------------------
OUT_DIR <- "D:/Foundation Training 33rd/Assignments-2/M 18 Short Communcaiton/1/Writiing/2"

INPUT_CSV <- file.path(OUT_DIR, "biochem.csv")

dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

# -----------------------------
# 2. Load data
# -----------------------------
# Latin1 is used because the file may contain the µ symbol
df <- read_csv(
  INPUT_CSV,
  locale = locale(encoding = "Latin1"),
  show_col_types = FALSE
)

print(head(df))
print(names(df))

# -----------------------------
# 3. Column names
# -----------------------------
catalase_col <- "Catalase (µmole H2O2/min/ml) at 270 nm"
catalase_letter_col <- "Catalase Letter"

peroxidase_col <- "Peroxidase (Unit/ml) at 470 nm"
peroxidase_letter_col <- "Peroxidase Letter"

ppo_col <- "PPO (Unit/ml) at 470 nm"
ppo_letter_col <- "PPO Letter"

required_cols <- c(
  "Treatment",
  catalase_col,
  catalase_letter_col,
  peroxidase_col,
  peroxidase_letter_col,
  ppo_col,
  ppo_letter_col
)

missing_cols <- setdiff(required_cols, names(df))

if (length(missing_cols) > 0) {
  stop(
    paste0(
      "These columns are missing from biochem.csv: ",
      paste(missing_cols, collapse = ", ")
    )
  )
}

# -----------------------------
# 4. Prepare long data correctly
# -----------------------------
plot_df <- bind_rows(
  df %>%
    transmute(
      Treatment = Treatment,
      Enzyme = "Catalase",
      Value = .data[[catalase_col]],
      Letter = .data[[catalase_letter_col]],
      Unit = "µmole H2O2/min/ml at 270 nm"
    ),
  
  df %>%
    transmute(
      Treatment = Treatment,
      Enzyme = "Peroxidase",
      Value = .data[[peroxidase_col]],
      Letter = .data[[peroxidase_letter_col]],
      Unit = "Unit/ml at 470 nm"
    ),
  
  df %>%
    transmute(
      Treatment = Treatment,
      Enzyme = "PPO",
      Value = .data[[ppo_col]],
      Letter = .data[[ppo_letter_col]],
      Unit = "Unit/ml at 470 nm"
    )
)

# Natural treatment order: T0, T1, T2...
treatment_key <- function(x) {
  as.numeric(str_remove(as.character(x), "^T"))
}

treatment_levels <- plot_df %>%
  distinct(Treatment) %>%
  mutate(key = treatment_key(Treatment)) %>%
  arrange(key) %>%
  pull(Treatment)

# -----------------------------
# 5. Add spacing and labels
# -----------------------------
plot_df <- plot_df %>%
  mutate(
    Treatment = factor(Treatment, levels = treatment_levels),
    Enzyme = factor(Enzyme, levels = c("Catalase", "Peroxidase", "PPO"))
  ) %>%
  group_by(Enzyme) %>%
  mutate(
    Label_Y = Value + max(Value, na.rm = TRUE) * 0.09
  ) %>%
  ungroup() %>%
  mutate(
    # Bigger number = wider spacing between treatments
    # Try 1.40, 1.60, 1.80, or 2.00
    x_pos = as.numeric(Treatment) * 1.60,
    
    # Reduce number text inside circle
    Value_Label = round(Value, 1)
  )

# -----------------------------
# 6. Create publication-style faceted lollipop plot
# -----------------------------
biochem_plot <- ggplot(
  plot_df,
  aes(x = x_pos, y = Value)
) +
  
  # Stem line
  geom_segment(
    aes(
      x = x_pos,
      xend = x_pos,
      y = 0,
      yend = Value,
      color = Enzyme
    ),
    linewidth = 1.1,
    alpha = 0.75
  ) +
  
  # Smaller circle
  geom_point(
    aes(fill = Enzyme),
    shape = 21,
    size = 15,          # circle size; try 5.8, 6.2, 6.5
    color = "white",
    stroke = 1.0,
    show.legend = FALSE
  ) +
  
  # Reduced value text inside circle
  geom_text(
    aes(label = Value_Label),
    color = "white",
    size = 4,          # number size inside circle
    fontface = "bold"
  ) +
  
  # ANOVA letters above points
  geom_text(
    aes(y = Label_Y, label = Letter),
    size = 7,
    fontface = "bold",
    color = "black"
  ) +
  
  facet_wrap(
    ~ Enzyme,
    scales = "free_y",
    nrow = 1
  ) +
  
  scale_color_manual(
    values = c(
      "Catalase" = "#1F4E79",
      "Peroxidase" = "#2A9D8F",
      "PPO" = "#6A994E"
    )
  ) +
  
  scale_fill_manual(
    values = c(
      "Catalase" = "#1F4E79",
      "Peroxidase" = "#2A9D8F",
      "PPO" = "#6A994E"
    )
  ) +
  
  # Important: x-axis labels after using manual spacing
  scale_x_continuous(
    breaks = unique(plot_df$x_pos),
    labels = levels(plot_df$Treatment),
    expand = expansion(mult = c(0.03, 0.03))
  ) +
  
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.24))
  ) +
  
  labs(
    title = "Effect of Treatments on Defense-Related Enzyme Activities",
    subtitle = "Lollipop plot showing enzyme activity with ANOVA lettering",
    x = "Treatment",
    y = "Enzyme activity"
  ) +
  
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 21,
      hjust = 0.5
    ),
    
    plot.subtitle = element_text(
      size = 13,
      hjust = 0.5,
      margin = margin(b = 15)
    ),
    
    strip.text = element_text(
      face = "bold",
      size = 16,
      color = "white"
    ),
    
    strip.background = element_rect(
      fill = "#1F4E79",
      color = NA
    ),
    
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      vjust = 1,
      size = 16,
      face = "bold"
    ),
    
    axis.text.y = element_text(
      size = 16,
      face = "bold"
    ),
    
    axis.title.x = element_text(
      face = "bold",
      size = 15,
      margin = margin(t = 12)
    ),
    
    axis.title.y = element_text(
      face = "bold",
      size = 15,
      margin = margin(r = 12)
    ),
    
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(
      color = "gray88",
      linewidth = 0.35
    ),
    
    panel.spacing = unit(1.5, "lines"),
    
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    
    plot.margin = margin(t = 15, r = 20, b = 15, l = 15)
  )

# -----------------------------
# 7. Save graph
# -----------------------------
biochem_path <- file.path(
  OUT_DIR,
  "Biochemical_Enzyme_Activities_Publication_Lollipop_Spaced.png"
)

ggsave(
  biochem_path,
  biochem_plot,
  width = 22,
  height = 8,
  dpi = 300
)

# -----------------------------
# 8. Show saved location
# -----------------------------
cat("\n==============================\n")
cat("GRAPH SAVED SUCCESSFULLY\n")
cat("==============================\n\n")

cat("Saved at:\n")
cat(normalizePath(biochem_path, winslash = "/", mustWork = FALSE), "\n")