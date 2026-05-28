# ============================================================
# Antagonism Test: Professional Lollipop Plot
# Similar aesthetic to the example image
# ============================================================

library(tidyverse)
library(scales)

# -----------------------------
# 1. File path
# -----------------------------
OUT_DIR <- "D:/Foundation Training 33rd/Assignments-2/M 18 Short Communcaiton/1/Writiing/2"

INPUT_CSV <- file.path(OUT_DIR, "Antagonism_test_one.csv")

dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

# -----------------------------
# 2. Load data
# -----------------------------
df <- read_csv(INPUT_CSV, show_col_types = FALSE)

print(head(df))
print(names(df))

# -----------------------------
# 3. Prepare data
# -----------------------------
plot_df <- df %>%
  mutate(
    `% Growth Inhibition` = if_else(
      is.na(`% Growth Inhibition`),
      0,
      `% Growth Inhibition`
    ),
    
    # This keeps the real value unchanged,
    # but moves 0% circle slightly above x-axis for better visibility.
    Plot_Y = if_else(`% Growth Inhibition` == 0, 4, `% Growth Inhibition`),
    
    Percent_Label = paste0(round(`% Growth Inhibition`, 1), "%"),
    Letter_Label = `5 DAI Letter`
  ) %>%
  arrange(desc(`% Growth Inhibition`)) %>%
  mutate(
    Treatment = factor(Treatment, levels = Treatment)
  )

# -----------------------------
# 4. Professional lollipop plot
# -----------------------------
antagonism_plot <- ggplot(
  plot_df,
  aes(x = Treatment, y = Plot_Y)
) +
  
  # Lollipop stem
  geom_segment(
    aes(
      x = Treatment,
      xend = Treatment,
      y = 0,
      yend = Plot_Y,
      color = `% Growth Inhibition`
    ),
    linewidth = 2.4,
    alpha = 0.95
  ) +
  
  # Bigger circle
  geom_point(
    aes(fill = `% Growth Inhibition`),
    shape = 21,
    size = 16,          # circle size
    color = "white",
    stroke = 1.3
  ) +
  
  # Percentage inside circle
  geom_text(
    aes(label = Percent_Label),
    color = "white",
    size = 4.2,
    fontface = "bold"
  ) +
  
  # ANOVA letter above circle
  geom_text(
    aes(
      y = Plot_Y + 7,
      label = Letter_Label
    ),
    color = "black",
    size = 4.8,
    fontface = "bold"
  ) +
  
  scale_color_gradientn(
    colours = c("#B8E0B4", "#59C3C3", "#2F7FB8", "#173F7A"),
    limits = c(0, 100),
    name = "Growth\nInhibition (%)"
  ) +
  
  scale_fill_gradientn(
    colours = c("#B8E0B4", "#59C3C3", "#2F7FB8", "#173F7A"),
    limits = c(0, 100),
    name = "Growth\nInhibition (%)"
  ) +
  
  # Clean y-axis, no negative space
  scale_y_continuous(
    limits = c(0, 105),
    breaks = seq(0, 100, 20),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0.01, 0.05))
  ) +
  
  labs(
    title = "Antagonistic Effect of Treatments on Pathogen Growth Inhibition",
    subtitle = "Percentage growth inhibition with 5 DAI ANOVA lettering",
    x = "Treatment",
    y = "Growth inhibition (%)"
  ) +
  
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 20,
      hjust = 0.5
    ),
    plot.subtitle = element_text(
      size = 13,
      hjust = 0.5,
      margin = margin(b = 15)
    ),
    
    axis.text.x = element_text(
      angle = 90,
      vjust = 0.5,
      hjust = 1,
      size = 11,
      face = "bold"
    ),
    
    axis.text.y = element_text(
      size = 12,
      face = "bold"
    ),
    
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
    
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    
    axis.line.x = element_line(color = "gray35", linewidth = 0.7),
    axis.line.y = element_line(color = "gray35", linewidth = 0.7),
    
    legend.position = "right",
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 11),
    
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    
    plot.margin = margin(t = 15, r = 20, b = 10, l = 15)
  )
# -----------------------------
# 5. Save graph
# -----------------------------
antagonism_path <- file.path(
  OUT_DIR,
  "Antagonism_Growth_Inhibition_Professional_Lollipop.png"
)

ggsave(
  antagonism_path,
  antagonism_plot,
  width = 14,
  height = 8,
  dpi = 300
)

# -----------------------------
# 6. Show saved location
# -----------------------------
cat("\n==============================\n")
cat("GRAPH SAVED SUCCESSFULLY\n")
cat("==============================\n\n")

cat("Saved at:\n")
cat(normalizePath(antagonism_path, winslash = "/", mustWork = FALSE), "\n")