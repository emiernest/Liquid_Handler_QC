library(data.table)
library(ggplot2)

# Heat map function for 96 or 384-well plates
heat_map_plate <- function(data, fill_var, title = "Heat map",
                           scale_limits = NULL, plate_type = "96") {

  if (plate_type == "96") {
    n_cols <- 12
    n_rows <- 8
    row_labels <- LETTERS[1:8]
  } else if (plate_type == "384") {
    n_cols <- 24
    n_rows <- 16
    row_labels <- LETTERS[1:16]
  } else {
    stop("plate_type must be '96' or '384'")
  }

  # Template with all wells as background
  template <- data.table(
    Well_Col = factor(rep(1:n_cols, each = n_rows)),
    Well_Row = factor(rep(row_labels, n_cols), levels = rev(row_labels))
  )

  # Prepare data columns as factors
  plot_data <- copy(data)
  plot_data[, Well_Col := factor(Well_Col)]
  plot_data[, Well_Row := factor(Well_Row, levels = rev(row_labels))]

  ggplot(plot_data, aes(x = Well_Col, y = Well_Row)) +
    geom_tile(data = template, aes(x = Well_Col, y = Well_Row),
              width = 0.95, height = 0.95, color = "grey", fill = "white") +
    geom_tile(aes(fill = .data[[fill_var]]),
              width = 0.95, height = 0.95, color = "white") +
    scale_fill_gradientn(colours = rainbow(3), na.value = "grey90",
                         limits = scale_limits) +
    labs(title = title, fill = fill_var) +
    theme_bw()
}


# Load analysis results
dt <- fread("output/tables/Analysis_results.csv")

# Create output folder for plots
dir.create("output/plots", showWarnings = FALSE)


# --- Plot 1: Inaccuracy and Precision over time  ---
plate_metrics <- unique(
  dt[Type == "Sample" & Outlier == FALSE,
     .(Date, Barcode, Mean_Inaccuracy_pct, Sample_CV_pct)]
)
plot_long <- melt(plate_metrics,
                  id.vars = c("Date", "Barcode"),
                  measure.vars = c("Mean_Inaccuracy_pct", "Sample_CV_pct"),
                  variable.name = "Metric", value.name = "Value")
plot_long[, Metric := fifelse(Metric == "Mean_Inaccuracy_pct",
                              "Inaccuracy (%)", "Precision CV (%)")]

p1 <- ggplot(plot_long, aes(x = Date, y = Value, color = Metric)) +
  geom_line() +
  geom_point() +
  geom_hline(yintercept = c(-10, 10), linetype = "dashed", color = "red") +
  geom_hline(yintercept = 5, linetype = "dashed", color = "blue") +
  labs(title = "Inaccuracy and Precision Over Time (No Outliers)",
       x = "Date", y = "%", color = NULL) +
  theme_minimal() +
  theme(legend.position = "bottom")
# Save plot
ggsave("output/plots/01_Inaccuracy_and_Precision_Over_Time.png",
       plot = p1, width = 8, height = 6)

# --- Plot 2: Mean Inaccuracy per plate over time ---
p2 <- ggplot(dt[Type == "Sample" & Outlier == FALSE],
             aes(x = Date, y = Mean_Inaccuracy_pct)) +
  geom_line() +
  geom_point() +
  ylim(-50, 50) +
  geom_hline(yintercept = 10, linetype = "dashed", color = "red") +
  geom_hline(yintercept = -10, linetype = "dashed", color = "red") +
  labs(title = "Mean Inaccuracy (%) of Samples Over Time (No Outliers)",
       x = "Date", y = "Mean Inaccuracy (%)") +
  theme_minimal()
# Save plot
ggsave("output/plots/02_Mean_Inaccuracy_Over_Time.png",
       plot = p2, width = 6, height = 4)

# --- Plot 3: Precision (CV%) per plate over time ---
p3 <- ggplot(dt[Type == "Sample" & Outlier == FALSE],
             aes(x = Date, y = Sample_CV_pct)) +
  geom_line() +
  geom_point() +
  ylim(0, 10) +
  geom_hline(yintercept = 5, linetype = "dashed", color = "red") +
  labs(title = "Precision (%) of Samples Over Time (No Outliers)",
       x = "Date", y = "Precision (%)") +
  theme_minimal()
# Save plot
ggsave("output/plots/03_Precision_Over_Time.png",
       plot = p3, width = 6, height = 4)

# --- Plot 4: Individual sample Inaccuracy over time ---
p4 <- ggplot(dt[Type == "Sample" & Outlier == FALSE],
             aes(x = Date, y = Inaccuracy_pct)) +
  geom_line() +
  geom_point() +
  ylim(-50, 50) +
  geom_hline(yintercept = 10, linetype = "dashed", color = "red") +
  geom_hline(yintercept = -10, linetype = "dashed", color = "red") +
  labs(title = "Inaccuracy (%) of Samples Over Time (No Outliers)",
       x = "Date", y = "Inaccuracy (%)") +
  theme_minimal()
# Save plot
ggsave("output/plots/04_Inaccuracy_Samples_Over_Time.png",
       plot = p4, width = 6, height = 4)

# --- Plot 5: Inaccuracy vs Precision scatter ---
p5 <- ggplot(dt[Type == "Sample" & Outlier == FALSE],
             aes(x = Mean_Inaccuracy_pct, y = Sample_CV_pct)) +
  geom_point() +
  xlim(-50, 50) +
  ylim(0, 10) +
  geom_hline(yintercept = 5, linetype = "dashed", color = "red") +
  geom_vline(xintercept = c(-10, 10), linetype = "dashed", color = "red") +
  labs(title = "Inaccuracy vs Precision for Samples (No Outliers)",
       x = "Inaccuracy (%)", y = "Precision (%)") +
  theme_minimal()
# Save plot
ggsave("output/plots/05_Inaccuracy_vs_Precision.png",
       plot = p5, width = 8, height = 6)

# --- Plot 6: Heat maps per plate ---
# Global scale limits for consistent color range across plates
rfu_limits <- c(
  min(dt$RFU_corrected, na.rm = TRUE),
  max(dt$RFU_corrected, na.rm = TRUE)
)

plates <- unique(dt$Barcode)
for (plate in plates) {
  plate_data <- dt[Barcode == plate]

  # RFU corrected heat map
  p1 <- heat_map_plate(plate_data, "RFU_corrected",
                       title = paste("RFU Corrected -", plate),
                       scale_limits = rfu_limits, plate_type = unique(plate_data$Plate_Type))
  ggsave(paste0("output/plots/Heatmap_RFU_", plate, ".png"), plot = p1,
         width = 8, height = 5)
}
