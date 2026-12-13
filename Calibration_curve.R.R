# ============================================================
# STAS 8 Models
# FINAL CALIBRATION CURVES
# Training + Validation
# ============================================================

library(ggplot2)
library(dplyr)


# ============================================================
# 1. Model order
# ============================================================

model_order <- c(
  "GLM",
  "DT",
  "RF",
  "SVM",
  "XGB",
  "NN",
  "KNN",
  "ADA"
)


# ============================================================
# 2. Model colors
# ============================================================

model_colors <- c(
  GLM = "#E41A1C",
  DT  = "#377EB8",
  RF  = "#4DAF4A",
  SVM = "#984EA3",
  XGB = "#E66101",
  NN  = "#1F78B4",
  KNN = "#A65628",
  ADA = "#E7298A"
)


# ============================================================
# 3. Calibration data function
# ============================================================

make_calibration_data <- function(
    outcome,
    probability,
    model_name,
    bins = 10
) {
  
  # ----------------------------------------
  # Outcome: No = 0, Yes = 1
  # ----------------------------------------
  
  y <- ifelse(
    outcome == "Yes",
    1,
    0
  )
  
  # ----------------------------------------
  # Remove NA
  # ----------------------------------------
  
  keep <- complete.cases(
    y,
    probability
  )
  
  y <- y[keep]
  probability <- probability[keep]
  
  # ----------------------------------------
  # Probability restricted to 0–1
  # ----------------------------------------
  
  probability <- pmin(
    pmax(probability, 0),
    1
  )
  
  df <- data.frame(
    Outcome = y,
    Predicted = probability
  )
  
  # ----------------------------------------
  # Number of unique probabilities
  # ----------------------------------------
  
  n_unique <- length(
    unique(probability)
  )
  
  
  # ==========================================================
  # Case 1: only one unique probability
  # ==========================================================
  
  if (n_unique == 1) {
    
    result <- data.frame(
      Predicted = mean(probability),
      Observed = mean(y),
      N = length(y),
      Model = model_name
    )
    
    return(result)
  }
  
  
  # ==========================================================
  # Case 2: few unique probabilities
  # ==========================================================
  
  if (n_unique <= bins) {
    
    result <- df %>%
      group_by(Predicted) %>%
      summarise(
        Observed = mean(Outcome),
        N = n(),
        .groups = "drop"
      )
    
    result$Model <- model_name
    
    return(result)
  }
  
  
  # ==========================================================
  # Case 3: enough unique probabilities
  # ==========================================================
  
  breaks <- seq(
    0,
    1,
    length.out = bins + 1
  )
  
  df$Bin <- cut(
    df$Predicted,
    breaks = breaks,
    include.lowest = TRUE,
    labels = FALSE
  )
  
  result <- df %>%
    group_by(Bin) %>%
    summarise(
      Predicted = mean(
        Predicted,
        na.rm = TRUE
      ),
      Observed = mean(
        Outcome,
        na.rm = TRUE
      ),
      N = n(),
      .groups = "drop"
    ) %>%
    filter(
      !is.na(Predicted),
      !is.na(Observed)
    )
  
  result$Model <- model_name
  
  return(result)
}


# ============================================================
# 4. Training calibration
# ============================================================

train_calibration_list <- list()

for (m in model_order) {
  
  train_calibration_list[[m]] <-
    make_calibration_data(
      outcome =
        train$STAS,
      
      probability =
        train_prob[[m]],
      
      model_name =
        m,
      
      bins =
        10
    )
}


train_calibration_df <- bind_rows(
  train_calibration_list
)


train_calibration_df$Model <- factor(
  train_calibration_df$Model,
  levels = model_order
)


# ============================================================
# 5. Validation calibration
# ============================================================

validation_calibration_list <- list()

for (m in model_order) {
  
  validation_calibration_list[[m]] <-
    make_calibration_data(
      outcome =
        test$STAS,
      
      probability =
        validation_prob[[m]],
      
      model_name =
        m,
      
      bins =
        10
    )
}


validation_calibration_df <- bind_rows(
  validation_calibration_list
)


validation_calibration_df$Model <- factor(
  validation_calibration_df$Model,
  levels = model_order
)


# ============================================================
# 6. Check calibration data
# ============================================================

cat("\n============================================\n")
cat("Training calibration points\n")
cat("============================================\n")

print(
  train_calibration_df %>%
    group_by(Model) %>%
    summarise(
      N_points = n(),
      .groups = "drop"
    )
)


cat("\n============================================\n")
cat("Validation calibration points\n")
cat("============================================\n")

print(
  validation_calibration_df %>%
    group_by(Model) %>%
    summarise(
      N_points = n(),
      .groups = "drop"
    )
)


# ============================================================
# 7. Training calibration plot
# ============================================================

p_cal_train <- ggplot(
  train_calibration_df,
  aes(
    x = Predicted,
    y = Observed,
    color = Model,
    group = Model
  )
) +
  
  # ----------------------------------------------------------
# Ideal calibration
# ----------------------------------------------------------

geom_abline(
  slope = 1,
  intercept = 0,
  color = "black",
  linetype = "dashed",
  linewidth = 0.90
) +
  
  # ----------------------------------------------------------
# Other 7 models
# ----------------------------------------------------------

geom_line(
  data =
    train_calibration_df %>%
    filter(
      as.character(Model) != "XGB"
    ),
  linewidth = 1.05
) +
  
  # ----------------------------------------------------------
# XGB
# ----------------------------------------------------------

geom_line(
  data =
    train_calibration_df %>%
    filter(
      as.character(Model) == "XGB"
    ),
  linewidth = 2.20
) +
  
  # ----------------------------------------------------------
# Other model points
# ----------------------------------------------------------

geom_point(
  data =
    train_calibration_df %>%
    filter(
      as.character(Model) != "XGB"
    ),
  size = 2.5
) +
  
  # ----------------------------------------------------------
# XGB points
# ----------------------------------------------------------

geom_point(
  data =
    train_calibration_df %>%
    filter(
      as.character(Model) == "XGB"
    ),
  size = 3.3
) +
  
  # ----------------------------------------------------------
# Colors
# ----------------------------------------------------------

scale_color_manual(
  values = model_colors,
  breaks = model_order,
  drop = FALSE
) +
  
  # ----------------------------------------------------------
# X axis
# ----------------------------------------------------------

scale_x_continuous(
  limits = c(
    0,
    1
  ),
  breaks = seq(
    0,
    1,
    by = 0.2
  ),
  expand = c(
    0,
    0
  )
) +
  
  # ----------------------------------------------------------
# Y axis
# ----------------------------------------------------------

scale_y_continuous(
  limits = c(
    0,
    1
  ),
  breaks = seq(
    0,
    1,
    by = 0.2
  ),
  expand = c(
    0,
    0
  )
) +
  
  # ----------------------------------------------------------
# Labels
# ----------------------------------------------------------

labs(
  title = "Training cohort",
  x = "Predicted probability",
  y = "Observed probability",
  color = NULL
) +
  
  # ----------------------------------------------------------
# Theme
# ----------------------------------------------------------

theme_classic(
  base_size = 13
) +
  
  theme(
    
    panel.border =
      element_rect(
        color = "black",
        fill = NA,
        linewidth = 0.85
      ),
    
    axis.line =
      element_blank(),
    
    plot.title =
      element_text(
        hjust = 0.5,
        face = "bold",
        size = 15
      ),
    
    axis.title =
      element_text(
        face = "bold",
        size = 13
      ),
    
    axis.text =
      element_text(
        color = "black",
        size = 10
      ),
    
    legend.position =
      "right",
    
    legend.background =
      element_rect(
        fill = "white",
        color = "black",
        linewidth = 0.4
      ),
    
    legend.key =
      element_blank(),
    
    legend.text =
      element_text(
        size = 8.5
      ),
    
    plot.margin =
      margin(
        10,
        10,
        10,
        10
      )
  )


# ============================================================
# 8. Validation calibration plot
# ============================================================

p_cal_validation <- ggplot(
  validation_calibration_df,
  aes(
    x = Predicted,
    y = Observed,
    color = Model,
    group = Model
  )
) +
  
  # ----------------------------------------------------------
# Ideal calibration
# ----------------------------------------------------------

geom_abline(
  slope = 1,
  intercept = 0,
  color = "black",
  linetype = "dashed",
  linewidth = 0.90
) +
  
  # ----------------------------------------------------------
# Other 7 models
# ----------------------------------------------------------

geom_line(
  data =
    validation_calibration_df %>%
    filter(
      as.character(Model) != "XGB"
    ),
  linewidth = 1.05
) +
  
  # ----------------------------------------------------------
# XGB
# ----------------------------------------------------------

geom_line(
  data =
    validation_calibration_df %>%
    filter(
      as.character(Model) == "XGB"
    ),
  linewidth = 2.20
) +
  
  # ----------------------------------------------------------
# Other points
# ----------------------------------------------------------

geom_point(
  data =
    validation_calibration_df %>%
    filter(
      as.character(Model) != "XGB"
    ),
  size = 2.5
) +
  
  # ----------------------------------------------------------
# XGB points
# ----------------------------------------------------------

geom_point(
  data =
    validation_calibration_df %>%
    filter(
      as.character(Model) == "XGB"
    ),
  size = 3.3
) +
  
  # ----------------------------------------------------------
# Colors
# ----------------------------------------------------------

scale_color_manual(
  values = model_colors,
  breaks = model_order,
  drop = FALSE
) +
  
  # ----------------------------------------------------------
# X axis
# ----------------------------------------------------------

scale_x_continuous(
  limits = c(
    0,
    1
  ),
  breaks = seq(
    0,
    1,
    by = 0.2
  ),
  expand = c(
    0,
    0
  )
) +
  
  # ----------------------------------------------------------
# Y axis
# ----------------------------------------------------------

scale_y_continuous(
  limits = c(
    0,
    1
  ),
  breaks = seq(
    0,
    1,
    by = 0.2
  ),
  expand = c(
    0,
    0
  )
) +
  
  # ----------------------------------------------------------
# Labels
# ----------------------------------------------------------

labs(
  title = "Validation cohort",
  x = "Predicted probability",
  y = "Observed probability",
  color = NULL
) +
  
  # ----------------------------------------------------------
# Theme
# ----------------------------------------------------------

theme_classic(
  base_size = 13
) +
  
  theme(
    
    panel.border =
      element_rect(
        color = "black",
        fill = NA,
        linewidth = 0.85
      ),
    
    axis.line =
      element_blank(),
    
    plot.title =
      element_text(
        hjust = 0.5,
        face = "bold",
        size = 15
      ),
    
    axis.title =
      element_text(
        face = "bold",
        size = 13
      ),
    
    axis.text =
      element_text(
        color = "black",
        size = 10
      ),
    
    legend.position =
      "right",
    
    legend.background =
      element_rect(
        fill = "white",
        color = "black",
        linewidth = 0.4
      ),
    
    legend.key =
      element_blank(),
    
    legend.text =
      element_text(
        size = 8.5
      ),
    
    plot.margin =
      margin(
        10,
        10,
        10,
        10
      )
  )


# ============================================================
# 9. Display
# ============================================================

print(p_cal_train)

print(p_cal_validation)


# ============================================================
# 10. Save Training TIFF
# ============================================================

ggsave(
  "STAS_8models_Calibration_Training_FINAL.tiff",
  p_cal_train,
  width = 8,
  height = 7,
  units = "in",
  dpi = 600,
  compression = "lzw"
)


# ============================================================
# 11. Save Validation TIFF
# ============================================================

ggsave(
  "STAS_8models_Calibration_Validation_FINAL.tiff",
  p_cal_validation,
  width = 8,
  height = 7,
  units = "in",
  dpi = 600,
  compression = "lzw"
)


# ============================================================
# 12. Save PDF
# ============================================================

ggsave(
  "STAS_8models_Calibration_Training_FINAL.pdf",
  p_cal_train,
  width = 8,
  height = 7,
  units = "in"
)

ggsave(
  "STAS_8models_Calibration_Validation_FINAL.pdf",
  p_cal_validation,
  width = 8,
  height = 7,
  units = "in"
)


# ============================================================
# 13. Save calibration data
# ============================================================

write.csv(
  train_calibration_df,
  "STAS_8models_Calibration_Training_DATA.csv",
  row.names = FALSE
)

write.csv(
  validation_calibration_df,
  "STAS_8models_Calibration_Validation_DATA.csv",
  row.names = FALSE
)


# ============================================================
# 14. Completion
# ============================================================

cat("\n")
cat("============================================\n")
cat("CALIBRATION CURVES COMPLETED\n")
cat("============================================\n")

cat("\nTraining:\n")
cat("STAS_8models_Calibration_Training_FINAL.tiff\n")

cat("\nValidation:\n")
cat("STAS_8models_Calibration_Validation_FINAL.tiff\n")

cat("\nCalibration data:\n")
cat("STAS_8models_Calibration_Training_DATA.csv\n")
cat("STAS_8models_Calibration_Validation_DATA.csv\n")

cat("\n============================================\n")