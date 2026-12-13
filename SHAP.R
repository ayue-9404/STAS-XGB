# ============================================================
# STAS XGBoost
# SHAP MULTI-LINE / INVERTED-TRIANGLE PLOT
#
# 7 Features
#
# Y-axis  = 7 features
# X-axis  = SHAP value
# Each line = one patient
# Color    = predicted STAS risk
#
# ============================================================


# ============================================================
# 0. Load packages
# ============================================================

library(readr)
library(dplyr)
library(ggplot2)
library(xgboost)
library(fastshap)


# ============================================================
# 1. Read machine-learning dataset
# ============================================================

data <- read_csv(
  "机器学习.csv",
  show_col_types = FALSE
)


cat("\n============================================\n")
cat("DATA INFORMATION\n")
cat("============================================\n")

print(dim(data))
print(names(data))


# ============================================================
# 2. Define outcome and 7 predictors
# ============================================================

outcome_var <- "STAS"

xvars <- c(
  "GDF15",
  "CAR",
  "CEA",
  "Cyfra21_1",
  "Peak1",
  "Peak3",
  "Peak9"
)


# ============================================================
# 3. Check variables
# ============================================================

missing_vars <- setdiff(
  c(outcome_var, xvars),
  names(data)
)

if (length(missing_vars) > 0) {
  
  stop(
    paste(
      "Missing variables:",
      paste(
        missing_vars,
        collapse = ", "
      )
    )
  )
  
}


# ============================================================
# 4. Prepare data
# ============================================================

dat <- data %>%
  select(
    all_of(
      c(
        outcome_var,
        xvars
      )
    )
  ) %>%
  na.omit()


cat("\n============================================\n")
cat("FINAL DATA\n")
cat("============================================\n")

print(dim(dat))

cat("\nSTAS distribution:\n")

print(
  table(dat$STAS)
)


# ============================================================
# 5. Convert STAS to 0 / 1
# ============================================================

if (is.factor(dat$STAS)) {
  
  y <- ifelse(
    dat$STAS == "Yes",
    1,
    0
  )
  
} else {
  
  y <- ifelse(
    dat$STAS == 1,
    1,
    0
  )
  
}


# ============================================================
# 6. Predictor matrix
# ============================================================

X <- dat %>%
  select(
    all_of(xvars)
  ) %>%
  mutate(
    across(
      everything(),
      as.numeric
    )
  )


# ============================================================
# 7. XGBoost model
# ============================================================
#
# 注意：
# 如果你已经有最终XGB模型，可以把这一部分替换成：
#
# xgb_model <- XGB
#
# 这样SHAP就是最终模型的SHAP。
#
# ============================================================

set.seed(1234)


dtrain <- xgb.DMatrix(
  data = as.matrix(X),
  label = y
)


xgb_model <- xgb.train(
  
  params = list(
    
    objective = "binary:logistic",
    
    eval_metric = "auc",
    
    max_depth = 5,
    
    eta = 0.05,
    
    subsample = 0.8,
    
    colsample_bytree = 0.8
    
  ),
  
  data = dtrain,
  
  nrounds = 250,
  
  verbose = 0
  
)


cat("\n============================================\n")
cat("XGBOOST MODEL COMPLETED\n")
cat("============================================\n")


# ============================================================
# 8. Prediction function
# ============================================================

pred_fun <- function(
    object,
    newdata
) {
  
  predict(
    object,
    xgb.DMatrix(
      as.matrix(newdata)
    )
  )
  
}


# ============================================================
# 9. Calculate SHAP
# ============================================================

set.seed(1234)


shap_values <- fastshap::explain(
  
  object = xgb_model,
  
  X = X,
  
  pred_wrapper = pred_fun,
  
  nsim = 100,
  
  adjust = TRUE
  
)


shap_values <- as.data.frame(
  shap_values
)


names(shap_values) <- xvars


cat("\n============================================\n")
cat("SHAP DIMENSIONS\n")
cat("============================================\n")

print(
  dim(shap_values)
)


# ============================================================
# 10. Calculate mean absolute SHAP
# ============================================================

shap_importance <- data.frame(
  
  Feature = xvars,
  
  Mean_ABS_SHAP = sapply(
    shap_values,
    function(x) {
      mean(
        abs(x),
        na.rm = TRUE
      )
    }
  )
  
)


# ============================================================
# 11. Sort features by SHAP importance
# ============================================================

shap_importance <- shap_importance %>%
  
  arrange(
    desc(
      Mean_ABS_SHAP
    )
  )


cat("\n============================================\n")
cat("SHAP FEATURE IMPORTANCE\n")
cat("============================================\n")

print(
  shap_importance
)


# ============================================================
# 12. Feature labels
# ============================================================

feature_labels <- c(
  
  GDF15 = "GDF15",
  
  CAR = "CAR",
  
  CEA = "CEA",
  
  Cyfra21_1 = "CYFRA21-1",
  
  Peak1 = "Peak1",
  
  Peak3 = "Peak3",
  
  Peak9 = "Peak9"
  
)


# ============================================================
# 13. Feature order
# ============================================================

feature_order <- shap_importance$Feature


# ============================================================
# 14. Reorder SHAP matrix
# ============================================================

shap_ordered <- shap_values[
  
  ,
  
  feature_order,
  
  drop = FALSE
  
]


# ============================================================
# 15. Predicted STAS risk
# ============================================================

risk <- predict(
  xgb_model,
  dtrain
)


# ============================================================
# 16. Construct patient-line data
# ============================================================

plot_df <- data.frame(
  
  Patient = seq_len(
    nrow(shap_ordered)
  ),
  
  shap_ordered
  
)


# ============================================================
# 17. Long format
# ============================================================

shap_long <- plot_df %>%
  
  tidyr::pivot_longer(
    
    cols = all_of(
      feature_order
    ),
    
    names_to = "Feature",
    
    values_to = "SHAP"
    
  )


# ============================================================
# 18. Feature order on Y-axis
# ============================================================
#
# 最重要特征放最上面
#
# ============================================================

shap_long$Feature <- factor(
  
  shap_long$Feature,
  
  levels = rev(
    feature_order
  )
  
)


# ============================================================
# 19. Add patient risk
# ============================================================

risk_df <- data.frame(
  
  Patient = seq_len(
    nrow(X)
  ),
  
  Risk = risk
  
)


shap_long <- shap_long %>%
  
  left_join(
    risk_df,
    by = "Patient"
  )


# ============================================================
# 20. X-axis range
# ============================================================

shap_range <- range(
  shap_long$SHAP,
  na.rm = TRUE
)


# 给左右留一点空间
x_padding <- diff(
  shap_range
) * 0.06


x_min <- shap_range[1] - x_padding

x_max <- shap_range[2] + x_padding


# ============================================================
# 21. Main SHAP multi-line plot
# ============================================================

p_shap_triangle <- ggplot(
  
  shap_long,
  
  aes(
    
    x = SHAP,
    
    y = Feature,
    
    group = Patient,
    
    color = Risk
    
  )
  
) +
  
  # ----------------------------------------------------------
# Zero line
# ----------------------------------------------------------

geom_vline(
  
  xintercept = 0,
  
  linetype = "dashed",
  
  color = "black",
  
  linewidth = 0.7
  
) +
  
  # ----------------------------------------------------------
# Patient SHAP lines
# ----------------------------------------------------------

geom_line(
  
  alpha = 0.16,
  
  linewidth = 0.45,
  
  lineend = "round"
  
) +
  
  # ----------------------------------------------------------
# Patient points
# ----------------------------------------------------------

geom_point(
  
  alpha = 0.18,
  
  size = 0.55
  
) +
  
  # ----------------------------------------------------------
# Risk gradient
# ----------------------------------------------------------

scale_color_gradientn(
  
  colours = c(
    
    "#2166AC",
    
    "#67A9CF",
    
    "#F7F7F7",
    
    "#EF8A62",
    
    "#B2182B"
    
  ),
  
  values = c(
    
    0,
    
    0.25,
    
    0.50,
    
    0.75,
    
    1
    
  ),
  
  limits = c(
    0,
    1
  ),
  
  name = "Predicted\nSTAS risk"
  
) +
  
  # ----------------------------------------------------------
# Y-axis
# ----------------------------------------------------------

scale_y_discrete(
  
  labels = feature_labels[
    rev(feature_order)
  ],
  
  expand = expansion(
    add = c(
      0.25,
      0.25
    )
  )
  
) +
  
  # ----------------------------------------------------------
# X-axis
# ----------------------------------------------------------

scale_x_continuous(
  
  limits = c(
    x_min,
    x_max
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
  
  title =
    "SHAP Multi-line Plot",
  
  subtitle =
    "Patient-level SHAP profiles for the XGBoost model",
  
  x =
    "SHAP value",
  
  y =
    NULL
  
) +
  
  # ----------------------------------------------------------
# Theme
# ----------------------------------------------------------

theme_classic(
  
  base_size = 13
  
) +
  
  theme(
    
    # 方框
    
    panel.border =
      element_rect(
        
        color = "black",
        
        fill = NA,
        
        linewidth = 0.85
        
      ),
    
    axis.line =
      element_blank(),
    
    # 标题
    
    plot.title =
      element_text(
        
        hjust = 0.5,
        
        face = "bold",
        
        size = 17
        
      ),
    
    plot.subtitle =
      element_text(
        
        hjust = 0.5,
        
        size = 11,
        
        color = "gray30"
        
      ),
    
    # X轴
    
    axis.title.x =
      element_text(
        
        face = "bold",
        
        size = 13
        
      ),
    
    axis.text.x =
      element_text(
        
        color = "black",
        
        size = 10
        
      ),
    
    # Y轴
    
    axis.text.y =
      element_text(
        
        color = "black",
        
        face = "bold",
        
        size = 11
        
      ),
    
    # legend
    
    legend.position =
      "right",
    
    legend.background =
      element_rect(
        
        fill = "white",
        
        color = "black",
        
        linewidth = 0.4
        
      ),
    
    legend.title =
      element_text(
        
        face = "bold",
        
        size = 10
        
      ),
    
    legend.text =
      element_text(
        
        size = 9
        
      ),
    
    # margins
    
    plot.margin =
      margin(
        10,
        15,
        10,
        10
      )
    
  )


# ============================================================
# 22. Display
# ============================================================

print(
  p_shap_triangle
)


# ============================================================
# 23. Save TIFF
# ============================================================

ggsave(
  
  filename =
    "STAS_XGB_SHAP_MultiLine_InvertedTriangle_FINAL.tiff",
  
  plot =
    p_shap_triangle,
  
  width =
    8,
  
  height =
    7,
  
  units =
    "in",
  
  dpi =
    600,
  
  compression =
    "lzw"
  
)


# ============================================================
# 24. Save PDF
# ============================================================

ggsave(
  
  filename =
    "STAS_XGB_SHAP_MultiLine_InvertedTriangle_FINAL.pdf",
  
  plot =
    p_shap_triangle,
  
  width =
    8,
  
  height =
    7,
  
  units =
    "in"
  
)


# ============================================================
# 25. Save SHAP values
# ============================================================

write.csv(
  
  shap_values,
  
  "STAS_XGB_SHAP_values.csv",
  
  row.names =
    FALSE
  
)


# ============================================================
# 26. Save SHAP importance
# ============================================================

write.csv(
  
  shap_importance,
  
  "STAS_XGB_SHAP_importance.csv",
  
  row.names =
    FALSE
  
)


# ============================================================
# 27. Save patient-level SHAP data
# ============================================================

write.csv(
  
  shap_long,
  
  "STAS_XGB_SHAP_MultiLine_DATA.csv",
  
  row.names =
    FALSE
  
)


# ============================================================
# 28. Output summary
# ============================================================

cat("\n")
cat("============================================\n")
cat("SHAP MULTI-LINE FIGURE COMPLETED\n")
cat("============================================\n")

cat("\nFeature order:\n")

print(
  feature_order
)

cat("\nMean absolute SHAP:\n")

print(
  shap_importance
)

cat("\nOutput files:\n")

cat(
  "STAS_XGB_SHAP_MultiLine_InvertedTriangle_FINAL.tiff\n"
)

cat(
  "STAS_XGB_SHAP_MultiLine_InvertedTriangle_FINAL.pdf\n"
)

cat(
  "STAS_XGB_SHAP_values.csv\n"
)

cat(
  "STAS_XGB_SHAP_importance.csv\n"
)

cat(
  "STAS_XGB_SHAP_MultiLine_DATA.csv\n"
)

cat("\n============================================\n")