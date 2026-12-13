# =====================================================
# Clinical stage subgroup ROC
# =====================================================

library(readxl)
library(dplyr)
library(pROC)
library(ggplot2)


# =====================================================
# 1. Read data
# =====================================================

data <- read_excel("临床分期.xlsx")


# =====================================================
# 2. Rename probability
# =====================================================

data <- data %>%
  rename(
    prob = `The final serum-integrated model`
  )


# =====================================================
# 3. Define clinical stage
# =====================================================

data <- data %>%
  mutate(
    Stage = case_when(
      临床分期 == 1 ~ "IA",
      临床分期 == 2 ~ "IB",
      临床分期 == 3 ~ "IC"
    )
  )


# =====================================================
# 4. ROC analysis
# =====================================================

groups <- c("IA", "IB", "IC")

roc_df <- data.frame()


for(g in groups){
  
  temp <- data %>%
    filter(Stage == g)
  
  
  roc_obj <- roc(
    response = temp$STAS,
    predictor = temp$prob,
    quiet = TRUE
  )
  
  
  # Smooth ROC curve
  smooth_roc <- smooth(roc_obj)
  
  
  # AUC
  auc_value <- auc(roc_obj)
  
  
  roc_df <- rbind(
    roc_df,
    data.frame(
      FPR = 1 - smooth_roc$specificities,
      TPR = smooth_roc$sensitivities,
      Group = paste0(
        g,
        " (AUC = ",
        sprintf("%.3f", auc_value),
        ")"
      )
    )
  )
  
}


# =====================================================
# 5. Plot ROC
# =====================================================

p <- ggplot(
  roc_df,
  aes(
    x = FPR,
    y = TPR,
    color = Group
  )
) +
  
  geom_line(
    linewidth = 1.2
  ) +
  
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    linewidth = 0.6
  ) +
  
  coord_equal() +
  
  scale_x_continuous(
    limits = c(0, 1),
    expand = c(0, 0)
  ) +
  
  scale_y_continuous(
    limits = c(0, 1),
    expand = c(0, 0)
  ) +
  
  labs(
    x = "1-Specificity",
    y = "Sensitivity",
    color = NULL
  ) +
  
  theme_classic(
    base_size = 15
  ) +
  
  theme(
    
    # Black border
    panel.border = element_rect(
      colour = "black",
      fill = NA,
      linewidth = 0.8
    ),
    
    # =================================================
    # Legend INSIDE plot: lower right
    # =================================================
    legend.position = c(0.72, 0.25),
    
    legend.background = element_rect(
      fill = "white",
      colour = "black",
      linewidth = 0.4
    ),
    
    legend.key = element_blank(),
    
    legend.text = element_text(
      size = 11
    ),
    
    axis.text = element_text(
      colour = "black"
    ),
    
    axis.title = element_text(
      colour = "black"
    )
  )


# =====================================================
# 6. Display
# =====================================================

p


# =====================================================
# 7. Save
# =====================================================

ggsave(
  "Clinical_stage_ROC.png",
  p,
  width = 7,
  height = 6,
  dpi = 600
)