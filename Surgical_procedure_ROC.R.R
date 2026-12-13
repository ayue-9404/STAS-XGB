# =====================================================
# Surgical approach subgroup ROC
# Final serum-integrated model
# =====================================================


library(readxl)
library(dplyr)
library(pROC)
library(ggplot2)



# =====================================================
# 1. Read data
# =====================================================

data <- read_excel("手术方式.xlsx")



# =====================================================
# 2. Rename probability
# =====================================================

data <- data %>%
  rename(
    prob = `The final serum-integrated model`
  )



# =====================================================
# 3. Surgical approach grouping
# =====================================================

data <- data %>%
  mutate(
    
    Surgery = case_when(
      
      手术方式 == "肺叶切除" ~ "Lobectomy",
      
      手术方式 == "肺段切除" ~ "Segmentectomy",
      
      TRUE ~ NA_character_
      
    )
    
  )



# =====================================================
# 4. Remove missing values
# =====================================================

data <- data %>%
  filter(
    !is.na(Surgery),
    !is.na(STAS),
    !is.na(prob)
  )



# =====================================================
# 5. Set subgroup order
# =====================================================

data$Surgery <- factor(
  
  data$Surgery,
  
  levels = c(
    "Lobectomy",
    "Segmentectomy"
  )
  
)



# =====================================================
# 6. Check sample size
# =====================================================

print(
  table(
    data$Surgery,
    data$STAS
  )
)



# =====================================================
# 7. Calculate subgroup ROC
# =====================================================

groups <- c(
  "Lobectomy",
  "Segmentectomy"
)


roc_df <- data.frame()



for(g in groups){
  
  
  temp <- data %>%
    filter(
      Surgery == g
    )
  
  
  # ROC
  
  roc_obj <- roc(
    response = temp$STAS,
    predictor = temp$prob,
    ci = FALSE,
    quiet = TRUE
  )
  
  
  # Smooth ROC curve
  
  smooth_roc <- smooth(
    roc_obj
  )
  
  
  # AUC
  
  auc_value <- auc(
    roc_obj
  )
  
  
  # Store ROC coordinates
  
  roc_df <- rbind(
    
    roc_df,
    
    data.frame(
      
      FPR = 1 - smooth_roc$specificities,
      
      TPR = smooth_roc$sensitivities,
      
      Group = paste0(
        g,
        " (AUC = ",
        sprintf(
          "%.3f",
          auc_value
        ),
        ")"
      )
      
    )
    
  )
  
}



# =====================================================
# 8. ROC plot
# =====================================================

p <- ggplot(
  
  roc_df,
  
  aes(
    x = FPR,
    y = TPR,
    color = Group
  )
  
) +
  
  
  # Smooth ROC curves
  
  geom_line(
    linewidth = 1.2
  ) +
  
  
  # Diagonal reference line
  
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    linewidth = 0.6
  ) +
  
  
  # Square ROC plot
  
  coord_equal() +
  
  
  # X-axis
  
  scale_x_continuous(
    limits = c(0, 1),
    expand = c(0, 0)
  ) +
  
  
  # Y-axis
  
  scale_y_continuous(
    limits = c(0, 1),
    expand = c(0, 0)
  ) +
  
  
  # Labels
  
  labs(
    x = "1-Specificity",
    y = "Sensitivity",
    color = NULL
  ) +
  
  
  # Theme
  
  theme_classic(
    base_size = 15
  ) +
  
  
  theme(
    
    # =================================================
    # Black panel border
    # =================================================
    
    panel.border = element_rect(
      colour = "black",
      fill = NA,
      linewidth = 0.8
    ),
    
    
    # No grid
    
    panel.grid = element_blank(),
    
    
    # =================================================
    # Legend inside plot - lower right
    # =================================================
    
    legend.position = c(
      0.72,
      0.22
    ),
    
    
    # Legend background
    
    legend.background = element_rect(
      fill = "white",
      colour = "black",
      linewidth = 0.4
    ),
    
    
    # Remove legend key background
    
    legend.key = element_blank(),
    
    
    # Legend text
    
    legend.text = element_text(
      size = 11
    ),
    
    
    # Axis text
    
    axis.text = element_text(
      colour = "black",
      size = 12
    ),
    
    
    # Axis title
    
    axis.title = element_text(
      colour = "black",
      size = 14
    ),
    
    
    # Figure margin
    
    plot.margin = margin(
      10,
      10,
      10,
      10
    )
    
  )



# =====================================================
# 9. Display
# =====================================================

p



# =====================================================
# 10. Save
# =====================================================

ggsave(
  
  "Surgical_approach_subgroup_ROC.png",
  
  p,
  
  width = 7,
  height = 6,
  dpi = 600
)