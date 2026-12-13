# =====================================================
# Adenocarcinoma subtype subgroup ROC
# Final serum-integrated model
# =====================================================


library(readxl)
library(dplyr)
library(pROC)
library(ggplot2)



# =====================================================
# 1. Read data
# =====================================================

data <- read_excel("亚型.xlsx")



# =====================================================
# 2. Rename probability
# =====================================================

data <- data %>%
  rename(
    prob = `The final serum-integrated model`
  )



# =====================================================
# 3. Adenocarcinoma subtype grouping
# =====================================================

data <- data %>%
  mutate(
    
    Subtype = case_when(
      
      腺癌亚型 == "附壁状" ~ "Lepidic",
      
      腺癌亚型 == "腺泡状" ~ "Acinar",
      
      腺癌亚型 == "复杂腺样" ~ "Complex",
      
      腺癌亚型 == "微乳头状" ~ "Micropapillary",
      
      腺癌亚型 == "实体状" ~ "Solid",
      
      TRUE ~ NA_character_
      
    )
    
  )



# =====================================================
# 4. Remove missing values
# =====================================================

data <- data %>%
  filter(
    !is.na(Subtype),
    !is.na(STAS),
    !is.na(prob)
  )



# =====================================================
# 5. Set subgroup order
# =====================================================

data$Subtype <- factor(
  
  data$Subtype,
  
  levels = c(
    "Lepidic",
    "Acinar",
    "Complex",
    "Micropapillary",
    "Solid"
  )
  
)



# =====================================================
# 6. Check sample size
# =====================================================

print(
  table(
    data$Subtype,
    data$STAS
  )
)



# =====================================================
# 7. Calculate subgroup ROC
# =====================================================

groups <- c(
  "Lepidic",
  "Acinar",
  "Complex",
  "Micropapillary",
  "Solid"
)


roc_df <- data.frame()



for(g in groups){
  
  
  temp <- data %>%
    filter(
      Subtype == g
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
      0.70,
      0.23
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
      size = 10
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
  
  "Subtype_subgroup_ROC.png",
  
  p,
  
  width = 8,
  height = 6,
  dpi = 600
)