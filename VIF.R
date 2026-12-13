# =========================================
# 1. 加载包
# =========================================

library(readr)
library(dplyr)
library(car)
library(ggplot2)



# =========================================
# 2. 读取数据
# =========================================

dat <- read_csv("训练验证.csv")



# =========================================
# 3. 提取7个候选变量
# =========================================

vif_data <- dat %>%
  select(
    GDF15,
    CAR,
    CEA,
    Peak1,
    Peak3,
    Peak9,
    Cyfra21_1
  )



# =========================================
# 4. 循环计算每个变量VIF
# =========================================

vif_calculate <- function(data){
  
  result <- data.frame(
    Variable = character(),
    VIF = numeric()
  )
  
  
  for(i in colnames(data)){
    
    others <- setdiff(
      colnames(data),
      i
    )
    
    
    formula <- as.formula(
      paste(
        i,
        "~",
        paste(
          others,
          collapse = "+"
        )
      )
    )
    
    
    model <- lm(
      formula,
      data = data
    )
    
    
    vif_value <- 1 / (1 - summary(model)$r.squared)
    
    
    result <- rbind(
      result,
      data.frame(
        Variable = i,
        VIF = vif_value
      )
    )
  }
  
  return(result)
}



# =========================================
# 5. 计算VIF
# =========================================

vif_table <- vif_calculate(vif_data)


# 排序

vif_table <- vif_table %>%
  arrange(VIF)


print(vif_table)



# 保存

write.csv(
  vif_table,
  "VIF_results.csv",
  row.names = FALSE
)



# =========================================
# 6. 绘制VIF图
# =========================================

p <- ggplot(
  vif_table,
  aes(
    x = reorder(Variable, VIF),
    y = VIF
  )
) +
  
  geom_col(
    fill = "#2C7FB8",
    width = 0.65
  ) +
  
  
  geom_text(
    aes(label = round(VIF,2)),
    hjust = -0.2,
    size = 4
  ) +
  
  
  geom_hline(
    yintercept = 5,
    linetype = "dashed",
    linewidth = 0.8
  ) +
  
  
  coord_flip() +
  
  
  theme_classic() +
  
  
  labs(
    x = NULL,
    y = "Variance Inflation Factor (VIF)"
  ) +
  
  
  theme(
    axis.text = element_text(
      size = 12,
      color = "black"
    ),
    
    axis.title = element_text(
      size = 14,
      face = "bold"
    )
  )


print(p)



# =========================================
# 7. 保存图片
# =========================================

ggsave(
  "VIF_plot.pdf",
  p,
  width = 7,
  height = 5
)


ggsave(
  "VIF_plot.png",
  p,
  width = 7,
  height = 5,
  dpi = 600
)