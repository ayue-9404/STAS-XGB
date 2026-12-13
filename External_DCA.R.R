# ============================================================
# STAS 8-model DCA
# External Validation Cohort
#
# Input:
# external_prob
#
# STAS + 8 model probabilities
#
# ============================================================


# ============================================================
# 1. 加载R包
# ============================================================

library(ggplot2)
library(dplyr)



# ============================================================
# 2. 模型顺序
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
# 3. 模型颜色
# ============================================================

dca_colors <- c(
  GLM = "#E64B35",
  DT  = "#4DBBD5",
  RF  = "#00A087",
  SVM = "#3C5488",
  XGB = "#7E57C2",
  NN  = "#F39B7F",
  KNN = "#8491B4",
  ADA = "#91D1C2"
)



# ============================================================
# 4. 检查数据
# ============================================================

if(!exists("external_prob")){
  
  stop(
    "没有找到 external_prob"
  )
}



cat(
  "External probability structure:\n"
)

str(external_prob)



# ============================================================
# 5. 分离结局和预测概率
# ============================================================


external_data <-
  external_prob[, "STAS", drop=FALSE]



external_prob_model <-
  external_prob %>%
  select(
    all_of(model_order)
  )



# ============================================================
# 6. STAS转换0/1
# ============================================================


y_external <-
  ifelse(
    external_data$STAS=="Yes",
    1,
    0
  )



cat("\nExternal STAS distribution:\n")

print(
  table(
    y_external
  )
)



if(
  !all(
    c(0,1)%in%unique(y_external)
  )
){
  
  stop(
    "External STAS必须同时包含0和1"
  )
}



# ============================================================
# 7. DCA计算函数
# ============================================================


calculate_dca <- function(
    y,
    prob,
    model_name,
    thresholds
){
  
  
  keep <-
    complete.cases(
      y,
      prob
    )
  
  
  y <-
    y[keep]
  
  
  prob <-
    prob[keep]
  
  
  N <-
    length(y)
  
  
  prevalence <-
    mean(
      y==1
    )
  
  
  result <- data.frame()
  
  
  for(
    pt in thresholds
  ){
    
    
    predicted_positive <-
      prob >= pt
    
    
    TP <-
      sum(
        predicted_positive &
          y==1
      )
    
    
    FP <-
      sum(
        predicted_positive &
          y==0
      )
    
    
    net_benefit <-
      
      TP/N -
      
      FP/N *
      
      (
        pt/(1-pt)
      )
    
    
    treat_all <-
      
      prevalence -
      
      (1-prevalence)*
      
      (
        pt/(1-pt)
      )
    
    
    result <-
      rbind(
        result,
        data.frame(
          Model =
            model_name,
          Threshold =
            pt,
          NetBenefit =
            net_benefit,
          TreatAll =
            treat_all,
          TreatNone =
            0
        )
      )
    
  }
  
  
  return(result)
  
}




# ============================================================
# 8. 阈值范围
# ============================================================


thresholds <-
  seq(
    0.01,
    0.99,
    by=0.01
  )




# ============================================================
# 9. 计算8模型DCA
# ============================================================


external_dca_list <- list()



for(
  m in model_order
){
  
  cat(
    "Calculating:",
    m,
    "\n"
  )
  
  
  external_dca_list[[m]] <-
    
    calculate_dca(
      
      y =
        y_external,
      
      prob =
        external_prob_model[[m]],
      
      model_name =
        m,
      
      thresholds =
        thresholds
    )
}



external_dca <-
  bind_rows(
    external_dca_list
  )



# 查看结果

summary(
  external_dca$NetBenefit
)


head(
  external_dca
)




# ============================================================
# 10. Y轴范围
# 只显示0以上
# ============================================================


y_upper <-
  max(
    external_dca$NetBenefit,
    na.rm=TRUE
  ) * 1.15



if(
  y_upper < 0.05
){
  
  y_upper <- 0.05
  
}




# ============================================================
# 11. 绘制External DCA
# ============================================================


p_external_DCA <-
  
  ggplot() +
  
  
  # -------------------------------
# Treat all
# -------------------------------

geom_line(
  
  data =
    external_dca %>%
    distinct(
      Threshold,
      TreatAll
    ),
  
  aes(
    x=Threshold,
    y=TreatAll
  ),
  
  color="grey45",
  linetype="dashed",
  linewidth=0.8
  
) +
  
  
  
  # -------------------------------
# Treat none
# -------------------------------

geom_line(
  
  data =
    data.frame(
      Threshold=
        seq(
          0,
          1,
          0.01
        ),
      TreatNone=0
    ),
  
  aes(
    x=Threshold,
    y=TreatNone
  ),
  
  color="black",
  linetype="dotted",
  linewidth=0.8
  
) +
  
  
  
  # -------------------------------
# 8模型
# -------------------------------

geom_line(
  
  data =
    external_dca %>%
    mutate(
      Model=
        factor(
          Model,
          levels=model_order
        )
    ),
  
  aes(
    x=Threshold,
    y=NetBenefit,
    color=Model,
    linewidth=Model
  ),
  
  lineend="round"
  
) +
  
  
  
  scale_color_manual(
    values=dca_colors,
    breaks=model_order
  ) +
  
  
  
  scale_linewidth_manual(
    
    values=c(
      GLM=0.9,
      DT=0.9,
      RF=0.9,
      SVM=0.9,
      XGB=1.6,
      NN=0.9,
      KNN=0.9,
      ADA=0.9
    ),
    
    guide="none"
    
  ) +
  
  
  
  scale_x_continuous(
    
    limits=
      c(
        0,
        1
      ),
    
    breaks=
      seq(
        0,
        1,
        0.1
      ),
    
    expand=
      c(
        0,
        0
      )
    
  ) +
  
  
  
  scale_y_continuous(
    
    limits=
      c(
        0,
        y_upper
      ),
    
    expand=
      c(
        0,
        0
      )
    
  ) +
  
  
  
  labs(
    
    title=
      "External validation cohort",
    
    x=
      "Threshold probability",
    
    y=
      "Net benefit",
    
    color=NULL
    
  ) +
  
  
  
  theme_classic(
    base_size=13
  ) +
  
  
  
  theme(
    
    plot.title=
      element_text(
        hjust=0.5,
        face="bold",
        size=15
      ),
    
    
    axis.title=
      element_text(
        face="bold",
        size=13
      ),
    
    
    axis.text=
      element_text(
        color="black",
        size=11
      ),
    
    
    panel.border=
      element_rect(
        color="black",
        fill=NA,
        linewidth=0.8
      ),
    
    
    axis.line=
      element_blank(),
    
    
    legend.position=
      c(
        0.88,
        0.70
      ),
    
    
    legend.background=
      element_blank(),
    
    
    legend.key=
      element_blank(),
    
    
    legend.text=
      element_text(
        size=8.5
      )
    
  )




# ============================================================
# 12. 显示
# ============================================================


print(
  p_external_DCA
)




# ============================================================
# 13. 保存图片
# ============================================================


ggsave(
  "STAS_8models_DCA_External.tiff",
  p_external_DCA,
  width=8,
  height=7,
  units="in",
  dpi=600,
  compression="lzw"
)



ggsave(
  "STAS_8models_DCA_External.pdf",
  p_external_DCA,
  width=8,
  height=7,
  units="in"
)




# ============================================================
# 14. 保存DCA数据
# ============================================================


write.csv(
  external_dca,
  "STAS_8models_DCA_external_data.csv",
  row.names=FALSE
)



saveRDS(
  external_dca,
  "STAS_8models_DCA_external_data.rds"
)



cat(
  "\n====================================\n"
)

cat(
  "STAS External DCA Completed\n"
)

cat(
  "====================================\n"
)