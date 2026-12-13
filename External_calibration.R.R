# ============================================================
# STAS 8-model calibration curves
# External validation cohort
#
# 使用已有：
# external_prob
#
# 不重新训练
# ============================================================


library(ggplot2)
library(dplyr)
library(tidyr)



# ============================================================
# 1. 模型顺序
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
# 2. 颜色
# ============================================================

cal_colors <- c(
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
# 3. 检查
# ============================================================


if(!exists("external_prob")){
  
  stop(
    "没有找到 external_prob"
  )
}



str(external_prob)



# ============================================================
# 4. outcome
# ============================================================


y_external <-
  ifelse(
    external_prob$STAS=="Yes",
    1,
    0
  )



cat("\nExternal STAS:\n")

print(
  table(y_external)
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
# 5. 概率矩阵
# ============================================================


external_prob_model <-
  external_prob %>%
  select(
    all_of(model_order)
  )



# ============================================================
# 6. calibration data函数
# ============================================================


make_calibration_data <- function(
    y,
    prob,
    model_name,
    groups=10
){
  
  
  keep <-
    complete.cases(
      y,
      prob
    )
  
  
  y <- y[keep]
  prob <- prob[keep]
  
  
  prob <-
    pmin(
      pmax(
        prob,
        0
      ),
      1
    )
  
  
  
  breaks <-
    unique(
      quantile(
        prob,
        probs =
          seq(
            0,
            1,
            length.out =
              groups+1
          ),
        na.rm=TRUE
      )
    )
  
  
  if(
    length(breaks)<3
  ){
    
    breaks <-
      seq(
        0,
        1,
        length.out =
          groups+1
      )
  }
  
  
  group <-
    cut(
      prob,
      breaks=breaks,
      include.lowest=TRUE,
      labels=FALSE
    )
  
  
  data.frame(
    y=y,
    prob=prob,
    group=group
  ) %>%
    
    group_by(group) %>%
    
    summarise(
      
      Predicted=
        mean(prob),
      
      Observed=
        mean(y),
      
      N=n(),
      
      .groups="drop"
      
    ) %>%
    
    mutate(
      Model=model_name
    )
  
}




# ============================================================
# 7. 计算外部校准
# ============================================================


cal_external_list <- list()



for(
  m in model_order
){
  
  cat(
    "External calibration:",
    m,
    "\n"
  )
  
  
  cal_external_list[[m]] <-
    
    make_calibration_data(
      y=
        y_external,
      prob=
        external_prob_model[[m]],
      model_name=
        m,
      groups=
        10
    )
}



cal_external <-
  bind_rows(
    cal_external_list
  )



head(cal_external)



# ============================================================
# 8. Calibration statistics
# ============================================================


calculate_calibration_statistics <- function(
    y,
    prob,
    model_name
){
  
  
  keep <-
    complete.cases(
      y,
      prob
    )
  
  
  y <- y[keep]
  prob <- prob[keep]
  
  
  prob_clip <-
    pmin(
      pmax(
        prob,
        0.000001
      ),
      0.999999
    )
  
  
  logit_prob <-
    qlogis(
      prob_clip
    )
  
  
  slope_model <-
    glm(
      y ~ logit_prob,
      family =
        binomial
    )
  
  
  slope <-
    coef(
      slope_model
    )[2]
  
  
  
  intercept_model <-
    glm(
      y ~ offset(logit_prob),
      family =
        binomial
    )
  
  
  intercept <-
    coef(
      intercept_model
    )[1]
  
  
  
  brier <-
    mean(
      (
        y-prob
      )^2
    )
  
  
  
  data.frame(
    Model=model_name,
    Calibration_intercept=intercept,
    Calibration_slope=slope,
    Brier=brier
  )
}



stat_external_list <- list()



for(
  m in model_order
){
  
  stat_external_list[[m]] <-
    
    calculate_calibration_statistics(
      
      y=
        y_external,
      
      prob=
        external_prob_model[[m]],
      
      model_name=
        m
    )
}



calibration_statistics_external <-
  bind_rows(
    stat_external_list
  )



print(
  calibration_statistics_external
)



# ============================================================
# 9. 绘图
# ============================================================


p_external_cal <-
  
  ggplot(
    cal_external,
    aes(
      x=Predicted,
      y=Observed,
      color=Model,
      group=Model
    )
  ) +
  
  
  geom_abline(
    slope=1,
    intercept=0,
    linetype="dashed",
    color="grey45",
    linewidth=0.8
  ) +
  
  
  geom_line(
    aes(
      linewidth=Model
    ),
    lineend="round"
  ) +
  
  
  geom_point(
    size=1.8
  ) +
  
  
  scale_color_manual(
    values=cal_colors,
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
    limits=c(0,1),
    breaks=seq(0,1,0.2),
    expand=c(0,0)
  ) +
  
  
  scale_y_continuous(
    limits=c(0,1),
    breaks=seq(0,1,0.2),
    expand=c(0,0)
  ) +
  
  
  labs(
    title=
      "External validation cohort",
    x=
      "Predicted probability",
    y=
      "Observed probability",
    color=NULL
  ) +
  
  
  coord_equal() +
  
  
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
        0.90,
        0.68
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



print(
  p_external_cal
)



# ============================================================
# 10. 保存
# ============================================================


ggsave(
  "STAS_8models_Calibration_External.tiff",
  p_external_cal,
  width=8,
  height=7,
  units="in",
  dpi=600,
  compression="lzw"
)



ggsave(
  "STAS_8models_Calibration_External.pdf",
  p_external_cal,
  width=8,
  height=7,
  units="in"
)



write.csv(
  cal_external,
  "STAS_8models_Calibration_external_data.csv",
  row.names=FALSE
)



write.csv(
  calibration_statistics_external,
  "STAS_8models_Calibration_external_statistics.csv",
  row.names=FALSE
)



saveRDS(
  cal_external,
  "STAS_8models_Calibration_external_data.rds"
)



saveRDS(
  calibration_statistics_external,
  "STAS_8models_Calibration_external_statistics.rds"
)



cat(
  "\n====================================\n"
)

cat(
  "External calibration completed\n"
)

cat(
  "====================================\n"
)