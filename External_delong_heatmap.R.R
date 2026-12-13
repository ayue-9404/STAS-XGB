# ============================================================
# 外部验证 DeLong 两两比较 + 三角热图
# ============================================================


# ============================================================
# 1. 加载包
# ============================================================

packages <- c(
  "pROC",
  "ggplot2",
  "reshape2",
  "readxl"
)


for(pkg in packages){
  
  if(!requireNamespace(pkg, quietly = TRUE)){
    install.packages(pkg)
  }
  
}


library(pROC)
library(ggplot2)
library(reshape2)
library(readxl)



# ============================================================
# 2. 读取外部预测概率
# ============================================================


data <- read_excel(
  "外部模型预测概率.xlsx"
)


print(dim(data))
print(colnames(data))



# ============================================================
# 3. STAS处理
# ============================================================


data$STAS <- as.numeric(data$STAS)


print(table(data$STAS))


if(length(unique(data$STAS)) < 2){
  
  stop(
    "STAS必须同时包含0和1"
  )
  
}



# ============================================================
# 4. 自动识别模型
# ============================================================


model_cols <- setdiff(
  colnames(data),
  "STAS"
)


print(model_cols)



# ============================================================
# 5. 转换预测概率
# ============================================================


for(m in model_cols){
  
  data[[m]] <- as.numeric(
    data[[m]]
  )
  
}



# ============================================================
# 6. DeLong P值矩阵
# ============================================================


get_delong_matrix <- function(
    data,
    outcome_col,
    model_cols
){
  
  
  y <- data[[outcome_col]]
  
  
  n <- length(model_cols)
  
  
  p_matrix <- matrix(
    NA,
    nrow=n,
    ncol=n
  )
  
  
  rownames(p_matrix) <- model_cols
  colnames(p_matrix) <- model_cols
  
  
  
  for(i in seq_len(n)){
    
    
    for(j in seq_len(n)){
      
      
      if(i == j){
        next
      }
      
      
      roc1 <- roc(
        response = y,
        predictor = data[[model_cols[i]]],
        quiet = TRUE
      )
      
      
      roc2 <- roc(
        response = y,
        predictor = data[[model_cols[j]]],
        quiet = TRUE
      )
      
      
      test <- roc.test(
        roc1,
        roc2,
        method="delong",
        paired=TRUE
      )
      
      
      p_matrix[i,j] <- test$p.value
      
    }
  }
  
  
  return(p_matrix)
  
}



# ============================================================
# 7. 计算DeLong
# ============================================================


p_matrix <- get_delong_matrix(
  data,
  "STAS",
  model_cols
)


print(
  round(p_matrix,4)
)



write.csv(
  p_matrix,
  "External_DeLong_P_matrix.csv",
  row.names = TRUE
)



# ============================================================
# 8. 三角热图函数
# ============================================================


plot_delong_heatmap <- function(
    p_matrix
){
  
  
  df <- melt(
    p_matrix,
    value.name="P"
  )
  
  
  df$row <- match(
    df$Var1,
    rownames(p_matrix)
  )
  
  
  df$col <- match(
    df$Var2,
    colnames(p_matrix)
  )
  
  
  # 下三角
  
  df <- df[
    df$row > df$col,
  ]
  
  
  df$logP <- -log10(df$P)
  
  
  df$logP[
    is.infinite(df$logP)
  ] <- NA
  
  
  
  # 显著性
  
  df$significance <- ""
  
  
  df$significance[
    df$P < 0.05
  ] <- "*"
  
  
  df$significance[
    df$P < 0.01
  ] <- "**"
  
  
  df$significance[
    df$P < 0.001
  ] <- "***"
  
  
  
  
  df$Var1 <- factor(
    df$Var1,
    levels=rev(rownames(p_matrix))
  )
  
  
  df$Var2 <- factor(
    df$Var2,
    levels=colnames(p_matrix)
  )
  
  
  
  
  p <- ggplot(
    df,
    aes(
      x=Var2,
      y=Var1,
      fill=logP
    )
  )+
    
    
    geom_tile(
      color="white",
      linewidth=0.6
    )+
    
    
    geom_text(
      aes(
        label=significance
      ),
      size=5,
      color="black"
    )+
    
    
    scale_fill_gradientn(
      
      colours=c(
        "#F7FBFF",
        "#D7EEF7",
        "#9ECAE1",
        "#41B6C4",
        "#78C679",
        "#FEE08B",
        "#FDAE61",
        "#F46D43",
        "#D73027",
        "#A50026"
      ),
      
      name=expression(-log[10](P)),
      na.value="white"
      
    )+
    
    
    theme_classic(
      base_size=13
    )+
    
    
    theme(
      
      axis.text.x=element_text(
        angle=45,
        hjust=1,
        color="black"
      ),
      
      axis.text.y=element_text(
        color="black"
      ),
      
      axis.title=element_blank(),
      
      axis.ticks=element_blank(),
      
      panel.border=element_blank(),
      
      legend.title=element_text(
        size=11
      )
      
    )+
    
    
    coord_fixed()
  
  
  return(p)
  
}



# ============================================================
# 9. 绘图
# ============================================================


p <- plot_delong_heatmap(
  p_matrix
)


print(p)



# ============================================================
# 10. 保存
# ============================================================


ggsave(
  "External_DeLong_heatmap.png",
  p,
  width=7,
  height=7,
  dpi=600,
  bg="white"
)



ggsave(
  "External_DeLong_heatmap.pdf",
  p,
  width=7,
  height=7,
  bg="white"
)



cat(
  "DeLong三角热图完成\n"
)