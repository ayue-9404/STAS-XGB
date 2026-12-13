# =====================================================
# 0. 清空环境
# =====================================================

rm(list = ls())


# =====================================================
# 1. 加载包
# =====================================================

library(dplyr)



# =====================================================
# 2. 读取CT.CSV
# =====================================================

ct <- read.csv(
  "CT.CSV",
  fileEncoding = "GB18030",
  stringsAsFactors = FALSE,
  check.names = FALSE
)


# 查看列名
print(names(ct))


# 查看数据结构
str(ct)



# =====================================================
# 3. 数据类型转换
# =====================================================


# STAS（二分类结局）
# 0 = No
# 1 = Yes

ct$STAS <- factor(
  ct$STAS,
  levels = c(0,1)
)



# -----------------------------
# Nodule type 三分类
# -----------------------------
# 1 / 2 / 3

ct$`Nodule type` <- factor(
  ct$`Nodule type`,
  levels = c(1,2,3)
)



# -----------------------------
# CT二分类征象
# -----------------------------

ct$`lobulated sign` <- factor(
  ct$`lobulated sign`
)


ct$`satellite lesions` <- factor(
  ct$`satellite lesions`
)


ct$`piculated lesions` <- factor(
  ct$`piculated lesions`
)



# =====================================================
# 4. 建立Logistic回归模型
# =====================================================


STAS_model <- glm(
  
  STAS ~ 
    `maximum nodule diameter` +
    `Nodule type` +
    `lobulated sign` +
    `satellite lesions` +
    `piculated lesions`,
  
  data = ct,
  
  family = binomial
  
)



# 查看模型结果
summary(STAS_model)



# =====================================================
# 5. 计算STAS预测概率
# =====================================================


ct$STAS_probability <- predict(
  STAS_model,
  type = "response"
)



# =====================================================
# 6. 查看预测概率
# =====================================================


print(
  head(
    ct[,c(
      "STAS",
      "maximum nodule diameter",
      "Nodule type",
      "STAS_probability"
    )]
  )
)



# =====================================================
# 7. 输出结果
# =====================================================


write.csv(
  ct,
  "CT_STAS_probability.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


cat(
  "完成：已生成 CT_STAS_probability.csv\n"
)