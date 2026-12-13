############################################################
# Multicollinearity analysis
# Cox regression
# GVIF adjusted to VIF
# Added Surgery type
############################################################


library(readxl)
library(dplyr)
library(survival)
library(car)
library(ggplot2)



############################################################
# 1. Read data
############################################################

data <- read_excel("COX.xlsx")


# Remove unnamed columns
data <- data[, !grepl("^\\.\\.\\.", names(data))]



############################################################
# 2. Rename variables
############################################################

data <- data %>%
  
  rename(
    
    Clinical_stage = `临床分期`,
    
    Differentiation = `分化程度`,
    
    Adenocarcinoma_subtype = `腺癌亚型`,
    
    Surgery_type = `手术方式`,
    
    Nodule_type = `Nodule type（结节性质）`,
    
    Lobulated_sign = `lobulated sign（分叶征）`,
    
    Satellite_lesions = `satellite lesions（卫星病灶）`,
    
    Spiculated_lesions = `piculated lesions（毛刺状）`,
    
    Border_characteristics = `border characteristics（边缘特征）`
    
  )



############################################################
# 3. Factor conversion
############################################################


# STAS

data$STAS <- factor(
  
  data$STAS,
  
  levels=c(0,1),
  
  labels=c(
    "STAS negative",
    "STAS positive"
  )
  
)



# Differentiation

data$Differentiation <- factor(
  
  data$Differentiation,
  
  levels=c(
    "高分化",
    "中分化",
    "低分化"
  ),
  
  labels=c(
    "Well differentiated",
    "Moderately differentiated",
    "Poorly differentiated"
  )
  
)



# Adenocarcinoma subtype

data$Adenocarcinoma_subtype <- factor(
  
  data$Adenocarcinoma_subtype,
  
  levels=c(
    "附壁状",
    "腺泡状",
    "乳头状",
    "微乳头状",
    "实性"
  ),
  
  labels=c(
    "Lepidic",
    "Acinar",
    "Papillary",
    "Micropapillary",
    "Solid"
  )
  
)



############################################################
# Surgery type
############################################################

data$Surgery_type <- factor(
  
  data$Surgery_type
  
)



############################################################
# Convert all categorical variables
############################################################


factor_vars <- c(
  
  "STAS",
  "Clinical_stage",
  "Differentiation",
  "Adenocarcinoma_subtype",
  "Surgery_type",
  "Nodule_type",
  "Lobulated_sign",
  "Satellite_lesions",
  "Spiculated_lesions",
  "Border_characteristics"
  
)



data[factor_vars] <- lapply(
  
  data[factor_vars],
  
  factor
  
)



############################################################
# Remove missing data
############################################################

data <- na.omit(data)



############################################################
# 4. Cox regression model
############################################################


cox_model <- coxph(
  
  Surv(RFS_time, Recurrence)
  
  ~
    
    STAS+
    
    Clinical_stage+
    
    Differentiation+
    
    Adenocarcinoma_subtype+
    
    Surgery_type+
    
    Nodule_type+
    
    Lobulated_sign+
    
    Satellite_lesions+
    
    Spiculated_lesions+
    
    Border_characteristics,
  
  data=data
  
)



summary(cox_model)



############################################################
# 5. Calculate GVIF
############################################################


vif_raw <- vif(cox_model)


print(vif_raw)



############################################################
# 6. Convert GVIF to adjusted VIF
############################################################


if(is.matrix(vif_raw)){
  
  
  vif_table <- data.frame(
    
    Variable = rownames(vif_raw),
    
    GVIF = vif_raw[,1],
    
    Df = vif_raw[,2],
    
    Adjusted_VIF = vif_raw[,3]
    
  )
  
  
}else{
  
  
  vif_table <- data.frame(
    
    Variable = names(vif_raw),
    
    Adjusted_VIF = vif_raw
    
  )
  
}



############################################################
# 7. Classification of multicollinearity
############################################################


vif_table <- vif_table %>%
  
  mutate(
    
    Adjusted_VIF = round(Adjusted_VIF,2),
    
    Risk = case_when(
      
      Adjusted_VIF < 5 ~ "Low",
      
      Adjusted_VIF >=5 & Adjusted_VIF <10 ~ "Moderate",
      
      Adjusted_VIF >=10 ~ "High"
      
    )
    
  )



print(vif_table)



############################################################
# 8. Save VIF table
############################################################


write.csv(
  
  vif_table,
  
  "STAS_Cox_Adjusted_VIF_with_Surgery_type.csv",
  
  row.names = FALSE
  
)



############################################################
# 9. VIF plot
############################################################


p <- ggplot(
  
  vif_table,
  
  aes(
    
    x = reorder(Variable, Adjusted_VIF),
    
    y = Adjusted_VIF
    
  )
  
)+
  
  
  geom_col(
    
    width = 0.7
    
  )+
  
  
  geom_hline(
    
    yintercept = 5,
    
    linetype = "dashed"
    
  )+
  
  
  coord_flip()+
  
  
  theme_classic(
    
    base_size = 13
    
  )+
  
  
  labs(
    
    x = "",
    
    y = "Adjusted VIF",
    
    title = "Multicollinearity assessment of Cox model"
    
  )



print(p)



############################################################
# 10. Save figure
############################################################


ggsave(
  
  "STAS_Cox_Adjusted_VIF_with_Surgery_type.pdf",
  
  p,
  
  width = 7,
  
  height = 5
  
)


ggsave(
  
  "STAS_Cox_Adjusted_VIF_with_Surgery_type.tiff",
  
  p,
  
  width = 7,
  
  height = 5,
  
  dpi = 300,
  
  compression = "lzw"
  
)