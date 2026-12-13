############################################################
# ==========================================================
# STAS-related Cox regression analysis
# Univariate + Multivariate Cox regression
# SCI-style Forest Plot
# ==========================================================
#
# Excel file: COX.xlsx
#
# Actual columns:
#
# ID
# STAS
# Recurrence
# RFS_time
# 临床分期
# 分级
# Adenocarcinoma subtype
# Nodule type（结节性质）
# lobulated sign（分叶征）
# satellite lesions（卫星病灶）
# piculated lesions（毛刺状）
# border characteristics（边缘特征）
# Surgical procedure
#
# Adenocarcinoma subtype:
# 附壁状       = Lepidic
# 腺泡状       = Acinar
# 复杂腺样     = Complex glandular
# 微乳头状     = Micropapillary
# 实性         = Solid
#
# Reference:
# Tumor grade: G1
# Adenocarcinoma subtype: Lepidic
# Surgical procedure: Lobectomy
#
############################################################


############################################################
# 1. Load packages
############################################################

library(readxl)
library(survival)
library(broom)
library(dplyr)
library(ggplot2)


############################################################
# 2. Read Excel data
############################################################

data <- read_excel("COX.xlsx")


############################################################
# 3. Check column names
############################################################

cat("\n====================================================\n")
cat("Original Excel column names:\n")
cat("====================================================\n")

print(names(data))


############################################################
# 4. Rename variables using the ACTUAL column names
############################################################

data <- data %>%
  rename(
    
    Clinical_stage = `临床分期`,
    
    Tumor_grade = `分级`,
    
    Adenocarcinoma_subtype = `Adenocarcinoma subtype`,
    
    Nodule_type = `Nodule type（结节性质）`,
    
    Lobulated_sign = `lobulated sign（分叶征）`,
    
    Satellite_lesions = `satellite lesions（卫星病灶）`,
    
    Spiculated_lesions = `piculated lesions（毛刺状）`,
    
    Border_characteristics = `border characteristics（边缘特征）`,
    
    Surgical_method = `Surgical procedure`
    
  )


############################################################
# 5. Check variables after renaming
############################################################

cat("\n====================================================\n")
cat("Variables after renaming:\n")
cat("====================================================\n")

print(names(data))


############################################################
# 6. Check original categories
############################################################

cat("\n====================================================\n")
cat("Original categorical variable values\n")
cat("====================================================\n")


cat("\nClinical stage:\n")
print(unique(data$Clinical_stage))


cat("\nTumor grade:\n")
print(unique(data$Tumor_grade))


cat("\nAdenocarcinoma subtype:\n")
print(unique(data$Adenocarcinoma_subtype))


cat("\nNodule type:\n")
print(unique(data$Nodule_type))


cat("\nLobulated sign:\n")
print(unique(data$Lobulated_sign))


cat("\nSatellite lesions:\n")
print(unique(data$Satellite_lesions))


cat("\nSpiculated lesions:\n")
print(unique(data$Spiculated_lesions))


cat("\nBorder characteristics:\n")
print(unique(data$Border_characteristics))


cat("\nSurgical procedure:\n")
print(unique(data$Surgical_method))


############################################################
# 7. STAS
#
# 0 = STAS negative
# 1 = STAS positive
############################################################

data$STAS <- factor(
  data$STAS,
  levels = c(0, 1),
  labels = c(
    "STAS negative",
    "STAS positive"
  )
)


############################################################
# 8. Recurrence
#
# 1 = recurrence
# 0 = censored
############################################################

data$Recurrence <- as.numeric(
  data$Recurrence
)


############################################################
# 9. RFS time
#
# RFS_time is used directly.
#
# Your example values:
# 23, 4, 18, 12, 10
#
# Therefore, no conversion is performed here.
############################################################

data$RFS_time <- as.numeric(
  data$RFS_time
)


############################################################
# 10. Clinical stage
############################################################

data$Clinical_stage <- factor(
  data$Clinical_stage
)


############################################################
# 11. Tumor grade
#
# G1 = reference
#
# G2 vs G1
# G3 vs G1
############################################################

data$Tumor_grade <- factor(
  data$Tumor_grade,
  levels = c(
    "G1",
    "G2",
    "G3"
  )
)


############################################################
# 12. Adenocarcinoma subtype
#
# Five categories:
#
# 附壁状       = Lepidic
# 腺泡状       = Acinar
# 复杂腺样     = Complex glandular
# 微乳头状     = Micropapillary
# 实性         = Solid
#
# Reference = Lepidic
############################################################

data$Adenocarcinoma_subtype <- factor(
  
  data$Adenocarcinoma_subtype,
  
  levels = c(
    "附壁状",
    "腺泡状",
    "复杂腺样",
    "微乳头状",
    "实性"
  ),
  
  labels = c(
    "Lepidic",
    "Acinar",
    "Complex glandular",
    "Micropapillary",
    "Solid"
  )
)


############################################################
# 13. Nodule type
############################################################

data$Nodule_type <- factor(
  data$Nodule_type
)


############################################################
# 14. Lobulated sign
############################################################

data$Lobulated_sign <- factor(
  data$Lobulated_sign
)


############################################################
# 15. Satellite lesions
############################################################

data$Satellite_lesions <- factor(
  data$Satellite_lesions
)


############################################################
# 16. Spiculated lesions
############################################################

data$Spiculated_lesions <- factor(
  data$Spiculated_lesions
)


############################################################
# 17. Border characteristics
############################################################

data$Border_characteristics <- factor(
  data$Border_characteristics
)


############################################################
# 18. Surgical procedure
#
# 肺叶切除 = Lobectomy
# 肺段切除 = Segmentectomy
#
# Reference = Lobectomy
############################################################

data$Surgical_method <- factor(
  
  data$Surgical_method,
  
  levels = c(
    "肺叶切除",
    "肺段切除"
  ),
  
  labels = c(
    "Lobectomy",
    "Segmentectomy"
  )
)


############################################################
# 19. Check final factor levels
############################################################

cat("\n====================================================\n")
cat("Final factor levels\n")
cat("====================================================\n")


cat("\nSTAS:\n")
print(levels(data$STAS))


cat("\nClinical stage:\n")
print(levels(data$Clinical_stage))


cat("\nTumor grade:\n")
print(levels(data$Tumor_grade))


cat("\nAdenocarcinoma subtype:\n")
print(levels(data$Adenocarcinoma_subtype))


cat("\nSurgical method:\n")
print(levels(data$Surgical_method))


############################################################
# 20. Check sample size
############################################################

cat("\n====================================================\n")
cat("Sample size\n")
cat("====================================================\n")

cat(
  "Number of patients before missing-value exclusion:",
  nrow(data),
  "\n"
)


############################################################
# 21. Complete-case analysis
############################################################

analysis_vars <- c(
  
  "STAS",
  "Recurrence",
  "RFS_time",
  "Clinical_stage",
  "Tumor_grade",
  "Adenocarcinoma_subtype",
  "Nodule_type",
  "Lobulated_sign",
  "Satellite_lesions",
  "Spiculated_lesions",
  "Border_characteristics",
  "Surgical_method"
  
)


data_analysis <- data %>%
  select(
    all_of(analysis_vars)
  ) %>%
  na.omit()


############################################################
# 22. Sample size after complete-case analysis
############################################################

cat(
  "Number of patients after complete-case analysis:",
  nrow(data_analysis),
  "\n"
)


############################################################
# 23. Number of recurrence events
############################################################

cat(
  "Number of recurrence events:",
  sum(data_analysis$Recurrence == 1),
  "\n"
)


############################################################
# 24. Define variables for univariate Cox
############################################################

cox_vars <- c(
  
  "STAS",
  "Clinical_stage",
  "Tumor_grade",
  "Adenocarcinoma_subtype",
  "Nodule_type",
  "Lobulated_sign",
  "Satellite_lesions",
  "Spiculated_lesions",
  "Border_characteristics",
  "Surgical_method"
  
)


############################################################
# 25. Univariate Cox regression
############################################################

uni_results <- lapply(
  
  cox_vars,
  
  function(v) {
    
    formula_uni <- as.formula(
      paste(
        "Surv(RFS_time, Recurrence) ~",
        v
      )
    )
    
    
    fit <- coxph(
      formula_uni,
      data = data_analysis
    )
    
    
    tidy(
      fit,
      exponentiate = TRUE,
      conf.int = TRUE
    ) %>%
      mutate(
        Model = "Univariate"
      )
    
  }
  
) %>%
  bind_rows()


############################################################
# 26. Multivariate Cox regression
############################################################

multi_formula <- as.formula(
  
  paste(
    
    "Surv(RFS_time, Recurrence) ~",
    
    paste(
      cox_vars,
      collapse = " + "
    )
    
  )
  
)


############################################################
# 27. Fit multivariate Cox model
############################################################

multi_fit <- coxph(
  
  multi_formula,
  
  data = data_analysis
  
)


############################################################
# 28. Multivariate Cox results
############################################################

multi_results <- tidy(
  
  multi_fit,
  
  exponentiate = TRUE,
  
  conf.int = TRUE
  
) %>%
  
  mutate(
    Model = "Multivariate"
  )


############################################################
# 29. Combine univariate and multivariate results
############################################################

forest <- bind_rows(
  
  uni_results,
  
  multi_results
  
)


############################################################
# 30. Keep valid HR estimates
############################################################

forest <- forest %>%
  
  filter(
    
    is.finite(estimate),
    
    is.finite(conf.low),
    
    is.finite(conf.high),
    
    estimate > 0,
    
    conf.low > 0,
    
    conf.high > 0
    
  )


############################################################
# 31. Create variable names
############################################################

forest <- forest %>%
  
  mutate(
    
    
    Variable = case_when(
      
      grepl(
        "^STAS",
        term
      ) ~
        "STAS status",
      
      
      grepl(
        "^Clinical_stage",
        term
      ) ~
        "Clinical stage",
      
      
      grepl(
        "^Tumor_grade",
        term
      ) ~
        "Tumor grade",
      
      
      grepl(
        "^Adenocarcinoma_subtype",
        term
      ) ~
        "Adenocarcinoma subtype",
      
      
      grepl(
        "^Nodule_type",
        term
      ) ~
        "Nodule type",
      
      
      grepl(
        "^Lobulated_sign",
        term
      ) ~
        "Lobulated sign",
      
      
      grepl(
        "^Satellite_lesions",
        term
      ) ~
        "Satellite lesions",
      
      
      grepl(
        "^Spiculated_lesions",
        term
      ) ~
        "Spiculated lesions",
      
      
      grepl(
        "^Border_characteristics",
        term
      ) ~
        "Border characteristics",
      
      
      grepl(
        "^Surgical_method",
        term
      ) ~
        "Surgical procedure",
      
      
      TRUE ~
        term
      
    )
    
  )


############################################################
# 32. Create comparison labels
############################################################

forest <- forest %>%
  
  mutate(
    
    
    Comparison = case_when(
      
      
      grepl(
        "^STAS",
        term
      ) ~
        "STAS positive vs negative",
      
      
      grepl(
        "Clinical_stage",
        term
      ) ~
        paste0(
          "Stage ",
          gsub(
            "Clinical_stage",
            "",
            term
          ),
          " vs reference"
        ),
      
      
      grepl(
        "Tumor_gradeG2",
        term
      ) ~
        "G2 vs G1",
      
      
      grepl(
        "Tumor_gradeG3",
        term
      ) ~
        "G3 vs G1",
      
      
      grepl(
        "Adenocarcinoma_subtypeAcinar",
        term
      ) ~
        "Acinar vs Lepidic",
      
      
      grepl(
        "Adenocarcinoma_subtypeComplex",
        term
      ) ~
        "Complex glandular vs Lepidic",
      
      
      grepl(
        "Adenocarcinoma_subtypeMicropapillary",
        term
      ) ~
        "Micropapillary vs Lepidic",
      
      
      grepl(
        "Adenocarcinoma_subtypeSolid",
        term
      ) ~
        "Solid vs Lepidic",
      
      
      grepl(
        "Surgical_methodSegmentectomy",
        term
      ) ~
        "Segmentectomy vs Lobectomy",
      
      
      TRUE ~
        term
      
    )
    
  )


############################################################
# 33. Format HR and 95% CI
############################################################

forest <- forest %>%
  
  mutate(
    
    HR_CI = paste0(
      
      sprintf(
        "%.2f",
        estimate
      ),
      
      " (",
      
      sprintf(
        "%.2f",
        conf.low
      ),
      
      "-",
      
      sprintf(
        "%.2f",
        conf.high
      ),
      
      ")"
      
    )
    
  )


############################################################
# 34. Format P values
############################################################

forest <- forest %>%
  
  mutate(
    
    P_value = case_when(
      
      p.value < 0.001 ~
        "<0.001",
      
      TRUE ~
        sprintf(
          "%.3f",
          p.value
        )
      
    )
    
  )


############################################################
# 35. Print final Cox results
############################################################

cat("\n====================================================\n")
cat("Final Cox regression results\n")
cat("====================================================\n")


print(
  
  forest %>%
    select(
      Model,
      Variable,
      Comparison,
      estimate,
      conf.low,
      conf.high,
      p.value
    )
  
)


############################################################
# 36. Set variable order
############################################################

variable_order <- c(
  
  "Surgical procedure",
  "Border characteristics",
  "Spiculated lesions",
  "Satellite lesions",
  "Lobulated sign",
  "Nodule type",
  "Adenocarcinoma subtype",
  "Tumor grade",
  "Clinical stage",
  "STAS status"
  
)


forest$Variable <- factor(
  
  forest$Variable,
  
  levels = rev(
    variable_order
  )
  
)


############################################################
# 37. Set model order
############################################################

forest$Model <- factor(
  
  forest$Model,
  
  levels = c(
    "Univariate",
    "Multivariate"
  )
  
)


############################################################
# 38. Position dodge
############################################################

dodge <- position_dodge(
  width = 0.70
)


############################################################
# 39. Forest plot
############################################################

p <- ggplot(
  
  forest,
  
  aes(
    x = estimate,
    y = Variable,
    color = Model
  )
  
) +
  
  
  ##########################################################
# Confidence interval
##########################################################

geom_errorbar(
  
  aes(
    xmin = conf.low,
    xmax = conf.high
  ),
  
  orientation = "y",
  
  height = 0.18,
  
  linewidth = 0.75,
  
  position = dodge
  
) +
  
  
  ##########################################################
# HR point
##########################################################

geom_point(
  
  size = 3.0,
  
  position = dodge
  
) +
  
  
  ##########################################################
# Reference line HR = 1
##########################################################

geom_vline(
  
  xintercept = 1,
  
  linetype = "dashed",
  
  linewidth = 0.7
  
) +
  
  
  ##########################################################
# HR (95% CI)
##########################################################

geom_text(
  
  aes(
    x = 6,
    label = HR_CI
  ),
  
  hjust = 0,
  
  size = 3.5,
  
  position = dodge,
  
  show.legend = FALSE
  
) +
  
  
  ##########################################################
# P value
##########################################################

geom_text(
  
  aes(
    x = 25,
    label = paste0(
      "P=",
      P_value
    )
  ),
  
  hjust = 0,
  
  size = 3.5,
  
  position = dodge,
  
  show.legend = FALSE
  
) +
  
  
  ##########################################################
# Log10 HR axis
##########################################################

scale_x_log10(
  
  limits = c(
    0.05,
    50
  ),
  
  breaks = c(
    0.05,
    0.1,
    0.2,
    0.5,
    1,
    2,
    5,
    10,
    20,
    50
  )
  
) +
  
  
  ##########################################################
# Model colours
##########################################################

scale_color_manual(
  
  values = c(
    
    "Univariate" = "#2C7BB6",
    
    "Multivariate" = "#D7191C"
    
  )
  
) +
  
  
  ##########################################################
# Prevent text clipping
##########################################################

coord_cartesian(
  
  clip = "off"
  
) +
  
  
  ##########################################################
# SCI-style theme
##########################################################

theme_classic(
  
  base_size = 13
  
) +
  
  
  theme(
    
    legend.position = "top",
    
    legend.text = element_text(
      size = 11
    ),
    
    axis.text.y = element_text(
      size = 11,
      face = "bold",
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 10,
      color = "black"
    ),
    
    axis.title.x = element_text(
      size = 12,
      face = "bold"
    ),
    
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    ),
    
    plot.margin = margin(
      10,
      180,
      10,
      10
    )
    
  ) +
  
  
  ##########################################################
# Labels
##########################################################

labs(
  
  title =
    "Cox regression analysis of recurrence-free survival",
  
  x =
    "Hazard ratio (95% CI)",
  
  y =
    "",
  
  color =
    ""
  
)


############################################################
# 40. Display forest plot
############################################################

print(p)


############################################################
# 41. Save PDF
############################################################

ggsave(
  
  filename =
    "STAS_Cox_Forest_Plot.pdf",
  
  plot =
    p,
  
  width =
    13,
  
  height =
    10
  
)


############################################################
# 42. Save TIFF
############################################################

ggsave(
  
  filename =
    "STAS_Cox_Forest_Plot.tiff",
  
  plot =
    p,
  
  width =
    13,
  
  height =
    10,
  
  dpi =
    600,
  
  compression =
    "lzw"
  
)


############################################################
# 43. Export Cox results
############################################################

write.csv(
  
  forest,
  
  "STAS_Cox_Regression_Results.csv",
  
  row.names = FALSE
  
)


############################################################
# 44. Export multivariate model summary
############################################################

multi_summary <- tidy(
  
  multi_fit,
  
  exponentiate = TRUE,
  
  conf.int = TRUE
  
)


write.csv(
  
  multi_summary,
  
  "STAS_Multivariate_Cox_Results.csv",
  
  row.names = FALSE
  
)


############################################################
# 45. Check proportional hazards assumption
############################################################

cat("\n====================================================\n")
cat("Proportional hazards assumption\n")
cat("====================================================\n")


ph_test <- cox.zph(
  multi_fit
)


print(ph_test)


############################################################
# 46. Save proportional hazards test
############################################################

ph_results <- as.data.frame(
  ph_test$table
)


ph_results$Variable <- rownames(
  ph_results
)


rownames(
  ph_results
) <- NULL


write.csv(
  
  ph_results,
  
  "STAS_Cox_PH_Assumption_Test.csv",
  
  row.names = FALSE
  
)


############################################################
# END
############################################################
