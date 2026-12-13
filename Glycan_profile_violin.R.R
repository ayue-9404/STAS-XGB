# ============================================================
# ============================================================
#        STAS + N-glycan 糖型小提琴气泡图
#
#        Excel文件：糖型.xlsx
#
#        一行5个 Peak
#
#        糖链结构
#             ↓
#        小提琴 + beeswarm
#
# ============================================================
# ============================================================


# ============================================================
# 0. 加载R包
# ============================================================

library(readxl)
library(ggplot2)
library(dplyr)
library(patchwork)
library(ggbeeswarm)


# ============================================================
# 1. 读取Excel
# ============================================================

data <- read_excel(
  "糖型.xlsx"
)


# ============================================================
# 2. 检查数据
# ============================================================

cat("\n==============================\n")
cat("数据列名：\n")
cat("==============================\n")

print(names(data))


cat("\n==============================\n")
cat("前6行数据：\n")
cat("==============================\n")

print(head(data))


cat("\n==============================\n")
cat("STAS分组：\n")
cat("==============================\n")

print(table(data$STAS))


# ============================================================
# 3. STAS分组
# ============================================================

data <- data %>%
  
  mutate(
    
    STAS_group = case_when(
      
      STAS == 0 ~ "STAS−",
      
      STAS == 1 ~ "STAS+",
      
      TRUE ~ as.character(STAS)
      
    )
    
  )


data$STAS_group <- factor(
  
  data$STAS_group,
  
  levels = c(
    
    "STAS−",
    
    "STAS+"
    
  )
  
)


# ============================================================
# 4. Peak列表
# ============================================================

peak_names <- c(
  
  "Peak1",
  "Peak2",
  "Peak3",
  "Peak4",
  "Peak5",
  "Peak6",
  "Peak7",
  "Peak8",
  "Peak9",
  "Peak9p",
  "Peak10",
  "Peak11",
  "Peak12"
  
)


# ============================================================
# 5. 检查Peak是否存在
# ============================================================

missing_peaks <- setdiff(
  
  peak_names,
  
  names(data)
  
)


if (length(missing_peaks) > 0) {
  
  stop(
    
    paste(
      
      "以下Peak在Excel中不存在：",
      
      paste(
        missing_peaks,
        collapse = ", "
      )
      
    )
    
  )
  
}


# ============================================================
# 6. Peak与糖型对应关系
# ============================================================

glycan_annotation <- data.frame(
  
  
  Peak = c(
    
    "Peak1",
    "Peak2",
    "Peak3",
    "Peak4",
    "Peak5",
    "Peak6",
    "Peak7",
    "Peak8",
    "Peak9",
    "Peak9p",
    "Peak10",
    "Peak11",
    "Peak12"
    
  ),
  
  
  Glycan = c(
    
    "FA2G0",
    
    "FBA2G0",
    
    "FA2G1",
    
    "FA2G1",
    
    "A2G2",
    
    "FA2G2",
    
    "FBA2G2",
    
    "A3G3",
    
    "A3G3F(α1-3)",
    
    "FA3G3",
    
    "FA3G3F(α1-3)",
    
    "A4G4",
    
    "A4G4F(α1-3)"
    
  ),
  
  
  # 天线数量
  Antenna = c(
    
    2,
    2,
    2,
    2,
    
    2,
    2,
    2,
    
    3,
    3,
    3,
    3,
    
    4,
    4
    
  ),
  
  
  # Gal数量
  Gal = c(
    
    0,
    0,
    1,
    1,
    
    2,
    2,
    2,
    
    3,
    3,
    3,
    3,
    
    4,
    4
    
  ),
  
  
  # 核心Fuc
  CoreFuc = c(
    
    TRUE,
    TRUE,
    TRUE,
    TRUE,
    
    FALSE,
    TRUE,
    TRUE,
    
    FALSE,
    FALSE,
    TRUE,
    TRUE,
    
    FALSE,
    FALSE
    
  ),
  
  
  # 分支α1-3 Fuc
  BranchFuc = c(
    
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    
    FALSE,
    FALSE,
    FALSE,
    
    FALSE,
    TRUE,
    FALSE,
    TRUE,
    
    FALSE,
    TRUE
    
  ),
  
  
  # Bisecting GlcNAc
  Bisecting = c(
    
    FALSE,
    TRUE,
    FALSE,
    FALSE,
    
    FALSE,
    FALSE,
    TRUE,
    
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    
    FALSE,
    FALSE
    
  ),
  
  
  stringsAsFactors = FALSE
  
)


# ============================================================
# 7. 糖残基颜色
# ============================================================

glycan_colors <- list(
  
  GlcNAc = "#4C78A8",
  
  Man = "#59A14F",
  
  Gal = "#F2CF5B",
  
  Fuc = "#E15759"
  
)


# ============================================================
# 8. 绘制糖残基函数
# ============================================================

draw_residue <- function(
    
  p,
  
  type,
  
  x,
  
  y,
  
  size = 4.2
  
) {
  
  
  # ----------------------------------------------------------
  # GlcNAc
  # 方形
  # ----------------------------------------------------------
  
  if (type == "GlcNAc") {
    
    p <- p +
      
      geom_point(
        
        aes(
          
          x = x,
          
          y = y
          
        ),
        
        shape = 22,
        
        size = size,
        
        fill = glycan_colors$GlcNAc,
        
        color = "black",
        
        stroke = 0.5
        
      )
    
  }
  
  
  # ----------------------------------------------------------
  # Man
  # 圆形
  # ----------------------------------------------------------
  
  if (type == "Man") {
    
    p <- p +
      
      geom_point(
        
        aes(
          
          x = x,
          
          y = y
          
        ),
        
        shape = 21,
        
        size = size,
        
        fill = glycan_colors$Man,
        
        color = "black",
        
        stroke = 0.5
        
      )
    
  }
  
  
  # ----------------------------------------------------------
  # Gal
  # 圆形
  # ----------------------------------------------------------
  
  if (type == "Gal") {
    
    p <- p +
      
      geom_point(
        
        aes(
          
          x = x,
          
          y = y
          
        ),
        
        shape = 21,
        
        size = size,
        
        fill = glycan_colors$Gal,
        
        color = "black",
        
        stroke = 0.5
        
      )
    
  }
  
  
  # ----------------------------------------------------------
  # Fuc
  # 三角形
  # ----------------------------------------------------------
  
  if (type == "Fuc") {
    
    p <- p +
      
      geom_point(
        
        aes(
          
          x = x,
          
          y = y
          
        ),
        
        shape = 24,
        
        size = size,
        
        fill = glycan_colors$Fuc,
        
        color = "black",
        
        stroke = 0.5
        
      )
    
  }
  
  
  return(p)
  
}


# ============================================================
# 9. 创建N-glycan基础结构
# ============================================================

create_base <- function() {
  
  
  p <- ggplot()
  
  
  # ----------------------------------------------------------
  # 核心连接
  # ----------------------------------------------------------
  
  p <- p +
    
    geom_segment(
      
      aes(
        
        x = 0,
        
        y = 0,
        
        xend = 0,
        
        yend = 1
        
      ),
      
      linewidth = 0.55
      
    )
  
  
  # ----------------------------------------------------------
  # 两个核心GlcNAc
  # ----------------------------------------------------------
  
  p <- draw_residue(
    
    p,
    
    "GlcNAc",
    
    0,
    
    0
    
  )
  
  
  p <- draw_residue(
    
    p,
    
    "GlcNAc",
    
    0,
    
    1
    
  )
  
  
  # ----------------------------------------------------------
  # Man分支
  # ----------------------------------------------------------
  
  p <- p +
    
    geom_segment(
      
      aes(
        
        x = 0,
        
        y = 1,
        
        xend = -0.75,
        
        yend = 2
        
      ),
      
      linewidth = 0.55
      
    ) +
    
    geom_segment(
      
      aes(
        
        x = 0,
        
        y = 1,
        
        xend = 0.75,
        
        yend = 2
        
      ),
      
      linewidth = 0.55
      
    )
  
  
  # ----------------------------------------------------------
  # Man
  # ----------------------------------------------------------
  
  p <- draw_residue(
    
    p,
    
    "Man",
    
    0,
    
    2
    
  )
  
  
  p <- draw_residue(
    
    p,
    
    "Man",
    
    -0.75,
    
    2
    
  )
  
  
  p <- draw_residue(
    
    p,
    
    "Man",
    
    0.75,
    
    2
    
  )
  
  
  return(p)
  
}


# ============================================================
# 10. 创建不同糖型
# ============================================================

create_glycan <- function(
    
  antenna,
  
  gal,
  
  core_fuc = FALSE,
  
  branch_fuc = FALSE,
  
  bisecting = FALSE
  
) {
  
  
  p <- create_base()
  
  
  # ==========================================================
  # 双天线
  # ==========================================================
  
  p <- p +
    
    geom_segment(
      
      aes(
        
        x = -0.75,
        
        y = 2,
        
        xend = -1.45,
        
        yend = 3
        
      ),
      
      linewidth = 0.55
      
    ) +
    
    geom_segment(
      
      aes(
        
        x = 0.75,
        
        y = 2,
        
        xend = 1.45,
        
        yend = 3
        
      ),
      
      linewidth = 0.55
      
    )
  
  
  p <- draw_residue(
    
    p,
    
    "GlcNAc",
    
    -1.45,
    
    3
    
  )
  
  
  p <- draw_residue(
    
    p,
    
    "GlcNAc",
    
    1.45,
    
    3
    
  )
  
  
  # ==========================================================
  # Gal 1
  # ==========================================================
  
  if (gal >= 1) {
    
    p <- p +
      
      geom_segment(
        
        aes(
          
          x = -1.45,
          
          y = 3,
          
          xend = -1.45,
          
          yend = 4
          
        ),
        
        linewidth = 0.55
        
      )
    
    
    p <- draw_residue(
      
      p,
      
      "Gal",
      
      -1.45,
      
      4
      
    )
    
  }
  
  
  # ==========================================================
  # Gal 2
  # ==========================================================
  
  if (gal >= 2) {
    
    p <- p +
      
      geom_segment(
        
        aes(
          
          x = 1.45,
          
          y = 3,
          
          xend = 1.45,
          
          yend = 4
          
        ),
        
        linewidth = 0.55
        
      )
    
    
    p <- draw_residue(
      
      p,
      
      "Gal",
      
      1.45,
      
      4
      
    )
    
  }
  
  
  # ==========================================================
  # 三天线
  # ==========================================================
  
  if (antenna >= 3) {
    
    p <- p +
      
      geom_segment(
        
        aes(
          
          x = 0,
          
          y = 2,
          
          xend = 0,
          
          yend = 3
          
        ),
        
        linewidth = 0.55
        
      )
    
    
    p <- draw_residue(
      
      p,
      
      "GlcNAc",
      
      0,
      
      3
      
    )
    
    
    p <- p +
      
      geom_segment(
        
        aes(
          
          x = 0,
          
          y = 3,
          
          xend = 0,
          
          yend = 4
          
        ),
        
        linewidth = 0.55
        
      )
    
    
    p <- draw_residue(
      
      p,
      
      "Gal",
      
      0,
      
      4
      
    )
    
  }
  
  
  # ==========================================================
  # 四天线
  # ==========================================================
  
  if (antenna >= 4) {
    
    p <- p +
      
      geom_segment(
        
        aes(
          
          x = -0.4,
          
          y = 2,
          
          xend = -2.1,
          
          yend = 3
          
        ),
        
        linewidth = 0.55
        
      )
    
    
    p <- draw_residue(
      
      p,
      
      "GlcNAc",
      
      -2.1,
      
      3
      
    )
    
    
    p <- p +
      
      geom_segment(
        
        aes(
          
          x = -2.1,
          
          y = 3,
          
          xend = -2.1,
          
          yend = 4
          
        ),
        
        linewidth = 0.55
        
      )
    
    
    p <- draw_residue(
      
      p,
      
      "Gal",
      
      -2.1,
      
      4
      
    )
    
  }
  
  
  # ==========================================================
  # 核心Fuc
  # ==========================================================
  
  if (core_fuc) {
    
    p <- p +
      
      geom_segment(
        
        aes(
          
          x = 0,
          
          y = 0.15,
          
          xend = -0.8,
          
          yend = -0.7
          
        ),
        
        linewidth = 0.55
        
      )
    
    
    p <- draw_residue(
      
      p,
      
      "Fuc",
      
      -0.8,
      
      -0.7,
      
      size = 3.8
      
    )
    
  }
  
  
  # ==========================================================
  # Bisecting GlcNAc
  # ==========================================================
  
  if (bisecting) {
    
    p <- p +
      
      geom_segment(
        
        aes(
          
          x = 0,
          
          y = 2,
          
          xend = 0,
          
          yend = 2.9
          
        ),
        
        linewidth = 0.55
        
      )
    
    
    p <- draw_residue(
      
      p,
      
      "GlcNAc",
      
      0,
      
      2.9,
      
      size = 3.8
      
    )
    
  }
  
  
  # ==========================================================
  # α1-3 分支Fuc
  # ==========================================================
  
  if (branch_fuc) {
    
    p <- p +
      
      geom_segment(
        
        aes(
          
          x = 1.45,
          
          y = 3,
          
          xend = 2.25,
          
          yend = 3.8
          
        ),
        
        linewidth = 0.55
        
      )
    
    
    p <- draw_residue(
      
      p,
      
      "Fuc",
      
      2.25,
      
      3.8,
      
      size = 3.8
      
    )
    
  }
  
  
  # ==========================================================
  # 糖型统一格式
  # ==========================================================
  
  p <- p +
    
    coord_fixed(
      
      xlim = c(
        -2.8,
        2.8
      ),
      
      ylim = c(
        -1.2,
        4.8
      ),
      
      clip = "off"
      
    ) +
    
    theme_void()
  
  
  return(p)
  
}


# ============================================================
# 11. 创建所有糖型
# ============================================================

glycan_plots <- list()


for (i in seq_len(
  
  nrow(
    glycan_annotation
  )
  
)) {
  
  
  glycan_plots[[
    
    glycan_annotation$Peak[i]
    
  ]] <-
    
    create_glycan(
      
      antenna =
        
        glycan_annotation$Antenna[i],
      
      gal =
        
        glycan_annotation$Gal[i],
      
      core_fuc =
        
        glycan_annotation$CoreFuc[i],
      
      branch_fuc =
        
        glycan_annotation$BranchFuc[i],
      
      bisecting =
        
        glycan_annotation$Bisecting[i]
      
    )
  
}


# ============================================================
# 12. 小提琴 + beeswarm函数
# ============================================================

make_violin <- function(
    
  peak
  
) {
  
  
  # ----------------------------------------------------------
  # 数据
  # ----------------------------------------------------------
  
  df <- data %>%
    
    select(
      
      STAS_group,
      
      all_of(peak)
      
    ) %>%
    
    rename(
      
      Value = all_of(peak)
      
    ) %>%
    
    filter(
      
      !is.na(Value)
      
    )
  
  
  # ----------------------------------------------------------
  # Wilcoxon检验
  # ----------------------------------------------------------
  
  p_value <- wilcox.test(
    
    Value ~ STAS_group,
    
    data = df
    
  )$p.value
  
  
  # ----------------------------------------------------------
  # P值显示
  # ----------------------------------------------------------
  
  p_label <- ifelse(
    
    p_value < 0.001,
    
    "P < 0.001",
    
    ifelse(
      
      p_value < 0.01,
      
      "P < 0.01",
      
      ifelse(
        
        p_value < 0.05,
        
        "P < 0.05",
        
        paste0(
          
          "P = ",
          
          format.pval(
            
            p_value,
            
            digits = 2
            
          )
          
        )
        
      )
      
    )
    
  )
  
  
  # ----------------------------------------------------------
  # Y轴范围
  # ----------------------------------------------------------
  
  ymax <- max(
    
    df$Value,
    
    na.rm = TRUE
    
  )
  
  
  ymin <- min(
    
    df$Value,
    
    na.rm = TRUE
    
  )
  
  
  yrange <- ymax - ymin
  
  
  if (yrange == 0) {
    
    yrange <- 1
    
  }
  
  
  # ----------------------------------------------------------
  # 小提琴
  # ----------------------------------------------------------
  
  p <- ggplot(
    
    df,
    
    aes(
      
      x = STAS_group,
      
      y = Value,
      
      fill = STAS_group
      
    )
    
  ) +
    
    
    geom_violin(
      
      width = 0.80,
      
      trim = FALSE,
      
      alpha = 0.60,
      
      color = NA
      
    ) +
    
    
    # --------------------------------------------------------
  # 中位数/四分位数
  # --------------------------------------------------------
  
  geom_boxplot(
    
    width = 0.10,
    
    fill = "white",
    
    color = "black",
    
    alpha = 0.85,
    
    outlier.shape = NA,
    
    linewidth = 0.35
    
  ) +
    
    
    # --------------------------------------------------------
  # Beeswarm
  # --------------------------------------------------------
  
  geom_quasirandom(
    
    aes(
      
      size = Value
      
    ),
    
    width = 0.18,
    
    alpha = 0.55,
    
    shape = 21,
    
    color = "white",
    
    stroke = 0.25
    
  ) +
    
    
    # --------------------------------------------------------
  # 点大小
  # --------------------------------------------------------
  
  scale_size_continuous(
    
    range = c(
      
      1.1,
      
      3.2
      
    ),
    
    guide = "none"
    
  ) +
    
    
    # --------------------------------------------------------
  # 颜色
  # --------------------------------------------------------
  
  scale_fill_manual(
    
    values = c(
      
      "STAS−" = "#4C78A8",
      
      "STAS+" = "#D95F5F"
      
    )
    
  ) +
    
    
    # --------------------------------------------------------
  # P值
  # --------------------------------------------------------
  
  annotate(
    
    "text",
    
    x = 1.5,
    
    y = ymax + yrange * 0.12,
    
    label = p_label,
    
    size = 3.0,
    
    fontface = "italic"
    
  ) +
    
    
    # --------------------------------------------------------
  # Y轴
  # --------------------------------------------------------
  
  scale_y_continuous(
    
    expand = expansion(
      
      mult = c(
        
        0.05,
        
        0.22
        
      )
      
    )
    
  ) +
    
    
    labs(
      
      x = NULL,
      
      y = NULL
      
    ) +
    
    
    # --------------------------------------------------------
  # SCI风格
  # --------------------------------------------------------
  
  theme_classic(
    
    base_size = 10
    
  ) +
    
    theme(
      
      legend.position = "none",
      
      axis.text.x = element_text(
        
        size = 8,
        
        color = "black"
        
      ),
      
      axis.text.y = element_text(
        
        size = 7.5,
        
        color = "black"
        
      ),
      
      axis.title = element_blank(),
      
      axis.line = element_line(
        
        linewidth = 0.5,
        
        color = "black"
        
      ),
      
      axis.ticks = element_line(
        
        linewidth = 0.4,
        
        color = "black"
        
      ),
      
      panel.grid = element_blank(),
      
      plot.margin = margin(
        
        2,
        
        5,
        
        3,
        
        5
        
      )
      
    )
  
  
  return(p)
  
}


# ============================================================
# 13. 创建单个Peak面板
# ============================================================

make_peak_panel <- function(
    
  peak
  
) {
  
  
  # ----------------------------------------------------------
  # Peak显示名称
  # ----------------------------------------------------------
  
  peak_display <- ifelse(
    
    peak == "Peak9p",
    
    "Peak9′",
    
    peak
    
  )
  
  
  # ----------------------------------------------------------
  # 糖型名称
  # ----------------------------------------------------------
  
  glycan_name <-
    
    glycan_annotation$Glycan[
      
      match(
        
        peak,
        
        glycan_annotation$Peak
        
      )
      
    ]
  
  
  # ----------------------------------------------------------
  # 长糖型自动换行
  # ----------------------------------------------------------
  
  glycan_display <- glycan_name
  
  
  if (
    
    nchar(
      
      glycan_display
      
    ) > 10
    
  ) {
    
    glycan_display <- gsub(
      
      "\\(α1-3\\)",
      
      "\n(α1-3)",
      
      glycan_display
      
    )
    
  }
  
  
  # ==========================================================
  # 顶部Peak + 糖型标题
  # ==========================================================
  
  title_plot <- ggplot() +
    
    
    annotate(
      
      "text",
      
      x = 0,
      
      y = 1,
      
      label = peak_display,
      
      size = 4.2,
      
      fontface = "bold",
      
      color = "black"
      
    ) +
    
    
    annotate(
      
      "text",
      
      x = 0,
      
      y = 0.48,
      
      label = glycan_display,
      
      size = 3.2,
      
      fontface = "italic",
      
      color = "black",
      
      lineheight = 0.9
      
    ) +
    
    
    coord_cartesian(
      
      xlim = c(
        
        -1,
        
        1
        
      ),
      
      ylim = c(
        
        0,
        
        1.15
        
      ),
      
      clip = "off"
      
    ) +
    
    
    theme_void() +
    
    theme(
      
      plot.margin = margin(
        
        4,
        
        4,
        
        3,
        
        4
        
      )
      
    )
  
  
  # ==========================================================
  # 糖链
  # ==========================================================
  
  glycan <- glycan_plots[[peak]]
  
  
  glycan <- glycan +
    
    theme(
      
      plot.margin = margin(
        
        0,
        
        2,
        
        0,
        
        2
        
      )
      
    )
  
  
  # ==========================================================
  # 小提琴
  # ==========================================================
  
  violin <- make_violin(
    
    peak
    
  )
  
  
  # ==========================================================
  # 组合
  # ==========================================================
  
  result <-
    
    title_plot /
    
    glycan /
    
    violin +
    
    plot_layout(
      
      heights = c(
        
        0.70,
        
        1.25,
        
        1.70
        
      )
      
    )
  
  
  return(result)
  
}


# ============================================================
# 14. 创建13个Peak
# ============================================================

P1 <- make_peak_panel(
  "Peak1"
)

P2 <- make_peak_panel(
  "Peak2"
)

P3 <- make_peak_panel(
  "Peak3"
)

P4 <- make_peak_panel(
  "Peak4"
)

P5 <- make_peak_panel(
  "Peak5"
)

P6 <- make_peak_panel(
  "Peak6"
)

P7 <- make_peak_panel(
  "Peak7"
)

P8 <- make_peak_panel(
  "Peak8"
)

P9 <- make_peak_panel(
  "Peak9"
)

P9p <- make_peak_panel(
  "Peak9p"
)

P10 <- make_peak_panel(
  "Peak10"
)

P11 <- make_peak_panel(
  "Peak11"
)

P12 <- make_peak_panel(
  "Peak12"
)


# ============================================================
# 15. 最终布局
# ============================================================

final_figure <-
  
  
  # 第一行
  (
    
    P1 |
      
      P2 |
      
      P3 |
      
      P4 |
      
      P5
    
  ) /
  
  
  # 第二行
  (
    
    P6 |
      
      P7 |
      
      P8 |
      
      P9 |
      
      P9p
    
  ) /
  
  
  # 第三行
  (
    
    P10 |
      
      P11 |
      
      P12 |
      
      plot_spacer() |
      
      plot_spacer()
    
  )


# ============================================================
# 16. 整体Figure边距
# ============================================================

final_figure <-
  
  final_figure +
  
  plot_annotation(
    
    theme = theme(
      
      plot.margin = margin(
        
        12,
        
        12,
        
        12,
        
        12
        
      )
      
    )
    
  )


# ============================================================
# 17. 显示最终Figure
# ============================================================

print(
  
  final_figure
  
)


# ============================================================
# 18. 保存PNG
# ============================================================

ggsave(
  
  filename =
    
    "STAS_Nglycan_ViolinBubble_final.png",
  
  plot =
    
    final_figure,
  
  width =
    
    15,
  
  height =
    
    13.5,
  
  units =
    
    "in",
  
  dpi =
    
    600,
  
  bg =
    
    "white",
  
  limitsize =
    
    FALSE
  
)


# ============================================================
# 19. 保存PDF
# ============================================================

ggsave(
  
  filename =
    
    "STAS_Nglycan_ViolinBubble_final.pdf",
  
  plot =
    
    final_figure,
  
  width =
    
    15,
  
  height =
    
    13.5,
  
  units =
    
    "in",
  
  device =
    
    cairo_pdf,
  
  bg =
    
    "white",
  
  limitsize =
    
    FALSE
  
)


# ============================================================
# 20. 完成提示
# ============================================================

cat(
  
  "\n",
  "============================================\n",
  "      STAS + N-glycan Figure 完成\n",
  "============================================\n",
  "\n",
  "Excel：糖型.xlsx\n",
  "\n",
  "布局：一行5个\n",
  "\n",
  "图形：\n",
  "  ✓ N-glycan结构\n",
  "  ✓ Violin plot\n",
  "  ✓ Beeswarm气泡散点\n",
  "  ✓ STAS− / STAS+\n",
  "  ✓ Wilcoxon P值\n",
  "  ✓ 独立Y轴\n",
  "  ✓ Peak完整名称\n",
  "  ✓ 糖型完整名称\n",
  "  ✓ Peak9′自动显示\n",
  "\n",
  "输出：\n",
  "  STAS_Nglycan_ViolinBubble_final.png\n",
  "  STAS_Nglycan_ViolinBubble_final.pdf\n",
  "\n",
  "分辨率：600 dpi\n",
  "\n",
  "============================================\n"
)