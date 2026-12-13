# ============================================================
# N-glycan cartoon
# Peak1–Peak12
# ============================================================

# ============================================================
# 0. 安装/加载需要的包
# ============================================================

# 如果没有安装，请先运行：
# install.packages(c("ggplot2", "patchwork"))

library(ggplot2)
library(patchwork)


# ============================================================
# 1. 定义 SNFG 风格颜色
# ============================================================

glycan_colors <- list(
  
  # GlcNAc：蓝色
  GlcNAc = "#4C78A8",
  
  # Man：绿色
  Man = "#59A14F",
  
  # Gal：黄色
  Gal = "#F2CF5B",
  
  # Fuc：红色
  Fuc = "#E15759"
)


# ============================================================
# 2. 绘制单个糖残基
# ============================================================

draw_residue <- function(
    p,
    type,
    x,
    y,
    size = 5
) {
  
  # ----------------------------
  # GlcNAc：蓝色方形
  # ----------------------------
  
  if (type == "GlcNAc") {
    
    p <- p +
      geom_point(
        data = data.frame(
          x = x,
          y = y
        ),
        aes(x = x, y = y),
        shape = 22,
        size = size,
        fill = glycan_colors$GlcNAc,
        color = "black",
        stroke = 0.6
      )
  }
  
  
  # ----------------------------
  # Man：绿色圆形
  # ----------------------------
  
  if (type == "Man") {
    
    p <- p +
      geom_point(
        data = data.frame(
          x = x,
          y = y
        ),
        aes(x = x, y = y),
        shape = 21,
        size = size,
        fill = glycan_colors$Man,
        color = "black",
        stroke = 0.6
      )
  }
  
  
  # ----------------------------
  # Gal：黄色圆形
  # ----------------------------
  
  if (type == "Gal") {
    
    p <- p +
      geom_point(
        data = data.frame(
          x = x,
          y = y
        ),
        aes(x = x, y = y),
        shape = 21,
        size = size,
        fill = glycan_colors$Gal,
        color = "black",
        stroke = 0.6
      )
  }
  
  
  # ----------------------------
  # Fuc：红色三角形
  # ----------------------------
  
  if (type == "Fuc") {
    
    p <- p +
      geom_point(
        data = data.frame(
          x = x,
          y = y
        ),
        aes(x = x, y = y),
        shape = 24,
        size = size,
        fill = glycan_colors$Fuc,
        color = "black",
        stroke = 0.6
      )
  }
  
  
  return(p)
}


# ============================================================
# 3. 绘制糖残基之间的连接线
# ============================================================

draw_bond <- function(
    p,
    x1,
    y1,
    x2,
    y2
) {
  
  p +
    geom_segment(
      aes(
        x = x1,
        y = y1,
        xend = x2,
        yend = y2
      ),
      linewidth = 0.7,
      color = "black"
    )
}


# ============================================================
# 4. 创建基础 N-glycan 核心结构
# ============================================================

create_base <- function() {
  
  p <- ggplot()
  
  
  # ==========================================================
  # Core GlcNAc → GlcNAc
  # ==========================================================
  
  p <- p +
    
    geom_segment(
      aes(
        x = 0,
        y = 0,
        xend = 0,
        yend = 1
      ),
      linewidth = 0.7
    )
  
  
  # ==========================================================
  # Core Man 分支
  # ==========================================================
  
  p <- p +
    
    geom_segment(
      aes(
        x = 0,
        y = 1,
        xend = -0.8,
        yend = 2
      ),
      linewidth = 0.7
    ) +
    
    geom_segment(
      aes(
        x = 0,
        y = 1,
        xend = 0.8,
        yend = 2
      ),
      linewidth = 0.7
    )
  
  
  # ==========================================================
  # 两个核心 GlcNAc
  # ==========================================================
  
  p <- p +
    
    geom_point(
      aes(x = 0, y = 0),
      shape = 22,
      size = 5,
      fill = glycan_colors$GlcNAc,
      color = "black",
      stroke = 0.6
    ) +
    
    geom_point(
      aes(x = 0, y = 1),
      shape = 22,
      size = 5,
      fill = glycan_colors$GlcNAc,
      color = "black",
      stroke = 0.6
    )
  
  
  # ==========================================================
  # Core Man
  # ==========================================================
  
  p <- p +
    
    geom_point(
      aes(x = 0, y = 2),
      shape = 21,
      size = 5,
      fill = glycan_colors$Man,
      color = "black",
      stroke = 0.6
    )
  
  
  # ==========================================================
  # 左右 Man
  # ==========================================================
  
  p <- p +
    
    geom_point(
      aes(x = -0.8, y = 2),
      shape = 21,
      size = 5,
      fill = glycan_colors$Man,
      color = "black",
      stroke = 0.6
    ) +
    
    geom_point(
      aes(x = 0.8, y = 2),
      shape = 21,
      size = 5,
      fill = glycan_colors$Man,
      color = "black",
      stroke = 0.6
    )
  
  
  return(p)
}


# ============================================================
# 5. 创建不同 N-glycan 结构
# ============================================================

create_glycan <- function(
    
  antenna = 2,
  
  gal = 0,
  
  core_fuc = FALSE,
  
  branch_fuc = FALSE,
  
  bisecting = FALSE,
  
  peak = ""
  
) {
  
  
  # ==========================================================
  # 基础骨架
  # ==========================================================
  
  p <- create_base()
  
  
  # ==========================================================
  # 左右天线
  # ==========================================================
  
  p <- p +
    
    # 左侧连接
    geom_segment(
      aes(
        x = -0.8,
        y = 2,
        xend = -1.5,
        yend = 3
      ),
      linewidth = 0.7
    ) +
    
    # 右侧连接
    geom_segment(
      aes(
        x = 0.8,
        y = 2,
        xend = 1.5,
        yend = 3
      ),
      linewidth = 0.7
    )
  
  
  # ==========================================================
  # 左侧 GlcNAc
  # ==========================================================
  
  p <- draw_residue(
    p,
    type = "GlcNAc",
    x = -1.5,
    y = 3
  )
  
  
  # ==========================================================
  # 右侧 GlcNAc
  # ==========================================================
  
  p <- draw_residue(
    p,
    type = "GlcNAc",
    x = 1.5,
    y = 3
  )
  
  
  # ==========================================================
  # Gal 1
  # ==========================================================
  
  if (gal >= 1) {
    
    p <- p +
      
      geom_segment(
        aes(
          x = -1.5,
          y = 3,
          xend = -1.5,
          yend = 4
        ),
        linewidth = 0.7
      )
    
    
    p <- draw_residue(
      p,
      type = "Gal",
      x = -1.5,
      y = 4
    )
  }
  
  
  # ==========================================================
  # Gal 2
  # ==========================================================
  
  if (gal >= 2) {
    
    p <- p +
      
      geom_segment(
        aes(
          x = 1.5,
          y = 3,
          xend = 1.5,
          yend = 4
        ),
        linewidth = 0.7
      )
    
    
    p <- draw_residue(
      p,
      type = "Gal",
      x = 1.5,
      y = 4
    )
  }
  
  
  # ==========================================================
  # 第三天线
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
        linewidth = 0.7
      )
    
    
    p <- draw_residue(
      p,
      type = "GlcNAc",
      x = 0,
      y = 3
    )
    
    
    p <- p +
      
      geom_segment(
        aes(
          x = 0,
          y = 3,
          xend = 0,
          yend = 4
        ),
        linewidth = 0.7
      )
    
    
    p <- draw_residue(
      p,
      type = "Gal",
      x = 0,
      y = 4
    )
  }
  
  
  # ==========================================================
  # 第四天线
  # ==========================================================
  
  if (antenna >= 4) {
    
    p <- p +
      
      geom_segment(
        aes(
          x = -0.4,
          y = 2,
          xend = -2.2,
          yend = 3
        ),
        linewidth = 0.7
      )
    
    
    p <- draw_residue(
      p,
      type = "GlcNAc",
      x = -2.2,
      y = 3
    )
    
    
    p <- p +
      
      geom_segment(
        aes(
          x = -2.2,
          y = 3,
          xend = -2.2,
          yend = 4
        ),
        linewidth = 0.7
      )
    
    
    p <- draw_residue(
      p,
      type = "Gal",
      x = -2.2,
      y = 4
    )
  }
  
  
  # ==========================================================
  # 核心 Fucose
  # ==========================================================
  
  if (core_fuc) {
    
    p <- p +
      
      geom_segment(
        aes(
          x = 0,
          y = 0.2,
          xend = -0.8,
          yend = -0.6
        ),
        linewidth = 0.7
      )
    
    
    p <- draw_residue(
      p,
      type = "Fuc",
      x = -0.8,
      y = -0.6,
      size = 4.5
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
        linewidth = 0.7
      )
    
    
    p <- draw_residue(
      p,
      type = "GlcNAc",
      x = 0,
      y = 2.9
    )
  }
  
  
  # ==========================================================
  # Branch α1-3 Fucose
  # ==========================================================
  
  if (branch_fuc) {
    
    p <- p +
      
      geom_segment(
        aes(
          x = 1.5,
          y = 3,
          xend = 2.3,
          yend = 3.8
        ),
        linewidth = 0.7
      )
    
    
    p <- draw_residue(
      p,
      type = "Fuc",
      x = 2.3,
      y = 3.8,
      size = 4.5
    )
  }
  
  
  # ==========================================================
  # Peak 名称
  # ==========================================================
  
  p <- p +
    
    annotate(
      "text",
      x = 0,
      y = 5.0,
      label = peak,
      fontface = "bold",
      size = 4.5,
      family = "Arial"
    )
  
  
  # ==========================================================
  # 坐标及主题
  # ==========================================================
  
  p <- p +
    
    coord_fixed(
      xlim = c(-3.2, 3.2),
      ylim = c(-1.2, 5.4),
      clip = "off"
    ) +
    
    theme_void() +
    
    theme(
      plot.margin = margin(
        10,
        10,
        10,
        10
      )
    )
  
  
  return(p)
}


# ============================================================
# 6. 生成 Peak1
# FA2G0
# 双天线 + 核心 Fuc + 0 Gal
# ============================================================

Peak1 <- create_glycan(
  
  antenna = 2,
  
  gal = 0,
  
  core_fuc = TRUE,
  
  peak = "Peak1\nFA2G0"
)


# ============================================================
# 7. 生成 Peak2
# FBA2G0
# 双天线 + 核心 Fuc + bisecting GlcNAc
# ============================================================

Peak2 <- create_glycan(
  
  antenna = 2,
  
  gal = 0,
  
  core_fuc = TRUE,
  
  bisecting = TRUE,
  
  peak = "Peak2\nFBA2G0"
)


# ============================================================
# 8. Peak3/4
# FA2G1
# 双天线 + 核心 Fuc + 1 Gal
# ============================================================

Peak3 <- create_glycan(
  
  antenna = 2,
  
  gal = 1,
  
  core_fuc = TRUE,
  
  peak = "Peak3/4\nFA2G1"
)


# ============================================================
# 9. Peak5
# A2G2
# 双天线 + 2 Gal + 无 Fuc
# ============================================================

Peak5 <- create_glycan(
  
  antenna = 2,
  
  gal = 2,
  
  core_fuc = FALSE,
  
  peak = "Peak5\nA2G2"
)


# ============================================================
# 10. Peak6
# FA2G2
# 双天线 + 核心 Fuc + 2 Gal
# ============================================================

Peak6 <- create_glycan(
  
  antenna = 2,
  
  gal = 2,
  
  core_fuc = TRUE,
  
  peak = "Peak6\nFA2G2"
)


# ============================================================
# 11. Peak7
# FBA2G2
# 双天线 + 核心 Fuc + bisecting GlcNAc + 2 Gal
# ============================================================

Peak7 <- create_glycan(
  
  antenna = 2,
  
  gal = 2,
  
  core_fuc = TRUE,
  
  bisecting = TRUE,
  
  peak = "Peak7\nFBA2G2"
)


# ============================================================
# 12. Peak8
# A3G3
# 三天线 + 3 Gal + 无 Fuc
# ============================================================

Peak8 <- create_glycan(
  
  antenna = 3,
  
  gal = 3,
  
  core_fuc = FALSE,
  
  peak = "Peak8\nA3G3"
)


# ============================================================
# 13. Peak9
# A3G3F(α1-3)
# 三天线 + 3 Gal + 分支 α1-3 Fuc
# ============================================================

Peak9 <- create_glycan(
  
  antenna = 3,
  
  gal = 3,
  
  core_fuc = FALSE,
  
  branch_fuc = TRUE,
  
  peak = "Peak9\nA3G3F(α1-3)"
)


# ============================================================
# 14. Peak9'
# FA3G3
# 三天线 + 核心 Fuc + 3 Gal
# ============================================================

Peak9p <- create_glycan(
  
  antenna = 3,
  
  gal = 3,
  
  core_fuc = TRUE,
  
  peak = "Peak9'\nFA3G3"
)


# ============================================================
# 15. Peak10
# FA3G3F(α1-3)
# 三天线 + 核心 Fuc + 分支 α1-3 Fuc + 3 Gal
# ============================================================

Peak10 <- create_glycan(
  
  antenna = 3,
  
  gal = 3,
  
  core_fuc = TRUE,
  
  branch_fuc = TRUE,
  
  peak = "Peak10\nFA3G3F(α1-3)"
)


# ============================================================
# 16. Peak11
# A4G4
# 四天线 + 4 Gal + 无 Fuc
# ============================================================

Peak11 <- create_glycan(
  
  antenna = 4,
  
  gal = 4,
  
  core_fuc = FALSE,
  
  peak = "Peak11\nA4G4"
)


# ============================================================
# 17. Peak12
# A4G4F(α1-3)
# 四天线 + 4 Gal + 分支 α1-3 Fuc
# ============================================================

Peak12 <- create_glycan(
  
  antenna = 4,
  
  gal = 4,
  
  core_fuc = FALSE,
  
  branch_fuc = TRUE,
  
  peak = "Peak12\nA4G4F(α1-3)"
)


# ============================================================
# 18. 单独查看
# ============================================================

print(Peak1)

print(Peak2)

print(Peak3)

print(Peak5)

print(Peak6)

print(Peak7)

print(Peak8)

print(Peak9)

print(Peak9p)

print(Peak10)

print(Peak11)

print(Peak12)


# ============================================================
# 19. 创建 12 个 Peak 总图
# ============================================================

glycan_panel <-
  
  (Peak1 | Peak2 | Peak3 | Peak5) /
  
  (Peak6 | Peak7 | Peak8 | Peak9) /
  
  (Peak9p | Peak10 | Peak11 | Peak12)


# ============================================================
# 20. 显示总图
# ============================================================

print(glycan_panel)


# ============================================================
# 21. 保存总图 PNG
# ============================================================

ggsave(
  
  filename = "N_glycan_Peak1_Peak12.png",
  
  plot = glycan_panel,
  
  width = 12,
  
  height = 12,
  
  units = "in",
  
  dpi = 600,
  
  bg = "white"
)


# ============================================================
# 22. 保存总图 PDF
# ============================================================

ggsave(
  
  filename = "N_glycan_Peak1_Peak12.pdf",
  
  plot = glycan_panel,
  
  width = 12,
  
  height = 12,
  
  units = "in",
  
  device = cairo_pdf,
  
  bg = "white"
)


# ============================================================
# 23. 分别保存每个 Peak
# ============================================================

peak_list <- list(
  
  Peak1 = Peak1,
  
  Peak2 = Peak2,
  
  Peak3_4 = Peak3,
  
  Peak5 = Peak5,
  
  Peak6 = Peak6,
  
  Peak7 = Peak7,
  
  Peak8 = Peak8,
  
  Peak9 = Peak9,
  
  Peak9p = Peak9p,
  
  Peak10 = Peak10,
  
  Peak11 = Peak11,
  
  Peak12 = Peak12
)


# ============================================================
# 24. 自动批量保存
# ============================================================

for (nm in names(peak_list)) {
  
  ggsave(
    
    filename = paste0(
      nm,
      "_glycan.png"
    ),
    
    plot = peak_list[[nm]],
    
    width = 3,
    
    height = 4,
    
    units = "in",
    
    dpi = 600,
    
    bg = "white"
  )
}


# ============================================================
# 25. 完成提示
# ============================================================

cat(
  "\n========================================\n",
  "糖链结构图绘制完成！\n",
  "========================================\n\n",
  "生成文件：\n",
  "1. N_glycan_Peak1_Peak12.png\n",
  "2. N_glycan_Peak1_Peak12.pdf\n",
  "3. Peak1_glycan.png\n",
  "4. Peak2_glycan.png\n",
  "5. Peak3_4_glycan.png\n",
  "6. Peak5_glycan.png\n",
  "7. Peak6_glycan.png\n",
  "8. Peak7_glycan.png\n",
  "9. Peak8_glycan.png\n",
  "10. Peak9_glycan.png\n",
  "11. Peak9p_glycan.png\n",
  "12. Peak10_glycan.png\n",
  "13. Peak11_glycan.png\n",
  "14. Peak12_glycan.png\n\n",
  "========================================\n"
)