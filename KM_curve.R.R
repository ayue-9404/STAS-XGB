# ============================================================
# STAS and 18-month Recurrence-Free Survival (RFS)
# Kaplan-Meier analysis
#
# RFS_time = days
# 18 months = 540 days
#
# STAS-negative = BLUE
# STAS-positive = RED
# Censoring mark = "+"
# X-axis = 0–18 months
# Show ONLY Log-rank P
# ============================================================


# ============================================================
# 1. Packages
# ============================================================

library(readxl)
library(survival)
library(survminer)
library(dplyr)
library(ggplot2)


# ============================================================
# 2. Read data
# ============================================================

COX <- read_excel("COX.xlsx")


# ============================================================
# 3. Convert variables
# ============================================================

COX <- COX %>%
  mutate(
    ID = as.numeric(ID),
    STAS = as.numeric(STAS),
    Recurrence = as.numeric(Recurrence),
    RFS_time = as.numeric(RFS_time)
  )


# ============================================================
# 4. Basic data check
# ============================================================

cat("\n================ BASIC DATA CHECK ================\n")

cat(
  "Total N = ",
  nrow(COX),
  "\n",
  sep = ""
)

cat(
  "STAS-negative N = ",
  sum(COX$STAS == 0, na.rm = TRUE),
  "\n",
  sep = ""
)

cat(
  "STAS-positive N = ",
  sum(COX$STAS == 1, na.rm = TRUE),
  "\n",
  sep = ""
)

cat(
  "Total recurrence = ",
  sum(COX$Recurrence == 1, na.rm = TRUE),
  "\n",
  sep = ""
)

cat(
  "RFS_time minimum = ",
  min(COX$RFS_time, na.rm = TRUE),
  " days\n",
  sep = ""
)

cat(
  "RFS_time maximum = ",
  max(COX$RFS_time, na.rm = TRUE),
  " days\n",
  sep = ""
)


# ============================================================
# 5. Missing value check
# ============================================================

cat("\n================ MISSING VALUES ================\n")

cat(
  "Missing ID = ",
  sum(is.na(COX$ID)),
  "\n",
  sep = ""
)

cat(
  "Missing STAS = ",
  sum(is.na(COX$STAS)),
  "\n",
  sep = ""
)

cat(
  "Missing Recurrence = ",
  sum(is.na(COX$Recurrence)),
  "\n",
  sep = ""
)

cat(
  "Missing RFS_time = ",
  sum(is.na(COX$RFS_time)),
  "\n",
  sep = ""
)


# ============================================================
# 6. Duplicate ID check
# ============================================================

cat("\n================ DUPLICATE ID CHECK ================\n")

duplicate_ID <- COX %>%
  count(ID) %>%
  filter(n > 1)

if (nrow(duplicate_ID) == 0) {
  
  cat("No duplicate ID detected.\n")
  
} else {
  
  cat("Duplicate IDs detected:\n")
  print(duplicate_ID)
  
}


# ============================================================
# 7. Define 18-month endpoint
# ============================================================
#
# 18 months = 540 days
#
# Recurrence = 1 and RFS_time <= 540
#     → Event
#
# Recurrence = 1 and RFS_time > 540
#     → Censored at 540 days
#
# Recurrence = 0 and RFS_time <= 540
#     → Censored at actual follow-up
#
# Recurrence = 0 and RFS_time > 540
#     → Censored at 540 days
#
# ============================================================

COX_18m <- COX %>%
  mutate(
    
    RFS_time_18 = pmin(
      RFS_time,
      540
    ),
    
    Event_18m = ifelse(
      Recurrence == 1 &
        RFS_time <= 540,
      1,
      0
    )
    
  )


# ============================================================
# 8. 18-month endpoint summary
# ============================================================

cat("\n================ 18-MONTH ENDPOINT ================\n")

Events_18m <- sum(
  COX_18m$Event_18m == 1,
  na.rm = TRUE
)

Censored_18m <- sum(
  COX_18m$Event_18m == 0,
  na.rm = TRUE
)

Events_after_18m <- sum(
  COX$Recurrence == 1 &
    COX$RFS_time > 540,
  na.rm = TRUE
)

cat(
  "Events within 18 months = ",
  Events_18m,
  "\n",
  sep = ""
)

cat(
  "Censored in 18-month analysis = ",
  Censored_18m,
  "\n",
  sep = ""
)

cat(
  "Recurrence after 18 months = ",
  Events_after_18m,
  "\n",
  sep = ""
)


# ============================================================
# 9. Summary by STAS
# ============================================================

cat("\n================ SUMMARY BY STAS ================\n")

summary_STAS <- COX_18m %>%
  group_by(STAS) %>%
  summarise(
    
    N = n(),
    
    Events_18m = sum(
      Event_18m == 1,
      na.rm = TRUE
    ),
    
    Censored_18m = sum(
      Event_18m == 0,
      na.rm = TRUE
    ),
    
    Recurrence_after_18m = sum(
      Recurrence == 1 &
        RFS_time > 540,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )

print(summary_STAS)


# ============================================================
# 10. Kaplan-Meier model
# ============================================================

fit <- survfit(
  
  Surv(
    RFS_time_18,
    Event_18m
  ) ~ STAS,
  
  data = COX_18m
  
)


# ============================================================
# 11. Log-rank test
# ============================================================

logrank <- survdiff(
  
  Surv(
    RFS_time_18,
    Event_18m
  ) ~ STAS,
  
  data = COX_18m
  
)

logrank_p <- 1 -
  pchisq(
    logrank$chisq,
    df = 1
  )


# ============================================================
# 12. Print Log-rank P
# ============================================================

cat("\n================ LOG-RANK TEST ================\n")

cat(
  "Log-rank P = ",
  format.pval(
    logrank_p,
    digits = 4,
    eps = 0.001
  ),
  "\n",
  sep = ""
)


# ============================================================
# 13. Create P-value text
# ============================================================

P_text <- paste0(
  "Log-rank P = ",
  format.pval(
    logrank_p,
    digits = 3,
    eps = 0.001
  )
)


# ============================================================
# 14. Kaplan-Meier plot
# ============================================================

p <- ggsurvplot(
  
  fit,
  
  data = COX_18m,
  
  
  # ----------------------------------------------------------
  # Confidence interval
  # ----------------------------------------------------------
  
  conf.int = TRUE,
  
  conf.int.alpha = 0.15,
  
  
  # ----------------------------------------------------------
  # Do NOT display default p-value
  # ----------------------------------------------------------
  
  pval = FALSE,
  
  
  # ----------------------------------------------------------
  # Risk table
  # ----------------------------------------------------------
  
  risk.table = TRUE,
  
  risk.table.height = 0.25,
  
  
  # ----------------------------------------------------------
  # Censoring
  # ----------------------------------------------------------
  
  censor = TRUE,
  
  censor.shape = 3,
  
  censor.size = 3,
  
  
  # ----------------------------------------------------------
  # Colors
  #
  # STAS-negative = blue
  # STAS-positive = red
  # ----------------------------------------------------------
  
  palette = c(
    "#377EB8",
    "#E41A1C"
  ),
  
  
  # ----------------------------------------------------------
  # Axis labels
  # ----------------------------------------------------------
  
  xlab = "Time after surgery (months)",
  
  ylab = "Recurrence-free survival",
  
  
  # ----------------------------------------------------------
  # Legend
  # ----------------------------------------------------------
  
  legend.title = "STAS",
  
  legend.labs = c(
    "STAS-negative",
    "STAS-positive"
  ),
  
  
  # ----------------------------------------------------------
  # 18 months = 540 days
  # ----------------------------------------------------------
  
  xlim = c(
    0,
    540
  ),
  
  break.time.by = 30,
  
  
  # ----------------------------------------------------------
  # Theme
  # ----------------------------------------------------------
  
  ggtheme = theme_classic(
    base_size = 14
  )
  
)


# ============================================================
# 15. X-axis: days → months
# ============================================================

p$plot <- p$plot +
  
  scale_x_continuous(
    
    limits = c(
      0,
      540
    ),
    
    breaks = seq(
      0,
      540,
      by = 30
    ),
    
    labels = 0:18,
    
    expand = c(
      0,
      0
    )
    
  )


# ============================================================
# 16. Y-axis
# ============================================================

p$plot <- p$plot +
  
  scale_y_continuous(
    
    limits = c(
      0,
      1
    ),
    
    breaks = seq(
      0,
      1,
      by = 0.1
    ),
    
    labels = function(x) {
      paste0(
        x * 100,
        "%"
      )
    }
    
  )


# ============================================================
# 17. Figure theme
# ============================================================

p$plot <- p$plot +
  
  theme(
    
    axis.title = element_text(
      size = 14,
      face = "bold"
    ),
    
    axis.text.x = element_text(
      size = 10,
      color = "black"
    ),
    
    axis.text.y = element_text(
      size = 12,
      color = "black"
    ),
    
    legend.title = element_text(
      size = 13,
      face = "bold"
    ),
    
    legend.text = element_text(
      size = 12
    ),
    
    legend.position = c(
      0.78,
      0.25
    )
    
  )


# ============================================================
# 18. Add ONLY Log-rank P
# ============================================================

p$plot <- p$plot +
  
  annotate(
    
    "text",
    
    x = 300,
    
    y = 0.92,
    
    label = P_text,
    
    hjust = 0,
    
    size = 4.2
    
  )


# ============================================================
# 19. Print final figure
# ============================================================

print(p)


# ============================================================
# 20. Save PDF
# ============================================================

ggsave(
  
  filename = "STAS_18month_RFS_KM.pdf",
  
  plot = p$plot,
  
  width = 8,
  
  height = 7,
  
  units = "in"
  
)