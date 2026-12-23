# ============================================================
# 修复版 Figure 6：GSE36791 Hallmark 通路富集（双向，正确显示正负 NES）
# 原脚本错误：仅取 order(NES)[1:20]，只显示最负的 20 条，截断了正 NES 炎症通路
# 本脚本：显示全部 FDR<0.05 通路，按 NES 排序，正负方向均呈现，并高亮炎症通路
# 运行：Rscript replot_hallmark_fig6.R
# ============================================================
suppressMessages({library(data.table); library(ggplot2)})

fg <- fread("D:/MIMIC/GEO/GSE36791_hallmark_fgsea.csv")
fg[, pathway := sub("HALLMARK_", "", pathway)]

# 仅保留显著通路（FDR<0.05），按 NES 排序
sig <- fg[padj < 0.05][order(NES)]
infl_kw <- "TNFA|IL6|INFLAMMATORY|COMPLEMENT|IL2|INTERFERON|COAGULATION|HYPOXIA|APOPTOSIS|IL2_STAT5"
sig[, group := ifelse(grepl(infl_kw, pathway),
                      ifelse(NES > 0, "Inflammatory (up)", "Inflammatory (down)"),
                      ifelse(NES > 0, "Other up", "Other down"))]
sig[, pathway := factor(pathway, levels = pathway)]   # 按 NES 顺序固定因子

cat("显著通路数:", nrow(sig), "\n")
print(sig[, .(pathway, NES, padj, group)])

p <- ggplot(sig, aes(NES, pathway, fill = group)) +
  geom_col(width = 0.72) +
  geom_vline(xintercept = 0, linewidth = 0.4, colour = "grey20") +
  scale_fill_manual(values = c(
    "Inflammatory (up)"   = "#c0392b",
    "Other up"            = "#e8a097",
    "Inflammatory down"   = "#2471a3",
    "Other down"          = "#9fb6c9")) +
  labs(x = "Normalized enrichment score (SAH vs control)",
       y = NULL, fill = NULL) +
  theme_classic(base_size = 11) +
  theme(axis.text.y = element_text(size = 8.5, colour = "grey15"),
        axis.text.x = element_text(colour = "grey15"),
        legend.position = "bottom",
        legend.text = element_text(size = 9),
        plot.margin = margin(6, 10, 6, 6))

ggsave("D:/MIMIC/IJMS_revision_20261223/figures/Figure6_hallmark_corrected.pdf",
       p, width = 7.6, height = 7.2)
ggsave("D:/MIMIC/IJMS_revision_20261223/figures/Figure6_hallmark_corrected.png",
       p, width = 7.6, height = 7.2, dpi = 300)
cat("\n[完成] 修复版 Figure 6 已输出 PDF + PNG\n")
