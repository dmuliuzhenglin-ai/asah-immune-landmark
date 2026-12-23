# ============================================================
# 多基因集库通路富集（GSE36791）：KEGG + Reactome
#  - 复用 limma DEG 的 logFC 排名
#  - fgsea，报告 FDR<0.05 通路，画 top 双向图
# 运行：Rscript pathway_kegg_reactome.R
# ============================================================
suppressMessages({library(data.table); library(msigdbr); library(fgsea); library(ggplot2)})
resdir <- "D:/MIMIC/GEO"; outdir <- "D:/MIMIC/IJMS_revision_20261223/wgcna"
dir.create(outdir, showWarnings=FALSE, recursive=TRUE)

deg <- fread(file.path(resdir,"GSE36791_DEG.csv"))
ranks <- setNames(deg$logFC, deg$gene)

run_lib <- function(cat, sub, tag){
  m <- msigdbr(species="Homo sapiens", category=cat, subcategory=sub)
  sets <- split(m$gene_symbol, m$gs_name)
  fg <- fgsea(sets, ranks, minSize=10, maxSize=500)
  setDT(fg)
  fg <- fg[order(padj)]
  fwrite(fg[,.(pathway,ES,NES,pval,padj,size)],
         file.path(outdir, paste0("pathway_",tag,".csv")))
  sig <- fg[padj<0.05]
  cat("\n==",tag,"显著通路数:",nrow(sig),"\n")
  print(sig[order(-NES)][,.(pathway,NES,padj)])
  # top 双向图（各取显著中 NES 最正/最负，最多 25）
  top <- rbind(tail(sig[order(NES)],12), head(sig[order(NES)],12))
  top <- top[!duplicated(pathway)]
  top[,pathway:=factor(pathway, levels=pathway[order(NES)])]
  top[,dir:=ifelse(NES>0,"Up","Down")]
  p <- ggplot(top, aes(NES, pathway, fill=dir)) +
    geom_col(width=.7) +
    scale_fill_manual(values=c(Down="#3b4cc0", Up="#b40426")) +
    geom_vline(xintercept=0) +
    labs(x="Normalized enrichment score", y="", fill="") +
    theme_classic(base_size=9) +
    theme(axis.text.y=element_text(size=7))
  ggsave(file.path(outdir,paste0("pathway_",tag,"_top.pdf")), p, width=8, height=7)
  fg
}

fg_k <- run_lib("C2","CP:KEGG","kegg")
fg_r <- run_lib("C2","CP:REACTOME","reactome")
cat("\n[完成]\n")
