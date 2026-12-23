# ============================================================
# EVD 研究 03：免疫指标提取与可获得性核查（MIMIC-IV v3.1）
# 运行：Rscript EVD_03_immune_extract.R
# ============================================================
library(data.table)
base <- "D:/MIMIC/mimic-iv-3.1/mimic-iv-3.1"
outdir <- "D:/MIMIC/EVD_results"

cohort <- fread(file.path(outdir,"cohort_evd.csv"))
keep_subj <- unique(cohort$subject_id)
cat("队列 subject 数:", length(keep_subj), "\n")

# ---------- 1. 实验室字典 ----------
dlab <- fread(file.path(base,"hosp/d_labitems.csv.gz"))
cat("d_labitems 列:", paste(names(dlab),collapse=","),"\n")
kw <- "neutrophil|lymphocyte|monocyte|leukocyte|white blood|platelet|basophil|eosinophil"
hit <- dlab[grepl(kw, label, ignore.case=TRUE)]
cat("\n---- 免疫相关 labitem ----\n")
print(hit[order(itemid), .(itemid,label,fluid,category)])

# ---------- 2. 读取 labevents（仅队列、仅相关列） ----------
le <- fread(file.path(base,"hosp/labevents.csv.gz"),
            select=c("subject_id","hadm_id","itemid","charttime","valuenum"))
le <- le[subject_id %in% keep_subj & itemid %in% hit$itemid]
cat("\n队列内免疫相关 labevents 行数:", nrow(le), "\n")
le[, charttime := as.POSIXct(charttime)]

# ---------- 3. 每个项目的可获得率（按 subject） ----------
avail <- le[!is.na(valuenum), .(n_subj=uniqueN(subject_id), n_rec=.N), by=itemid]
avail <- merge(avail, dlab[,.(itemid,label)], by="itemid")
avail[, pct_subj := round(100*n_subj/length(keep_subj),1)]
setorder(avail, -n_subj)
cat("\n---- 各项目可获得率（覆盖队列百分比）----\n")
print(avail)
fwrite(avail, file.path(outdir,"immune_availability.csv"))
fwrite(le, file.path(outdir,"immune_labevents.csv"))
cat("\n[完成] 免疫原始数据已保存 ->", outdir,"\n")
