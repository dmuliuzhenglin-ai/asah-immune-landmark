# ============================================================
# EVD 研究 01：字典表核查（MIMIC-IV v3.1）
# 目标：确认 aSAH / EVD / VP分流 / 动脉瘤治疗 的真实代码，
#       以及 chartevents/outputevents 中脑室引流相关 itemid
# 运行：Rscript EVD_01_dictionary_check.R
# ============================================================
library(data.table)

base <- "D:/MIMIC/mimic-iv-3.1/mimic-iv-3.1"
outdir <- "D:/MIMIC/EVD_results"
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)

# ---------- 1. 程序字典 d_icd_procedures ----------
proc <- fread(file.path(base, "hosp/d_icd_procedures.csv.gz"))
cat("== d_icd_procedures 行数:", nrow(proc), " 列:", paste(names(proc), collapse=","), "\n")

kw_proc <- "ventricul|ventricular|shunt|aneurysm|hydrocephal|ventriculostomy|external ventricular"
hit_proc <- proc[grepl(kw_proc, long_title, ignore.case = TRUE)]
# 同时显式定位关键 ICD-9 码
focus <- proc[icd_code %in% c("0221","0222","0231","0232","0233","0234","0239",
                              "3951","3952","3971","3972","3973","3974","3975","3976","3978","3979")]
hit_proc <- unique(rbind(hit_proc, focus))
fwrite(hit_proc, file.path(outdir, "dict_procedures_hits.csv"))
cat("\n---- 程序字典命中（ICD 码 | 版本 | 长名）----\n")
print(hit_proc[order(icd_version, icd_code)])

# ---------- 2. 诊断字典 d_icd_diagnoses ----------
diag <- fread(file.path(base, "hosp/d_icd_diagnoses.csv.gz"))
kw_diag <- "subarachnoid|aneurysm|hydrocephal"
hit_diag <- diag[grepl(kw_diag, long_title, ignore.case = TRUE)]
focus_d <- diag[icd_code %in% c("430")]
hit_diag <- unique(rbind(hit_diag, focus_d))
fwrite(hit_diag, file.path(outdir, "dict_diagnoses_hits.csv"))
cat("\n---- 诊断字典命中 ----\n")
print(hit_diag[order(icd_version, icd_code)])

# ---------- 3. ICU 项目字典 d_items ----------
items <- fread(file.path(base, "icu/d_items.csv.gz"))
cat("\n== d_items 行数:", nrow(items), " 列:", paste(names(items), collapse=","), "\n")
kw_item <- "ventricul|ventricular|evd|ventriculostomy|csf|hydrocephal|drain"
hit_item <- items[grepl(kw_item, label, ignore.case = TRUE)]
# 确认 224263 真实标签
cat("\n---- 224263 在 d_items 中的记录 ----\n")
print(items[itemid == 224263])
fwrite(hit_item, file.path(outdir, "dict_items_hits.csv"))
cat("\n---- d_items 命中（itemid | 标签 | 链接表）----\n")
print(hit_item[order(linksto, itemid)])

cat("\n[完成] 结果已写入 ", outdir, "\n", sep="")
