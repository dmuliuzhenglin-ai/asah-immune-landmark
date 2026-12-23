# ============================================================
# EVD 研究 02：用正确代码重建 aSAH-EVD 队列（MIMIC-IV v3.1）
# 运行：& "D:\R\R-4.4.3\bin\Rscript.exe" EVD_02_cohort.R
# ============================================================
library(data.table)

base <- "D:/MIMIC/mimic-iv-3.1/mimic-iv-3.1"
outdir <- "D:/MIMIC/EVD_results"
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)

dproc <- fread(file.path(base,"hosp/d_icd_procedures.csv.gz"))
ddiag <- fread(file.path(base,"hosp/d_icd_diagnoses.csv.gz"))

# ---------- 动态定义代码集（打印并保存，全部可溯源） ----------
# aSAH
asa9 <- "430"
asa10 <- ddiag[icd_version==10 & grepl("^I60", icd_code), icd_code]
# EVD：仅取 0096 开头（Drainage of Cerebral Ventricle，=放置/引流）
# 排除 00P6（移除）、00W6（修订），避免污染暴露
evd9 <- "0221"
evd10 <- dproc[icd_version==10 & substr(icd_code,1,4)=="0096" &
   grepl("drainage of cerebral ventricle", long_title, ignore.case=TRUE), icd_code]
evd10_b <- character(0)
# VP 分流：仅取 0016 开头且长名为 Cerebral Ventricle 的旁路（排除心脏 021L）
# 窄口径：旁路到腹膜腔（VPS）
vps10_all <- dproc[icd_version==10 & substr(icd_code,1,4)=="0016" &
   grepl("bypass cerebral ventricle", long_title, ignore.case=TRUE)]
vps10_narrow <- vps10_all[grepl("peritoneal", long_title, ignore.case=TRUE), icd_code]
vps10 <- vps10_all[, icd_code]
vps9_narrow <- "0234"
vps9_wide   <- c("0222","0231","0232","0233","0234","0235","0239")
# 动脉瘤治疗：ICD-9 为主；ICD-10 先探查颅内动脉 repair/occlusion（单独打印）
tx9 <- c("3951","3952","3972","3975","3976")
tx10_explore <- dproc[icd_version==10 &
   grepl("intracranial|cerebral artery|head and neck", long_title, ignore.case=TRUE) &
   grepl("repair|occlusion|replacement|restriction|dilation", long_title, ignore.case=TRUE)]
tx10 <- character(0)   # 待探查确认后再纳入

cat("== ICD-10 EVD 码（0096 引流）:\n"); print(dproc[icd_code %in% evd10, .(icd_code,long_title)])
cat("== ICD-10 VP 分流码（0016，共", nrow(vps10_all),"条；腹膜腔", length(vps10_narrow),"条）:\n")
print(vps10_all[grepl("peritoneal",long_title,ignore.case=TRUE), .(icd_code,long_title)])
cat("== ICD-10 颅内动脉瘤治疗候选（待确认，前30条）:\n")
print(tx10_explore[1:min(30,.N), .(icd_code,long_title)])

code_map <- list(asa9=asa9, asa10=asa10, evd9=evd9, evd10=evd10,
                 vps9_narrow=vps9_narrow, vps9_wide=vps9_wide,
                 vps10_narrow=vps10_narrow, vps10=vps10,
                 tx9=tx9, tx10=tx10)
saveRDS(code_map, file.path(outdir,"code_map.rds"))

# ---------- 读取事件表 ----------
diag <- fread(file.path(base,"hosp/diagnoses_icd.csv.gz"))
pic  <- fread(file.path(base,"hosp/procedures_icd.csv.gz"))
cat("\n== diagnoses_icd 列:", paste(names(diag),collapse=","),"\n")
cat("== procedures_icd 列:", paste(names(pic),collapse=","),"\n")

# 住院级标记
asa_hadm <- diag[icd_code %in% c(asa9, asa10), unique(hadm_id)]
evd_hadm <- pic[icd_code %in% c(evd9, code_map$evd10), unique(hadm_id)]
vps_hadm_n <- pic[icd_code %in% c(vps9_narrow, vps10_narrow), unique(hadm_id)]
vps_hadm_w <- pic[icd_code %in% c(vps9_wide, vps10), unique(hadm_id)]
tx_hadm  <- pic[icd_code %in% c(tx9, tx10), unique(hadm_id)]

# 分流/治疗的最早日期
pic[, chartdate := as.Date(chartdate)]
vps_date <- pic[hadm_id %in% vps_hadm_w, .(vps_date=min(chartdate)), by=hadm_id]
tx_date  <- pic[hadm_id %in% tx_hadm, .(tx_date=min(chartdate)), by=hadm_id]

# ---------- procedureevents 精确 EVD 时间 ----------
pe <- fread(file.path(base,"icu/procedureevents.csv.gz"))
cat("== procedureevents 列:", paste(names(pe),collapse=","),"\n")
evd_item <- c(225456, 226475, 229519, 229520)
pe_evd <- pe[itemid %in% evd_item]
cat("== procedureevents 中 EVD 事件行数:", nrow(pe_evd), "\n")
pe_evd[, `:=`(starttime=as.POSIXct(starttime), endtime=as.POSIXct(endtime))]
pe_first <- pe_evd[, .(evd_start=min(starttime)), by=.(subject_id,stay_id,hadm_id)]

# ---------- outputevents 脑室引流（确认在位） ----------
oe <- fread(file.path(base,"icu/outputevents.csv.gz"))
oe_v <- oe[itemid %in% c(226606,226607)]
cat("== outputevents 脑室引流行数:", nrow(oe_v), "\n")
oe_v[, charttime:=as.POSIXct(charttime)]
oe_range <- oe_v[, .(oe_first=min(charttime), oe_last=max(charttime)), by=.(subject_id,stay_id)]

# ---------- 成人、入院/患者信息 ----------
adm <- fread(file.path(base,"hosp/admissions.csv.gz"))
pat <- fread(file.path(base,"hosp/patients.csv.gz"))
icu <- fread(file.path(base,"icu/icustays.csv.gz"))
adm <- merge(adm, pat[,.(subject_id, anchor_age)], by="subject_id")

# ---------- 队列组装 ----------
# 合格 aSAH 住院
co <- adm[hadm_id %in% asa_hadm & anchor_age >= 18]
co[, `:=`(has_evd_icd = hadm_id %in% evd_hadm,
          has_evd_proc = hadm_id %in% pe_first$hadm_id,
          has_vps_narrow = hadm_id %in% vps_hadm_n,
          has_vps_wide = hadm_id %in% vps_hadm_w,
          has_treat = hadm_id %in% tx_hadm)]
co <- merge(co, vps_date, by="hadm_id", all.x=TRUE)
co <- merge(co, tx_date, by="hadm_id", all.x=TRUE)
co <- merge(co, pe_first, by=c("subject_id","hadm_id"), all.x=TRUE)

# 流程图计数
n_asa <- length(asa_hadm)
n_adult <- nrow(co)
n_evd_icd <- sum(co$has_evd_icd)
n_evd_proc <- sum(co$has_evd_proc)
n_evd_either <- sum(co$has_evd_icd | co$has_evd_proc)
final <- co[has_evd_icd | has_evd_proc]

cat("\n========== 队列流程图 ==========\n")
cat("aSAH 住院（430/I60*）:", n_asa, "\n")
cat("  成人(>=18):", n_adult, "\n")
cat("  有 EVD ICD 码(02.21等):", n_evd_icd, "\n")
cat("  有 EVD procedureevents:", n_evd_proc, "\n")
cat("  最终 EVD 队列（任一证据）:", n_evd_either, "\n")
cat("\n最终队列中：\n")
cat("  VP分流(窄 02.34):", sum(final$has_vps_narrow),
    sprintf("(%.1f%%)", 100*mean(final$has_vps_narrow)), "\n")
cat("  VP分流(宽 02.3x):", sum(final$has_vps_wide),
    sprintf("(%.1f%%)", 100*mean(final$has_vps_wide)), "\n")
cat("  动脉瘤治疗:", sum(final$has_treat),
    sprintf("(%.1f%%)", 100*mean(final$has_treat)), "\n")
cat("  院内死亡:", sum(final$hospital_expire_flag==1),
    sprintf("(%.1f%%)", 100*mean(final$hospital_expire_flag==1)), "\n")

fwrite(final, file.path(outdir,"cohort_evd.csv"))
flow <- data.table(step=c("aSAH住院","成人","EVD_ICD","EVD_proc","最终EVD队列"),
                   count=c(n_asa,n_adult,n_evd_icd,n_evd_proc,n_evd_either))
fwrite(flow, file.path(outdir,"flow_counts.csv"))
cat("\n[完成] 队列已保存:", nrow(final), "例 ->", outdir,"\n")
