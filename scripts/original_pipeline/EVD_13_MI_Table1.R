# ============================================================
# EVD 研究 13：多重插补（MI）+ 基线特征表 Table 1
#  - 口径与 EVD_04 完全一致（窄口径 VPS、landmark、竞争风险）
#  - mice(m=20, PMM) 插补 NLR/MLR，重算 landmark AUC 并 pool Cox 系数
#  - tableone 生成 Table 1（按窄口径分流分组）
# 运行：Rscript EVD_13_MI_Table1.R
# ============================================================
suppressMessages({
  library(data.table); library(survival); library(pROC)
  library(mice); library(tableone)
})
base <- "D:/MIMIC/mimic-iv-3.1/mimic-iv-3.1"
outdir <- "D:/MIMIC/EVD_results"
cohort <- fread(file.path(outdir,"cohort_evd.csv"))
# 队列存在 2 个重复 hadm_id（319 行/317 唯一 hadm），按 hadm 去重保证每条住院记录唯一
n_before <- nrow(cohort)
cohort <- unique(cohort, by="hadm_id")
cat(sprintf("cohort dedup: %d -> %d (unique hadm)\n", n_before, nrow(cohort)))
cm <- readRDS(file.path(outdir,"code_map.rds"))
safe_posix <- function(x){x<-as.character(x);x[!nzchar(trimws(x))]<-NA;suppressWarnings(as.POSIXct(x))}

# ---- 与 EVD_04 一致的时间/结局构建 ----
pic <- fread(file.path(base,"hosp/procedures_icd.csv.gz")); pic[,chartdate:=as.Date(chartdate)]
evd_icd <- pic[icd_code %in% c(cm$evd9,cm$evd10),.(evd_icd_date=min(chartdate)),by=.(subject_id,hadm_id)]
vps_n   <- pic[icd_code %in% c("0234",cm$vps10_narrow),.(vps_n_date=min(chartdate)),by=.(subject_id,hadm_id)]
cohort <- merge(cohort,evd_icd,by=c("subject_id","hadm_id"),all.x=TRUE)
cohort <- merge(cohort,vps_n,by=c("subject_id","hadm_id"),all.x=TRUE)
cohort[,evd_start:=safe_posix(evd_start)]
cohort[,evd_icd_time:={t<-as.POSIXct(rep(NA_real_,.N),origin="1970-01-01");i<-!is.na(evd_icd_date);t[i]<-as.POSIXct(paste(evd_icd_date[i],"12:00:00"));t}]
cohort[,evd_time0:=as.POSIXct(fifelse(!is.na(evd_start),evd_start,evd_icd_time),origin="1970-01-01")]
cohort[,`:=`(admittime=safe_posix(admittime),dischtime=safe_posix(dischtime),deathtime=safe_posix(deathtime))]
cohort[,`:=`(vps_day=as.numeric(vps_n_date-as.Date(evd_time0)),
             death_day=as.numeric(difftime(deathtime,evd_time0,units="days")),
             disch_day=as.numeric(difftime(dischtime,evd_time0,units="days")))]
ile <- fread(file.path(outdir,"immune_labevents.csv")); ile[,charttime:=as.POSIXct(charttime)]
pct_items <- c(neut=51256,lymph=51244,mono=51254)
getlast <- function(it,nm,rs,cut){
  z<-ile[itemid==it&!is.na(valuenum)]
  z<-merge(z,data.table(hadm_id=rs$hadm_id,cut=cut),by="hadm_id")
  z<-z[charttime<=cut][order(charttime),.(v=valuenum[.N]),by=hadm_id]
  setnames(z,"v",nm);z
}
build_dd <- function(s,w){
  rs<-cohort[(is.na(vps_day)|vps_day>s)&(is.na(death_day)|death_day>s)&disch_day>s]
  cut<-rs$evd_time0+s*86400
  imm<-data.table(subject_id=rs$subject_id,hadm_id=rs$hadm_id)
  for(n in names(pct_items)) imm<-merge(imm,getlast(pct_items[[n]],n,rs,cut),by="hadm_id",all.x=TRUE)
  imm[,`:=`(NLR=neut/lymph,MLR=mono/lymph)]
  d<-merge(rs,imm,by=c("subject_id","hadm_id"))
  d[,event:=fifelse(!is.na(vps_day)&vps_day<=s+w,1L,fifelse(!is.na(death_day)&death_day<=s+w,2L,0L))]
  d[,fu:=pmin(fifelse(event==1,vps_day,fifelse(event==2,death_day,s+w))-s,w)]
  d
}
landmarks<-c(3,7,10); horizons<-c(7,14)

# ================= PART A：Table 1 =================
pat <- fread(file.path(base,"hosp/patients.csv.gz"))[,.(subject_id,gender)]
t1 <- merge(cohort,pat,by="subject_id",all.x=TRUE)
# 代表性免疫（L3 风险集 landmark 前最近值）；按 hadm_id 合并避免重复入院扩行
d3 <- build_dd(3,7)
t1 <- merge(t1,d3[,.(hadm_id,NLR,MLR)],by="hadm_id",all.x=TRUE)
t1[,`:=`(shunt=factor(as.integer(has_vps_narrow),levels=c(0,1),labels=c("No_shunt","Shunt")),
         treat=factor(as.integer(has_treat),levels=c(0,1),labels=c("No","Yes")),
         death=factor(as.integer(hospital_expire_flag),levels=c(0,1),labels=c("Alive","Died")))]
t1[,race_simple:=fifelse(grepl("WHITE",race,ignore.case=TRUE),"White",
                  fifelse(grepl("BLACK",race,ignore.case=TRUE),"Black",
                  fifelse(grepl("ASIAN",race,ignore.case=TRUE),"Asian","Other/Unknown")))]
vars <- c("anchor_age","gender","race_simple","insurance","marital_status","treat","death","NLR","MLR")
cat_vars <- c("gender","race_simple","insurance","marital_status","treat","death")
tab <- CreateTableOne(vars=vars,strata="shunt",data=as.data.frame(t1),factorVars=cat_vars,test=TRUE)
tab_print <- print(tab,showAllLevels=TRUE,printToggle=FALSE,smd=TRUE,
                   nonnormal=c("NLR","MLR"),missing=TRUE)
fwrite(as.data.table(tab_print,keep.rownames="Characteristic"),
       file.path(outdir,"Table1_baseline.csv"))
cat("\n== Table 1 ==\n"); print(tab_print)

# ================= PART B：多重插补 MI =================
M <- 20
auc_rows <- list(); coef_rows <- list()
for(s in landmarks){ for(w in horizons){
  dd <- build_dd(s,w)
  dat <- as.data.frame(dd[,.(fu,event=factor(event),anchor_age,has_treat=factor(has_treat),NLR,MLR)])
  # 无变异的协变量移出，避免 mice/coxph 报错
  keep <- c(TRUE,TRUE,TRUE,length(unique(dat$has_treat))>1,TRUE,TRUE)
  dat <- dat[,keep,drop=FALSE]
  ini <- mice(dat,maxit=0,print=FALSE)
  meth <- ini$method; meth[] <- ""; meth[c("NLR","MLR")] <- "pmm"
  imp <- mice(dat,m=M,method=meth,maxit=10,printFlag=FALSE,seed=20261121)
  a_b<-numeric(M); a_i<-numeric(M)
  forms <- if("has_treat" %in% names(dat))
    list(b=Surv(fu,event=="1")~anchor_age+has_treat,
         i=Surv(fu,event=="1")~anchor_age+has_treat+NLR+MLR) else
    list(b=Surv(fu,event=="1")~anchor_age,
         i=Surv(fu,event=="1")~anchor_age+NLR+MLR)
  fit_i <- with(imp,expr=coxph(as.formula(paste(deparse(forms$i),collapse="")),ties="efron"))
  for(k in seq_len(M)){
    cmp <- complete(imp,k)
    fb <- coxph(forms$b,data=cmp,ties="efron"); fi <- coxph(forms$i,data=cmp,ties="efron")
    a_b[k] <- as.numeric(auc(roc(cmp$event=="1",predict(fb,cmp),quiet=TRUE)))
    a_i[k] <- as.numeric(auc(roc(cmp$event=="1",predict(fi,cmp),quiet=TRUE)))
  }
  pooled <- summary(pool(fit_i))
  auc_rows[[paste0(s,"_",w)]] <- data.table(
    landmark=s,horizon=w,risk_n=nrow(dat),
    n_missing_NLR=sum(is.na(dat$NLR)),n_missing_MLR=sum(is.na(dat$MLR)),
    MI_AUC_base_mean=mean(a_b),MI_AUC_base_min=min(a_b),MI_AUC_base_max=max(a_b),
    MI_AUC_immune_mean=mean(a_i),MI_AUC_immune_min=min(a_i),MI_AUC_immune_max=max(a_i),
    immune_gt_base=mean(a_i>a_b))
  for(v in c("NLR","MLR")){
    r <- pooled[pooled$term==v,]
    coef_rows[[paste0(s,w,v)]] <- data.table(landmark=s,horizon=w,term=v,
      estimate=r$estimate,std.error=r$std.error,df=r$df,
      p=r$p.value,lo95=r$estimate-qt(.975,r$df)*r$std.error,
      hi95=r$estimate+qt(.975,r$df)*r$std.error)
  }
  cat(sprintf("L%dH%d done: immune AUC mean %.3f (%.3f-%.3f), immune>base %.0f%%\n",
      s,w,mean(a_i),min(a_i),max(a_i),100*mean(a_i>a_b)))
}}
auc_tab <- rbindlist(auc_rows); coef_tab <- rbindlist(coef_rows)
fwrite(auc_tab,file.path(outdir,"MI_auc_summary.csv"))
fwrite(coef_tab,file.path(outdir,"MI_pooled_coef.csv"))
cat("\n== MI AUC 汇总 ==\n"); print(auc_tab)
cat("\n== MI pool Cox 系数 ==\n"); print(coef_tab)
cat("\n[完成] ->",outdir,"\n")
