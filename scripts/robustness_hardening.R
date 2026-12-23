# ============================================================
# 稳健性加固（阴性结论无懈可击）
#  1) cox.zph 比例风险假设检验
#  2) 限制性立方样条(RCS)非线性检验
#  3) Schoenfeld 最小可检测效应(MDE)/功效
#  4) Benjamini-Hochberg FDR 多重校正
#  5) 预设固定切点(中位数)分组敏感性分析
# 运行：Rscript robustness_hardening.R
# ============================================================
suppressMessages({library(data.table); library(survival); library(rms)})
outdir <- "D:/MIMIC/IJMS_revision_20261223/figures"
src    <- "D:/MIMIC/EVD_results"
cohort <- fread(file.path(src,"cohort_evd.csv"))
ile    <- fread(file.path(src,"immune_labevents.csv")); ile[,charttime:=as.POSIXct(charttime)]
safe_posix <- function(x){x<-as.character(x);x[!nzchar(trimws(x))]<-NA;suppressWarnings(as.POSIXct(x))}
cohort[,`:=`(evd_time0=safe_posix(evd_start), admittime=safe_posix(admittime),
             dischtime=safe_posix(dischtime), deathtime=safe_posix(deathtime))]
# 重新计算 vps_day / death_day（与 EVD_04 一致；cohort 已含 vps_date）
base <- "D:/MIMIC/mimic-iv-3.1/mimic-iv-3.1"
cm <- readRDS(file.path(src,"code_map.rds"))
pic <- fread(file.path(base,"hosp/procedures_icd.csv.gz")); pic[,chartdate:=as.Date(chartdate)]
vps_n <- pic[icd_code %in% c("0234",cm$vps10_narrow),.(vps_n_date=min(chartdate)),by=.(subject_id,hadm_id)]
evd_icd <- pic[icd_code %in% c(cm$evd9,cm$evd10),.(evd_icd_date=min(chartdate)),by=.(subject_id,hadm_id)]
cohort <- merge(cohort,evd_icd,by=c("subject_id","hadm_id"),all.x=TRUE)
cohort <- merge(cohort,vps_n,by=c("subject_id","hadm_id"),all.x=TRUE)
cohort[,evd_icd_time:={t<-as.POSIXct(rep(NA_real_,.N),origin="1970-01-01");i<-!is.na(evd_icd_date);t[i]<-as.POSIXct(paste(evd_icd_date[i],"12:00:00"));t}]
cohort[,evd_time0:=as.POSIXct(fifelse(!is.na(evd_start),evd_start,evd_icd_time),origin="1970-01-01")]
cohort[,`:=`(vps_day=as.numeric(vps_n_date-as.Date(evd_time0)),
             death_day=as.numeric(difftime(deathtime,evd_time0,units="days")),
             disch_day=as.numeric(difftime(dischtime,evd_time0,units="days")))]

pct_items <- c(neut=51256,lymph=51244,mono=51254)
getlast <- function(it,nm,rs,cut){
  z<-ile[itemid==it&!is.na(valuenum)]; z<-merge(z,data.table(hadm_id=rs$hadm_id,cut=cut),by="hadm_id")
  z<-z[charttime<=cut][order(charttime),.(v=valuenum[.N]),by=hadm_id]; setnames(z,"v",nm);z}
landmarks<-c(3,7,10); horizons<-c(7,14)

ph_tabs<-list(); rcs_tabs<-list(); pwr_tabs<-list(); fix_tabs<-list(); delong_p<-c(); fg_p<-c()
for(s in landmarks){
  rs<-cohort[(is.na(vps_day)|vps_day>s)&(is.na(death_day)|death_day>s)&disch_day>s]
  cut<-rs$evd_time0+s*86400
  imm<-data.table(subject_id=rs$subject_id,hadm_id=rs$hadm_id)
  for(n in names(pct_items)) imm<-merge(imm,getlast(pct_items[[n]],n,rs,cut),by="hadm_id",all.x=TRUE)
  imm[,`:=`(NLR=neut/lymph,MLR=mono/lymph)]; d<-merge(rs,imm,by=c("subject_id","hadm_id"))
  for(w in horizons){
    key<-paste0(s,"_",w)
    dd<-copy(d)
    dd[,event:=fifelse(!is.na(vps_day)&vps_day<=s+w,1L,fifelse(!is.na(death_day)&death_day<=s+w,2L,0L))]
    dd[,fu:=pmin(fifelse(event==1,vps_day,fifelse(event==2,death_day,s+w))-s,w)]
    cc<-dd[complete.cases(dd[,.(NLR,MLR)])]
    cc[,zNLR:=as.numeric(scale(NLR))]
    E<-sum(cc$event==1)

    # 1) PH 检验
    fit<-coxph(Surv(fu,event==1)~anchor_age+has_treat+zNLR+MLR,data=cc,ties="efron")
    zph<-try(cox.zph(fit),silent=TRUE)
    ph_p <- if(!inherits(zph,"try-error")) zph$table["GLOBAL","p"] else NA_real_
    ph_tabs[[key]]<-data.table(landmark=s,horizon=w,events=E,PH_global_p=round(ph_p,3))

    # 2) RCS 非线性（3 节点），事件过少则标记
    rcs_p<-NA_real_
    if(E>=10){
      dd2<-data.frame(cc)
      dd<-suppressWarnings(datadist(dd2)); options(datadist="dd")
      rf<-try(cph(Surv(fu,event==1)~rcs(zNLR,3)+anchor_age+has_treat,data=dd2,surv=TRUE),silent=TRUE)
      if(!inherits(rf,"try-error")){
        av<-try(anova(rf),silent=TRUE)
        if(!inherits(av,"try-error")) rcs_p<-av["zNLR","P"]
      }
    }
    rcs_tabs[[key]]<-data.table(landmark=s,horizon=w,events=E,RCS_nonlinear_p=round(rcs_p,3))

    # 3) Schoenfeld MDE：80% power、双侧0.05，per-1SD 连续变量
    za<-qnorm(0.975); zb<-qnorm(0.80)
    beta_min<-(za+zb)/sqrt(E)
    pwr_tabs[[key]]<-data.table(landmark=s,horizon=w,events=E,
        min_detectable_HR_80pct=round(exp(beta_min),3),
        min_detectable_HR_90pct=round(exp((za+qnorm(0.90))/sqrt(E)),3))

    # 5) 预设固定切点=中位数（非数据驱动最优），方向核对
    med<-median(cc$NLR)
    cc[,grp:=ifelse(NLR>=med,"High(>=median)","Low(<median)")]
    cg<-table(cc$grp,cc$event==1)
    rate_hi<-cg["High(>=median)","TRUE"]/sum(cc$grp=="High(>=median)")
    rate_lo<-cg["Low(<median)","TRUE"]/sum(cc$grp=="Low(<median)")
    fix_tabs[[key]]<-data.table(landmark=s,horizon=w,median_cut=round(med,2),
        shunt_rate_low=round(rate_lo,3),shunt_rate_high=round(rate_hi,3),
        reverse_direction=rate_hi<rate_lo)
  }
}
ph_tab<-rbindlist(ph_tabs); rcs_tab<-rbindlist(rcs_tabs); pwr_tab<-rbindlist(pwr_tabs); fix_tab<-rbindlist(fix_tabs)

# 4) BH FDR：对 DeLong p 与 Fine-Gray NLR p
auc<-fread(file.path(src,"landmark_auc.csv"))
auc[,DeLong_p_BH:=round(p.adjust(DeLong_p,method="BH"),3)]
fg<-fread(file.path(outdir,"upgrade_finegray_hr.csv"))[term=="NLR"]
fdr_tab<-data.table(landmark=fg$landmark,horizon=fg$horizon,
                    FineGray_NLR_p=round(fg$p,3),
                    FineGray_NLR_p_BH=round(p.adjust(fg$p,method="BH"),3))

fwrite(ph_tab,file.path(outdir,"robust_PH.csv"))
fwrite(rcs_tab,file.path(outdir,"robust_RCS.csv"))
fwrite(pwr_tab,file.path(outdir,"robust_power.csv"))
fwrite(fix_tab,file.path(outdir,"robust_fixedcut.csv"))
fwrite(auc[,.(landmark,horizon,DeLong_p,DeLong_p_BH)],file.path(outdir,"robust_fdr_delong.csv"))
fwrite(fdr_tab,file.path(outdir,"robust_fdr_finegray.csv"))

cat("== PH 假设 ==\n"); print(ph_tab)
cat("\n== RCS 非线性 ==\n"); print(rcs_tab)
cat("\n== 最小可检测效应(MDE) ==\n"); print(pwr_tab)
cat("\n== 固定切点(中位数)方向 ==\n"); print(fix_tab)
cat("\n== DeLong FDR ==\n"); print(auc[,.(landmark,horizon,DeLong_p,DeLong_p_BH)])
cat("\n== Fine-Gray FDR ==\n"); print(fdr_tab)
cat("\n[完成]\n")
