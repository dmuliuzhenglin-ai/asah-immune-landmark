# ============================================================
# EVD 研究 04（修订）：landmark 主分析
#  - 窄口径 VPS（0234/腹膜腔）；竞争风险=死亡
#  - pROC 窗口 AUC + DeLong 基础vs免疫；Firth coxphf 处理分离
#  - cuminc 竞争风险 CIF
# 运行：Rscript EVD_04_landmark.R
# ============================================================
library(data.table); library(survival); library(cmprsk)
library(pROC); library(coxphf)
base <- "D:/MIMIC/mimic-iv-3.1/mimic-iv-3.1"
outdir <- "D:/MIMIC/EVD_results"
cohort <- fread(file.path(outdir,"cohort_evd.csv"))
cm <- readRDS(file.path(outdir,"code_map.rds"))
safe_posix <- function(x){x<-as.character(x);x[!nzchar(trimws(x))]<-NA;suppressWarnings(as.POSIXct(x))}

# ---- EVD time0 + 窄口径 VPS ----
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

# ---- 免疫：landmark 前最近一次 ----
ile <- fread(file.path(outdir,"immune_labevents.csv")); ile[,charttime:=as.POSIXct(charttime)]
pct_items <- c(neut=51256,lymph=51244,mono=51254)
abs_items <- c(aneut=52075,alymph=51133,plt=51265)
getlast <- function(it,nm,rs,cut){
  z<-ile[itemid==it&!is.na(valuenum)]
  z<-merge(z,data.table(hadm_id=rs$hadm_id,cut=cut),by="hadm_id")
  z<-z[charttime<=cut][order(charttime),.(v=valuenum[.N]),by=hadm_id]
  setnames(z,"v",nm);z
}

landmarks<-c(3,7,10); horizons<-c(7,14)
res<-list(); risks<-list(); cif_tabs<-list()
for(s in landmarks){
  rs<-cohort[(is.na(vps_day)|vps_day>s)&(is.na(death_day)|death_day>s)&disch_day>s]
  cut<-rs$evd_time0+s*86400
  imm<-data.table(subject_id=rs$subject_id,hadm_id=rs$hadm_id)
  for(n in names(pct_items)) imm<-merge(imm,getlast(pct_items[[n]],n,rs,cut),by="hadm_id",all.x=TRUE)
  for(n in names(abs_items)) imm<-merge(imm,getlast(abs_items[[n]],n,rs,cut),by="hadm_id",all.x=TRUE)
  imm[,`:=`(NLR=neut/lymph,MLR=mono/lymph,PLR=plt/lymph,SII=plt*aneut/alymph)]
  d<-merge(rs,imm,by=c("subject_id","hadm_id"))
  for(w in horizons){
    dd<-copy(d)
    dd[,event:=fifelse(!is.na(vps_day)&vps_day<=s+w,1L,fifelse(!is.na(death_day)&death_day<=s+w,2L,0L))]
    dd[,fu:=pmin(fifelse(event==1,vps_day,fifelse(event==2,death_day,s+w))-s,w)]
    risks[[paste0(s,"_",w)]]<-data.table(landmark=s,horizon=w,risk_n=nrow(dd),
        shunt=sum(dd$event==1),death=sum(dd$event==2),censor=sum(dd$event==0))
    # 完整case：主模型用高覆盖 NLR/MLR（百分比分类，94.3%），SII 作补充
    cc<-dd[complete.cases(dd[,.(NLR,MLR)])]
    # 线性预测（普通 coxph，允许分离用于排序）
    fb<-coxph(Surv(fu,event==1)~anchor_age+has_treat,data=cc,ties="efron")
    fi<-coxph(Surv(fu,event==1)~anchor_age+has_treat+NLR+MLR,data=cc,ties="efron")
    mb<-predict(fb,cc); mi<-predict(fi,cc)
    rb<-roc(cc$event==1,mb,quiet=TRUE); ri<-roc(cc$event==1,mi,quiet=TRUE)
    dl<-roc.test(rb,ri,method="delong",quiet=TRUE)
    # SII 补充模型（仅在 SII 可获得的子集）
    cc2<-dd[complete.cases(dd[,.(SII)])]
    fs2<-if(nrow(cc2)>0) coxph(Surv(fu,event==1)~anchor_age+has_treat+SII,data=cc2,ties="efron") else NULL
    auc_sii<-if(!is.null(fs2)) as.numeric(auc(roc(cc2$event==1,predict(fs2,cc2),quiet=TRUE))) else NA_real_
    # Firth 稳健 HR（主免疫模型）
    ff<-coxphf(Surv(fu,event==1)~anchor_age+has_treat+NLR+MLR,data=cc)
    res[[paste0(s,"_",w)]]<-data.table(landmark=s,horizon=w,complete_n=nrow(cc),
        AUC_base=as.numeric(auc(rb)),AUC_immune=as.numeric(auc(ri)),
        AUC_SII_subset=auc_sii,DeLong_p=dl$p.value)
    # 竞争风险 CIF
    ci<-cuminc(dd$fu,dd$event)
    cif_tabs[[paste0(s,"_",w)]]<-data.table(landmark=s,horizon=w,
        CIF_shunt=timepoints(ci,w)$est[1],CIF_death=timepoints(ci,w)$est[2])
  }
}
res_tab<-rbindlist(res); risk_tab<-rbindlist(risks); cif_tab<-rbindlist(cif_tabs)
cat("\n== 风险集/事件 ==\n"); print(risk_tab)
cat("\n== AUC（基础 vs 免疫，DeLong）==\n"); print(res_tab)
cat("\n== 竞争风险 CIF（窗口末）==\n"); print(cif_tab)
fwrite(res_tab,file.path(outdir,"landmark_auc.csv"))
fwrite(risk_tab,file.path(outdir,"landmark_risksets.csv"))
fwrite(cif_tab,file.path(outdir,"landmark_cif.csv"))
cat("\n[完成] ->",outdir,"\n")
