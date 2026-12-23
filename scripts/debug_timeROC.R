# -*- 调试真实数据下 timeROC 返回结构（day3/7d）-*-
suppressMessages({library(data.table); library(survival); library(timeROC)})
outdir <- "D:/MIMIC/EVD_results"; base <- "D:/MIMIC/mimic-iv-3.1/mimic-iv-3.1"
cohort <- fread(file.path(outdir,"cohort_evd.csv")); cm <- readRDS(file.path(outdir,"code_map.rds"))
safe_posix <- function(x){x<-as.character(x);x[!nzchar(trimws(x))]<-NA;suppressWarnings(as.POSIXct(x))}
pic <- fread(file.path(base,"hosp/procedures_icd.csv.gz")); pic[,chartdate:=as.Date(chartdate)]
evd_icd <- pic[icd_code %in% c(cm$evd9,cm$evd10),.(evd_icd_date=min(chartdate)),by=.(subject_id,hadm_id)]
vps_n <- pic[icd_code %in% c("0234",cm$vps10_narrow),.(vps_n_date=min(chartdate)),by=.(subject_id,hadm_id)]
cohort <- merge(cohort,evd_icd,by=c("subject_id","hadm_id"),all.x=TRUE)
cohort <- merge(cohort,vps_n,by=c("subject_id","hadm_id"),all.x=TRUE)
cohort[,evd_start:=safe_posix(evd_start)]
cohort[,evd_icd_time:={t<-as.POSIXct(rep(NA_real_,.N),origin="1970-01-01");i<-!is.na(evd_icd_date);t[i]<-as.POSIXct(paste(evd_icd_date[i],"12:00:00"));t}]
cohort[,evd_time0:=as.POSIXct(fifelse(!is.na(evd_start),evd_start,evd_icd_time),origin="1970-01-01")]
cohort[,`:=`(deathtime=safe_posix(deathtime))]
cohort[,`:=`(vps_day=as.numeric(vps_n_date-as.Date(evd_time0)),death_day=as.numeric(difftime(deathtime,evd_time0,units="days")),disch_day=as.numeric(difftime(safe_posix(dischtime),evd_time0,units="days")))]
ile <- fread(file.path(outdir,"immune_labevents.csv")); ile[,charttime:=as.POSIXct(charttime)]
items <- c(neut=51256,lymph=51244,mono=51254,aneut=52075,alymph=51133)
getlast <- function(it,nm,rs,cut){z<-ile[itemid==it&!is.na(valuenum)];z<-merge(z,data.table(hadm_id=rs$hadm_id,cut=cut),by="hadm_id");z<-z[charttime<=cut][order(charttime),.(v=valuenum[.N]),by=hadm_id];setnames(z,"v",nm);z}
s<-3; w<-7
rs <- cohort[(is.na(vps_day)|vps_day>s)&(is.na(death_day)|death_day>s)&disch_day>s]
cut <- rs$evd_time0+s*86400
imm <- data.table(subject_id=rs$subject_id,hadm_id=rs$hadm_id)
for(n in names(items)) imm<-merge(imm,getlast(items[[n]],n,rs,cut),by="hadm_id",all.x=TRUE)
imm[,`:=`(NLR=neut/lymph,NLR_abs=aneut/alymph)]
d<-merge(rs,imm,by=c("subject_id","hadm_id"))
dd<-copy(d)
dd[,event:=fifelse(!is.na(vps_day)&vps_day<=s+w,1L,fifelse(!is.na(death_day)&death_day<=s+w,2L,0L))]
dd[,fu:=pmin(fifelse(event==1,vps_day,fifelse(event==2,death_day,s+w))-s,w)]
cc<-dd[complete.cases(dd[,.(NLR,anchor_age,has_treat)])]
fit<-coxph(Surv(fu,event==1)~anchor_age+has_treat,data=cc,ties="efron"); mk<-predict(fit,cc)
cat("普通 coxph marker 是否含 Inf/NaN:", any(is.infinite(mk)), any(is.na(mk)), "\n")
# Firth 惩罚 marker（避免分离产生 Inf）
suppressMessages(library(coxphf))
ff <- coxphf(Surv(fu,event==1)~anchor_age+has_treat, data=cc)
mk_f <- as.numeric(predict(ff, cc))
cat("Firth marker 是否含 Inf/NaN:", any(is.infinite(mk_f)), any(is.na(mk_f)), "\n")

try_auc <- function(marker, wt, iidflag){
  r <- timeROC(cc$fu, cc$event, marker=marker, cause=1, weighting=wt,
               times=w, ROC=TRUE, iid=iidflag)
  as.numeric(r$AUC_1[length(r$AUC_1)])
}
cat("\n=== 方案对比（day3/7d, n=", nrow(cc), ", events=", sum(cc$event==1), ")===\n")
for (iidflag in c(FALSE, TRUE))
  for (wt in c("marginal","aalen","cox")){
    val <- tryCatch(try_auc(mk, wt, iidflag), error=function(e) paste("ERR", e$message))
    valf <- tryCatch(try_auc(mk_f, wt, iidflag), error=function(e) paste("ERR", e$message))
    cat(sprintf("iid=%-5s weight=%-8s 普通coxph=%s  Firth=%s\n",
                iidflag, wt, val, valf))
  }
