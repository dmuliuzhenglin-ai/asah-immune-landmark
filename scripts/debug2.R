# -*- 深入诊断 day3/14d 为何 AUC=NA -*-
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
cohort[,`:=`(dischtime=safe_posix(dischtime),deathtime=safe_posix(deathtime))]
cohort[,`:=`(vps_day=as.numeric(vps_n_date-as.Date(evd_time0)),death_day=as.numeric(difftime(deathtime,evd_time0,units="days")),disch_day=as.numeric(difftime(safe_posix(dischtime),evd_time0,units="days")))]
ile <- fread(file.path(outdir,"immune_labevents.csv")); ile[,charttime:=as.POSIXct(charttime)]
items <- c(neut=51256,lymph=51244,mono=51254)
getlast <- function(it,nm,rs,cut){z<-ile[itemid==it&!is.na(valuenum)];z<-merge(z,data.table(hadm_id=rs$hadm_id,cut=cut),by="hadm_id");z<-z[charttime<=cut][order(charttime),.(v=valuenum[.N]),by=hadm_id];setnames(z,"v",nm);z}
s<-3; w<-14
rs <- cohort[(is.na(vps_day)|vps_day>s)&(is.na(death_day)|death_day>s)&disch_day>s]
cut <- rs$evd_time0+s*86400
imm <- data.table(subject_id=rs$subject_id,hadm_id=rs$hadm_id)
for(n in names(items)) imm<-merge(imm,getlast(items[[n]],n,rs,cut),by="hadm_id",all.x=TRUE)
imm[,NLR:=neut/lymph]; d<-merge(rs,imm,by=c("subject_id","hadm_id"))
dd<-copy(d)
dd[,event:=fifelse(!is.na(vps_day)&vps_day<=s+w,1L,fifelse(!is.na(death_day)&death_day<=s+w,2L,0L))]
dd[,fu:=pmin(fifelse(event==1,vps_day,fifelse(event==2,death_day,s+w))-s,w)]
cc<-dd[complete.cases(dd[,.(NLR,anchor_age,has_treat)])]
cat("event table:\n"); print(table(cc$event))
cat("\nfu by event:\n"); print(cc[,.(fu_min=min(fu),fu_max=max(fu),n=.N),by=event])
cat("\nany fu<=0:", any(cc$fu<=0), " any NA fu:", any(is.na(cc$fu)), "\n")
fit<-coxph(Surv(fu,event==1)~anchor_age+has_treat,data=cc,ties="efron"); mk<-predict(fit,cc)
r<-timeROC(cc$fu,cc$event,marker=mk,cause=1,weighting="marginal",times=w-1,ROC=TRUE,iid=FALSE)
cat("\nStats:\n"); print(r$Stats)
cat("\nCumulativeIncidence:\n"); print(r$CumulativeIncidence)
cat("\nsurvProb:\n"); print(r$survProb)
cat("\nweights$IPCW.times:\n"); print(r$weights$IPCW.times)
cat("\nAUC_1:\n"); print(r$AUC_1)
