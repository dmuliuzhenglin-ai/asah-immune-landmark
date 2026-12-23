# ============================================================
# EVD 研究 10：补充分析
#  - cause-specific HR + Fine-Gray 亚分布 HR（NLR/MLR，per 1-SD）
#  - bootstrap 内部验证：免疫模型 AUC 95%CI
#  - NLR 最佳截断（Youden）与高/低组竞争风险 CIF
# 风险集与 EVD_04/08 完全一致
# 运行：Rscript EVD_10_supplementary.R
# ============================================================
library(data.table); library(survival); library(cmprsk); library(pROC); library(ggplot2)
base <- "D:/MIMIC/mimic-iv-3.1/mimic-iv-3.1"; outdir <- "D:/MIMIC/EVD_results"
cohort <- fread(file.path(outdir,"cohort_evd.csv")); cm <- readRDS(file.path(outdir,"code_map.rds"))
safe_posix <- function(x){x<-as.character(x);x[!nzchar(trimws(x))]<-NA;suppressWarnings(as.POSIXct(x))}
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
  z<-ile[itemid==it&!is.na(valuenum)]; z<-merge(z,data.table(hadm_id=rs$hadm_id,cut=cut),by="hadm_id")
  z<-z[charttime<=cut][order(charttime),.(v=valuenum[.N]),by=hadm_id]; setnames(z,"v",nm);z}
set.seed(20261121); B<-200
landmarks<-c(3,7,10); horizons<-c(7,14); hr_tabs<-list(); ci_tabs<-list(); cutstore<-list()
for(s in landmarks){
  rs<-cohort[(is.na(vps_day)|vps_day>s)&(is.na(death_day)|death_day>s)&disch_day>s]
  cut<-rs$evd_time0+s*86400
  imm<-data.table(subject_id=rs$subject_id,hadm_id=rs$hadm_id)
  for(n in names(pct_items)) imm<-merge(imm,getlast(pct_items[[n]],n,rs,cut),by="hadm_id",all.x=TRUE)
  imm[,`:=`(NLR=neut/lymph,MLR=mono/lymph)]; d<-merge(rs,imm,by=c("subject_id","hadm_id"))
  for(w in horizons){
    dd<-copy(d)
    dd[,event:=fifelse(!is.na(vps_day)&vps_day<=s+w,1L,fifelse(!is.na(death_day)&death_day<=s+w,2L,0L))]
    dd[,fu:=pmin(fifelse(event==1,vps_day,fifelse(event==2,death_day,s+w))-s,w)]
    cc<-dd[complete.cases(dd[,.(NLR,MLR)])]
    # 标准化连续免疫变量（per 1-SD）
    cc[,`:=`(zNLR=as.numeric(scale(NLR)),zMLR=as.numeric(scale(MLR)))]
    # cause-specific Cox（死亡/删失按删失处理）
    cs<-coxph(Surv(fu,event==1)~anchor_age+has_treat+zNLR+zMLR,data=cc,ties="efron")
    # Fine-Gray 亚分布（竞争=死亡）
    X<-as.matrix(cc[,.(anchor_age,has_treat,zNLR,zMLR)])
    fg<-crr(cc$fu,cc$event,cov1=X,failcode=1,cencode=0)
    ghr<-summary(fg)$coef
    hr_tabs[[paste0(s,"_",w)]]<-rbindlist(lapply(c("zNLR","zMLR"),function(v){
      ci<-confint(cs)[v,]; data.table(landmark=s,horizon=w,var=v,
        HR_cause=unname(exp(coef(cs)[v])),CS_lower=exp(ci[1]),CS_upper=exp(ci[2]),
        HR_FineGray=unname(exp(ghr[v,"exp(coef)"])),
        FG_lower=ghr[v,"exp(coef)"]/exp(1.96*ghr[v,"se(coef)"]),
        FG_upper=ghr[v,"exp(coef)"]*exp(1.96*ghr[v,"se(coef)"]))}))
    # bootstrap 免疫模型 AUC 95%CI
    aucb<-numeric(B)
    for(b in seq_len(B)){
      ix<-sample(seq_len(nrow(cc)),replace=TRUE)
      if(length(unique(cc$event[ix]==1))<2){aucb[b]<-NA;next}
      f<-try(coxph(Surv(fu,event==1)~anchor_age+has_treat+zNLR+zMLR,data=cc[ix],ties="efron"),silent=TRUE)
      if(inherits(f,"try-error")){aucb[b]<-NA;next}
      aucb[b]<-as.numeric(auc(roc(cc$event[ix]==1,predict(f,cc[ix]),quiet=TRUE)))
    }
    aucb<-aucb[!is.na(aucb)]
    ci_tabs[[paste0(s,"_",w)]]<-data.table(landmark=s,horizon=w,n=nrow(cc),
      AUC_immune=mean(aucb),CI_lower=quantile(aucb,.025),CI_upper=quantile(aucb,.975))
    # NLR 最佳截断（Youden，二元分流）
    rr<-roc(cc$event==1,cc$NLR,quiet=TRUE); co<-coords(rr,"best",best.method="youden",ret="threshold",quiet=TRUE)
    cutstore[[paste0(s,"_",w)]]<-data.table(landmark=s,horizon=w,NLR_cut=as.numeric(co$threshold[1]))
  }
}
hr_tab<-rbindlist(hr_tabs); ci_tab<-rbindlist(ci_tabs); cut_tab<-rbindlist(cutstore)
fwrite(hr_tab,file.path(outdir,"supplementary_HR.csv"))
fwrite(ci_tab,file.path(outdir,"supplementary_auc_ci.csv"))
fwrite(cut_tab,file.path(outdir,"supplementary_cutoffs.csv"))
cat("== HR（per 1-SD；cause-specific 与 Fine-Gray）==\n"); print(hr_tab)
cat("\n== bootstrap 免疫 AUC 95%CI ==\n"); print(ci_tab)
cat("\n== NLR 最佳截断 ==\n"); print(cut_tab)

# ---- 代表性 CIF 图：Day7+14d 按 NLR 截断分组 ----
s<-7; w<-14
rs<-cohort[(is.na(vps_day)|vps_day>s)&(is.na(death_day)|death_day>s)&disch_day>s]
cut<-rs$evd_time0+s*86400; imm<-data.table(subject_id=rs$subject_id,hadm_id=rs$hadm_id)
for(n in names(pct_items)) imm<-merge(imm,getlast(pct_items[[n]],n,rs,cut),by="hadm_id",all.x=TRUE)
imm[,NLR:=neut/lymph]; d<-merge(rs,imm,by=c("subject_id","hadm_id"))
d[,event:=fifelse(!is.na(vps_day)&vps_day<=s+w,1L,fifelse(!is.na(death_day)&death_day<=s+w,2L,0L))]
d[,fu:=pmin(fifelse(event==1,vps_day,fifelse(event==2,death_day,s+w))-s,w)]
d<-d[!is.na(NLR)]; ncut<-cut_tab[landmark==7&horizon==14,NLR_cut]
d[,grp:=ifelse(NLR>=ncut,"High NLR","Low NLR")]
ci<-cuminc(d$fu,d$event,group=d$grp)
tt<-seq(0,w,length.out=100)
tp<-timepoints(ci,tt)
raw<-rownames(tp$est)
tok<-strsplit(raw," ")
causecode<-sapply(tok,function(z)z[length(z)])
grpname<-sapply(tok,function(z)paste(z[-length(z)],collapse=" "))
plotdf<-do.call(rbind,lapply(seq_along(raw),function(i)
  data.frame(time=tt,est=tp$est[i,],grpname=grpname[i],
             cause=if(causecode[i]=="1")"Shunt" else "Death")))
p<-ggplot(plotdf[plotdf$cause=="Shunt",],aes(time,est,color=grpname))+
  geom_line(linewidth=.9)+
  scale_color_manual(values=c("#2471a3","#c0392b"))+
  labs(x=paste0("Days after Day 7 landmark (NLR cutoff ",round(ncut,2),")"),
       y="Cumulative incidence of shunt",color="")+
  theme_classic(base_size=12)+theme(legend.position="top")
ggsave(file.path(outdir,"Fig_supp_NLR_CIF.pdf"),p,width=6,height=5.5)
cat("\n[完成] ->",outdir,"\n")
