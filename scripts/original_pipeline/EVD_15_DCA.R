# ============================================================
# EVD 研究 15：决策曲线分析（DCA）
#  - 口径与 EVD_04/13 一致：窄口径 VPS、landmark 完整病例、竞争风险
#  - Cox 模型 -> 窗口末分流预测概率 -> 标准净获益（Vickers）
#  - 比较 base vs immune，含 treat-all / treat-none 参考线
# 运行：Rscript EVD_15_DCA.R
# ============================================================
suppressMessages({
  library(data.table); library(survival); library(ggplot2)
})
base <- "D:/MIMIC/mimic-iv-3.1/mimic-iv-3.1"; outdir <- "D:/MIMIC/EVD_results"
cohort <- fread(file.path(outdir,"cohort_evd.csv"))
cohort <- unique(cohort, by="hadm_id")   # 与 EVD_13 一致去重
cm <- readRDS(file.path(outdir,"code_map.rds"))
safe_posix <- function(x){x<-as.character(x);x[!nzchar(trimws(x))]<-NA;suppressWarnings(as.POSIXct(x))}
pic <- fread(file.path(base,"hosp/procedures_icd.csv.gz")); pic[,chartdate:=as.Date(chartdate)]
evd_icd <- pic[icd_code %in% c(cm$evd9,cm$evd10),.(evd_icd_date=min(chartdate)),by=.(subject_id,hadm_id)]
vps_n   <- pic[icd_code %in% c("0234",cm$vps10_narrow),.(vps_n_date=min(chartdate)),by=.(subject_id,hadm_id)]
cohort <- merge(cohort,evd_icd,by=c("subject_id","hadm_id"),all.x=TRUE)
cohort <- merge(cohort,vps_n,by=c("subject_id","hadm_id"),all.x=TRUE)
cohort[,evd_start:=safe_posix(evd_start)]
cohort[,evd_icd_time:={t<-as.POSIXct(rep(NA_real_,.N),origin="1970-01-01");i<-!is.na(evd_icd_date);t[i]<-as.POSIXct(paste(evd_icd_date[i],"12:00:00"));t}]
cohort[,evd_time0:=as.POSIXct(fifelse(!is.na(evd_start),evd_start,evd_icd_time),origin="1970-01-01")]
cohort[,`:=`(deathtime=safe_posix(deathtime))]
cohort[,`:=`(vps_day=as.numeric(vps_n_date-as.Date(evd_time0)),
             death_day=as.numeric(difftime(deathtime,evd_time0,units="days")),
             disch_day=as.numeric(difftime(safe_posix(dischtime),evd_time0,units="days")))]
ile <- fread(file.path(outdir,"immune_labevents.csv")); ile[,charttime:=as.POSIXct(charttime)]
pct_items <- c(neut=51256,lymph=51244,mono=51254)
getlast <- function(it,nm,rs,cut){
  z<-ile[itemid==it&!is.na(valuenum)]; z<-merge(z,data.table(hadm_id=rs$hadm_id,cut=cut),by="hadm_id")
  z<-z[charttime<=cut][order(charttime),.(v=valuenum[.N]),by=hadm_id]; setnames(z,"v",nm);z}
build_dd <- function(s,w){
  rs<-cohort[(is.na(vps_day)|vps_day>s)&(is.na(death_day)|death_day>s)&disch_day>s]
  cut<-rs$evd_time0+s*86400; imm<-data.table(subject_id=rs$subject_id,hadm_id=rs$hadm_id)
  for(n in names(pct_items)) imm<-merge(imm,getlast(pct_items[[n]],n,rs,cut),by="hadm_id",all.x=TRUE)
  imm[,`:=`(NLR=neut/lymph,MLR=mono/lymph)]; d<-merge(rs,imm,by=c("subject_id","hadm_id"))
  d[,event:=fifelse(!is.na(vps_day)&vps_day<=s+w,1L,fifelse(!is.na(death_day)&death_day<=s+w,2L,0L))]
  d[,fu:=pmin(fifelse(event==1,vps_day,fifelse(event==2,death_day,s+w))-s,w)]; d}
# 窗口末事件预测概率（Cox baseline hazard 在 w 处）
pred_prob <- function(fit,d,w){
  sf <- summary(survfit(fit,newdata=d),times=w,extend=TRUE)
  1 - sf$surv
}
# 标准 DCA
dca_one <- function(y,p,pts){
  n<-length(y); prev<-mean(y)
  rbindlist(lapply(pts,function(pt){
    pos<-p>=pt; TP<-sum(pos&y==1); FP<-sum(pos&y==0)
    data.table(threshold=pt,
      NB_model=TP/n - FP/n*(pt/(1-pt)),
      NB_all=prev-(1-prev)*(pt/(1-pt)),
      NB_none=0)
  }))
}
landmarks<-c(3,7,10); horizons<-c(7,14); pts<-seq(0.01,0.60,0.01)
all_dca<-list()
for(s in landmarks){ for(w in horizons){
  dd<-build_dd(s,w); cc<-dd[complete.cases(dd[,.(NLR,MLR)])]
  fb<-coxph(Surv(fu,event==1)~anchor_age+has_treat,data=cc,ties="efron")
  fi<-coxph(Surv(fu,event==1)~anchor_age+has_treat+NLR+MLR,data=cc,ties="efron")
  y<-as.integer(cc$event==1)
  db<-dca_one(y,pred_prob(fb,cc,w),pts); di<-dca_one(y,pred_prob(fi,cc,w),pts)
  z<-merge(db,di,by=c("threshold","NB_all","NB_none"))
  z[,`:=`(landmark=s,horizon=w,n=nrow(cc),prevalence=mean(y))]
  all_dca[[paste0(s,"_",w)]]<-z
  cat(sprintf("L%dH%d n=%d prevalence=%.3f\n",s,w,nrow(cc),mean(y)))
}}
dca<-rbindlist(all_dca)
dl<-melt(dca,id.vars=c("landmark","horizon","threshold","n","prevalence"),
         measure.vars=c("NB_none","NB_all","NB_model.x","NB_model.y"),
         variable.name="series",value.name="net_benefit")
# 重命名（x=base, y=immune）
dl[,series:=factor(series,levels=c("NB_none","NB_all","NB_model.x","NB_model.y"),
                   labels=c("Treat none","Treat all","Base model","Immune model"))]
dl[,panel:=paste0("Day ",landmark," landmark + ",horizon,"-d (n=",n,")")]
fwrite(dca,file.path(outdir,"DCA_data.csv"))
p<-ggplot(dl,aes(threshold,net_benefit,color=series,linetype=series))+
  geom_line(linewidth=0.7)+
  facet_wrap(~panel,scales="free_y",ncol=2)+
  labs(x="Threshold probability",y="Net benefit",color=NULL,linetype=NULL)+
  coord_cartesian(ylim=c(-0.05,NA))+
  scale_color_manual(values=c("gray50","gray50","#1f77b4","#d62728"))+
  scale_linetype_manual(values=c("dashed","dotted","solid","solid"))+
  theme_bw(base_size=11)+
  theme(legend.position="bottom",panel.grid.minor=element_blank())
ggsave(file.path(outdir,"Fig_DCA.pdf"),p,width=9,height=10,device=cairo_pdf)
cat("\n[完成] -> DCA_data.csv, Fig_DCA.pdf\n")
