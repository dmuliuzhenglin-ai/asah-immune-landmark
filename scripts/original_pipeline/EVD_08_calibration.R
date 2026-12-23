# ============================================================
# EVD 研究 08：landmark 校准（Brier 分数 + 校准曲线）
#  - 风险集/complete case 与 EVD_04 完全一致
#  - 二元结局=窗口内分流（event==1），死亡者按非分流(0)，与 pROC 一致
#  - 预测概率= coxph 在窗口 w 处的 1-生存概率
# 运行：Rscript EVD_08_calibration.R
# ============================================================
library(data.table); library(survival); library(ggplot2)
base <- "D:/MIMIC/mimic-iv-3.1/mimic-iv-3.1"
outdir <- "D:/MIMIC/EVD_results"
cohort <- fread(file.path(outdir,"cohort_evd.csv"))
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

# coxph 窗口事件概率（1-S(w)）
pred_prob <- function(fit,d,w){
  sf <- survfit(fit,newdata=d)
  s <- summary(sf,times=w,extend=TRUE)$surv
  1-as.numeric(s)
}

landmarks<-c(3,7,10); horizons<-c(7,14)
brier<-list(); calpts<-list()
for(s in landmarks){
  rs<-cohort[(is.na(vps_day)|vps_day>s)&(is.na(death_day)|death_day>s)&disch_day>s]
  cut<-rs$evd_time0+s*86400
  imm<-data.table(subject_id=rs$subject_id,hadm_id=rs$hadm_id)
  for(n in names(pct_items)) imm<-merge(imm,getlast(pct_items[[n]],n,rs,cut),by="hadm_id",all.x=TRUE)
  imm[,`:=`(NLR=neut/lymph,MLR=mono/lymph)]
  d<-merge(rs,imm,by=c("subject_id","hadm_id"))
  for(w in horizons){
    dd<-copy(d)
    dd[,event:=as.integer(!is.na(vps_day)&vps_day<=s+w)]   # 二元：窗口内分流
    dd[,fu:=pmin(fifelse(event==1,vps_day,fifelse(!is.na(death_day)&death_day<=s+w,death_day,s+w))-s,w)]
    cc<-dd[complete.cases(dd[,.(NLR,MLR)])]
    fb<-coxph(Surv(fu,event)~anchor_age+has_treat,data=cc,ties="efron")
    fi<-coxph(Surv(fu,event)~anchor_age+has_treat+NLR+MLR,data=cc,ties="efron")
    pb<-pred_prob(fb,cc,w); pi<-pred_prob(fi,cc,w); y<-cc$event
    # 无信息参考（事件边际率）
    nullp<-mean(y)
    brier[[paste0(s,"_",w)]]<-data.table(landmark=s,horizon=w,n=nrow(cc),
        Brier_null=mean((nullp-y)^2),Brier_base=mean((pb-y)^2),
        Brier_immune=mean((pi-y)^2),
        Brier_skill_base=1-mean((pb-y)^2)/mean((nullp-y)^2),
        Brier_skill_immune=1-mean((pi-y)^2)/mean((nullp-y)^2))
    # 校准点：按预测概率五分位分组（免疫模型）
    g<-cut(pi,breaks=quantile(pi,probs=seq(0,1,len=6),na.rm=TRUE),
           include.lowest=TRUE,labels=FALSE)
    calpts[[paste0(s,"_",w)]]<-rbind(
      data.table(landmark=s,horizon=w,model="Base",pred=pb,obs=y),
      data.table(landmark=s,horizon=w,model="Immune",pred=pi,obs=y))
  }
}
brier_tab<-rbindlist(brier); cal<-rbindlist(calpts)
fwrite(brier_tab,file.path(outdir,"calibration_brier.csv"))
fwrite(cal,file.path(outdir,"calibration_points.csv"))
cat("== Brier 分数（越低越好；skill>0 优于无信息）==\n"); print(brier_tab)

# ---- 校准曲线（6 面板分面，PDF 矢量）----
cal[,key:=paste0("Day ",landmark," + ",horizon,"d")]
# 分组均值点
grp<-cal[,.(mp=mean(pred),mo=mean(obs),.N),by=.(key,model,
        g=cut(pred,quantile(pred,probs=seq(0,1,len=6),na.rm=TRUE),include.lowest=TRUE))]
p<-ggplot(cal,aes(pred,obs,color=model,fill=model))+
  geom_abline(intercept=0,slope=1,lty=2,col="grey40")+
  geom_smooth(method="loess",se=TRUE,linewidth=.8,alpha=.12,na.rm=TRUE)+
  geom_point(data=grp,aes(mp,mo),size=1.4,na.rm=TRUE)+
  scale_color_manual(values=c(Base="#2471a3",Immune="#c0392b"))+
  scale_fill_manual(values=c(Base="#2471a3",Immune="#c0392b"))+
  facet_wrap(~key,ncol=3)+
  coord_cartesian(xlim=c(0,1),ylim=c(0,1))+
  labs(x="Predicted probability of shunt within window",
       y="Observed proportion",color="",fill="")+
  theme_classic(base_size=11)+
  theme(panel.grid=element_blank(),strip.text=element_text(size=10),
        legend.position="top")
ggsave(file.path(outdir,"Fig_calibration.pdf"),p,width=10,height=6.8)
cat("\n[完成] ->",outdir,"\n")
