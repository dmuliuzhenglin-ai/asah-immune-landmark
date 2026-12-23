library(data.table); library(cmprsk); library(ggplot2)
base<-"D:/MIMIC/mimic-iv-3.1/mimic-iv-3.1"; outdir<-"D:/MIMIC/EVD_results"
cohort<-fread(file.path(outdir,"cohort_evd.csv")); cm<-readRDS(file.path(outdir,"code_map.rds"))
safe_posix<-function(x){x<-as.character(x);x[!nzchar(trimws(x))]<-NA;suppressWarnings(as.POSIXct(x))}
pic<-fread(file.path(base,"hosp/procedures_icd.csv.gz"));pic[,chartdate:=as.Date(chartdate)]
evd_icd<-pic[icd_code%in%c(cm$evd9,cm$evd10),.(evd_icd_date=min(chartdate)),by=.(subject_id,hadm_id)]
vps_n<-pic[icd_code%in%c("0234",cm$vps10_narrow),.(vps_n_date=min(chartdate)),by=.(subject_id,hadm_id)]
cohort<-merge(cohort,evd_icd,by=c("subject_id","hadm_id"),all.x=TRUE)
cohort<-merge(cohort,vps_n,by=c("subject_id","hadm_id"),all.x=TRUE)
cohort[,evd_start:=safe_posix(evd_start)]
cohort[,evd_icd_time:={t<-as.POSIXct(rep(NA_real_,.N),origin="1970-01-01");i<-!is.na(evd_icd_date);t[i]<-as.POSIXct(paste(evd_icd_date[i],"12:00:00"));t}]
cohort[,evd_time0:=as.POSIXct(fifelse(!is.na(evd_start),evd_start,evd_icd_time),origin="1970-01-01")]
cohort[,`:=`(deathtime=safe_posix(deathtime),dischtime=safe_posix(dischtime))]
cohort[,`:=`(vps_day=as.numeric(vps_n_date-as.Date(evd_time0)),death_day=as.numeric(difftime(deathtime,evd_time0,units="days")),disch_day=as.numeric(difftime(dischtime,evd_time0,units="days")))]
ile<-fread(file.path(outdir,"immune_labevents.csv"));ile[,charttime:=as.POSIXct(charttime)]
pct_items<-c(neut=51256,lymph=51244,mono=51254)
getlast<-function(it,nm,rs,cut){z<-ile[itemid==it&!is.na(valuenum)];z<-merge(z,data.table(hadm_id=rs$hadm_id,cut=cut),by="hadm_id");z<-z[charttime<=cut][order(charttime),.(v=valuenum[.N]),by=hadm_id];setnames(z,"v",nm);z}
s<-7;w<-14
rs<-cohort[(is.na(vps_day)|vps_day>s)&(is.na(death_day)|death_day>s)&disch_day>s]
cut<-rs$evd_time0+s*86400;imm<-data.table(subject_id=rs$subject_id,hadm_id=rs$hadm_id)
for(n in names(pct_items))imm<-merge(imm,getlast(pct_items[[n]],n,rs,cut),by="hadm_id",all.x=TRUE)
imm[,NLR:=neut/lymph];d<-merge(rs,imm,by=c("subject_id","hadm_id"))
d[,event:=fifelse(!is.na(vps_day)&vps_day<=s+w,1L,fifelse(!is.na(death_day)&death_day<=s+w,2L,0L))]
d[,fu:=pmin(fifelse(event==1,vps_day,fifelse(event==2,death_day,s+w))-s,w)]
d<-d[!is.na(NLR)];ncut<-fread(file.path(outdir,"supplementary_cutoffs.csv"))[landmark==7&horizon==14,NLR_cut]
d[,grp:=ifelse(NLR>=ncut,"High NLR","Low NLR")]
ci<-cuminc(d$fu,d$event,group=d$grp)
tt<-seq(0,w,length.out=100);tp<-timepoints(ci,tt);raw<-rownames(tp$est)
tok<-strsplit(raw," ");causecode<-sapply(tok,function(z)z[length(z)]);grpname<-sapply(tok,function(z)paste(z[-length(z)],collapse=" "))
plotdf<-do.call(rbind,lapply(seq_along(raw),function(i)data.frame(time=tt,est=tp$est[i,],grpname=grpname[i],cause=if(causecode[i]=="1")"Shunt" else "Death")))
p<-ggplot(plotdf[plotdf$cause=="Shunt",],aes(time,est,color=grpname))+geom_line(linewidth=.9)+
  scale_color_manual(values=c("#2471a3","#c0392b"))+
  labs(x=paste0("Days after Day 7 landmark (NLR cutoff ",round(ncut,2),")"),y="Cumulative incidence of shunt",color="")+
  theme_classic(base_size=12)+theme(legend.position="top")
ggsave(file.path(outdir,"Fig_supp_NLR_CIF.pdf"),p,width=6,height=5.5)
cat("saved; 分组事件:\n");print(table(d$grp,d$event))
