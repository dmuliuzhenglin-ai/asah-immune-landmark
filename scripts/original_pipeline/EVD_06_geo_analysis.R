# GSE36791 转录组机制分析：DEG + ssGSEA 免疫浸润 + 炎症通路
# 设计：破裂动脉瘤 SAH（外周血）vs 头痛对照；无分流结局，仅作机制佐证
suppressMessages({library(Biobase);library(limma);library(data.table)
  library(ggplot2);library(ggrepel);library(GSVA);library(msigdbr);library(fgsea)})
resdir <- "D:/MIMIC/GEO"; dir.create(resdir,showWarnings=FALSE,recursive=TRUE)
eset <- readRDS(file.path(resdir,"GSE36791_eset.rds"))
gplt <- readRDS(file.path(resdir,"GPL10558_table.rds"))

# ---- 表达矩阵与分组 ----
ex <- exprs(eset)
cat("表达范围:",round(min(ex,na.rm=TRUE),2),round(max(ex,na.rm=TRUE),2),"\n")
if(max(ex,na.rm=TRUE)>35){ ex <- log2(ex); cat("已执行 log2 转换\n") }
grp <- pData(eset)[["group:ch1"]]
grp <- factor(ifelse(grepl("Ruptured",grp),"SAH","Control"),levels=c("Control","SAH"))
cat("分组:\n"); print(table(grp))

# ---- 探针注释到基因 ----
map <- data.frame(ID=gplt$ID,Symbol=gplt$Symbol,stringsAsFactors=FALSE)
map <- map[map$Symbol!="" & !grepl("phage|locus|ILMN_",map$Symbol),,drop=FALSE]
map$Symbol <- sapply(strsplit(map$Symbol," /// "),`[`,1)  # 多Symbol取首个
ex <- ex[rownames(ex) %in% map$ID,,drop=FALSE]
map <- map[match(rownames(ex),map$ID),]
# 同基因多探针：保留平均表达最高者
meanexp <- rowMeans(ex,na.rm=TRUE)
keep <- order(meanexp,decreasing=TRUE)
ex <- ex[keep,,drop=FALSE]; map <- map[keep,,drop=FALSE]
sel <- !duplicated(map$Symbol)
ex <- ex[sel,,drop=FALSE]; rownames(ex) <- map$Symbol[sel]
cat("注释后基因数:",nrow(ex),"\n")
# 去除含缺失的行（ssGSEA/富集要求完整矩阵）
n0 <- nrow(ex); ex <- ex[complete.cases(ex),,drop=FALSE]
cat("去除NA行:",n0-nrow(ex),"; 用于分析基因数:",nrow(ex),"\n")

# ---- limma DEG（SAH vs Control）----
design <- model.matrix(~grp)
fit <- eBayes(lmFit(ex,design))
deg <- topTable(fit,coef=2,number=Inf,adjust="BH")
setDT(deg,keep.rownames="gene")
deg[,dir:=ifelse(adj.P.Val<0.05 & logFC> 0.5,"Up",
          ifelse(adj.P.Val<0.05 & logFC< -0.5,"Down","NS"))]
fwrite(deg,file.path(resdir,"GSE36791_DEG.csv"))
cat("\nDEG 计数 (|logFC|>0.5, FDR<0.05):\n"); print(table(deg$dir))

# ---- 火山图（投稿级 PDF）----
deg[,lab:=ifelse(rank(-abs(logFC))<=20 & dir!="NS",gene,"")]
p <- ggplot(deg,aes(logFC,-log10(adj.P.Val),color=dir))+
  geom_point(size=1.1,alpha=.7,na.rm=TRUE)+
  scale_color_manual(values=c(Up="#c0392b",Down="#2471a3",NS="grey70"))+
  geom_vline(xintercept=c(-.5,.5),lty=2,col="grey40")+
  geom_hline(yintercept=-log10(.05),lty=2,col="grey40")+
  geom_text_repel(aes(label=lab),size=3,max.overlaps=25,show.legend=FALSE,na.rm=TRUE)+
  labs(x=expression(log[2]~FoldChange~(SAH~vs~Control)),
       y=expression(-log[10](FDR)),color="")+theme_classic(base_size=12)+
  theme(legend.position="top",panel.grid=element_blank())
ggsave(file.path(resdir,"Fig_GEO_volcano.pdf"),p,width=6.2,height=6)

# ---- ssGSEA 免疫细胞浸润 ----
lm22 <- list(
  B_cells=c("MS4A1","CD19","CD79A","BANK1"),
  Plasma_cells=c("MZB1","JCHAIN","IGKC","IGHG1"),
  CD8_T_cells=c("CD8A","CD8B","GZMK","CCL5","CD3D"),
  CD4_T_cells=c("CD4","IL7R","CD3E","CCR7","LEF1"),
  NK_cells=c("NKG7","GNLY","KLRD1","KLRF1","NCAM1"),
  Monocytes=c("CD14","LYZ","VCAN","S100A8","S100A9","FCN1"),
  Macrophages_M1=c("CD68","IL1B","TNF","NOS2","CXCL9","CXCL10"),
  Macrophages_M2=c("CD163","MSR1","MRC1","CD68","IL10","TGFB1"),
  Neutrophils=c("FCGR3B","CSF3R","CXCR2","S100A12","CEACAM8","MPO"),
  Mast_cells=c("TPSAB1","TPSB2","CPA3","KIT","MS4A2"),
  Dendritic_cells=c("CLEC9A","XCR1","CD1C","FCER1A","HLA-DRA","ITGAX"))
ss <- gsva(ssgseaParam(as.matrix(ex),lm22),verbose=FALSE)
ssdf <- rbindlist(lapply(rownames(ss),function(r){
  data.table(cell=r,score=ss[r,],group=grp)}))
fwrite(ssdf,file.path(resdir,"GSE36791_ssgsea.csv"))
# 组间检验
imtest <- rbindlist(lapply(rownames(ss),function(r){
  x<-ss[r,grp=="SAH"]; y<-ss[r,grp=="Control"]; tt<-t.test(x,y)
  data.table(cell=r,mean_SAH=mean(x),mean_Control=mean(y),
             diff=mean(x)-mean(y),p=tt$p.value)}))
imtest[,FDR:=p.adjust(p,"BH")]; fwrite(imtest,file.path(resdir,"GSE36791_immune_test.csv"))
cat("\nssGSEA 免疫细胞组间检验:\n"); print(imtest[order(FDR)])
p2 <- ggplot(ssdf,aes(factor(cell),score,fill=group))+
  geom_boxplot(outlier.size=.4,width=.7)+
  scale_fill_manual(values=c(Control="#95a5a6",SAH="#c0392b"))+
  coord_flip()+labs(x="",y="ssGSEA enrichment score",fill="")+
  theme_classic(base_size=11)+theme(axis.text.y=element_text(face="italic"))
ggsave(file.path(resdir,"Fig_GEO_immune_ssgsea.pdf"),p2,width=7,height=6)

# ---- Hallmark 炎症通路（fgsea）----
hm <- msigdbr(species="Homo sapiens",category="H")
hmset <- split(hm$gene_symbol,hm$gs_name)
ranks <- setNames(deg$logFC,deg$gene)
fg <- fgsea(hmset,ranks,minSize=10,maxSize=500)
setDT(fg); fwrite(fg[,.(pathway,ES,NES,pval,padj,size)],
       file.path(resdir,"GSE36791_hallmark_fgsea.csv"))
infl <- fg[grepl("INFLAM|TNF|IL6|INTERFERON|COMPLEMENT|IL2|NFKB",pathway)][order(padj)]
cat("\n炎症相关 Hallmark 通路:\n"); print(infl[,.(pathway,NES,padj)])
p3 <- ggplot(fg[order(NES)][1:min(20,.N)],aes(NES,factor(pathway),fill=padj<0.05))+
  geom_col(width=.7)+scale_fill_manual(values=c("grey70","#c0392b"))+
  labs(x="Normalized enrichment score",y="",fill="FDR<0.05")+
  theme_classic(base_size=10)+theme(axis.text.y=element_text(size=8))
ggsave(file.path(resdir,"Fig_GEO_hallmark.pdf"),p3,width=7.5,height=7)

cat("\n[完成] GEO 产物 ->",resdir,"\n")
