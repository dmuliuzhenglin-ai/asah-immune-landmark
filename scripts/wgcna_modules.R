# ============================================================
# WGCNA 共表达模块（GSE36791，61 样本）
#  - 复用 EVD_06 注释后的基因级 log2 表达矩阵
#  - top 5000 变动基因，signed 网络
#  - 模块 eigengene 与 SAH 表型关联；hub 基因
# 运行：Rscript wgcna_modules.R
# ============================================================
suppressMessages({library(Biobase); library(data.table); library(WGCNA); library(ggplot2)})
allowWGCNAThreads()
resdir <- "D:/MIMIC/GEO"; outdir <- "D:/MIMIC/IJMS_revision_20261223/wgcna"
dir.create(outdir, showWarnings=FALSE, recursive=TRUE)

# ---- 重建注释后的基因级表达矩阵（与 EVD_06 一致）----
eset <- readRDS(file.path(resdir,"GSE36791_eset.rds"))
gplt <- readRDS(file.path(resdir,"GPL10558_table.rds"))
ex <- exprs(eset)
if(max(ex,na.rm=TRUE)>35) ex <- log2(ex)
grp <- pData(eset)[["group:ch1"]]
grp <- factor(ifelse(grepl("Ruptured",grp),"SAH","Control"),levels=c("Control","SAH"))
map <- data.frame(ID=gplt$ID, Symbol=gplt$Symbol, stringsAsFactors=FALSE)
map <- map[map$Symbol!="" & !grepl("phage|locus|ILMN_",map$Symbol),,drop=FALSE]
map$Symbol <- sapply(strsplit(map$Symbol," /// "),`[`,1)
ex <- ex[rownames(ex) %in% map$ID,,drop=FALSE]; map <- map[match(rownames(ex),map$ID),]
meanexp <- rowMeans(ex,na.rm=TRUE); keep <- order(meanexp,decreasing=TRUE)
ex <- ex[keep,,drop=FALSE]; map <- map[keep,,drop=FALSE]
sel <- !duplicated(map$Symbol); ex <- ex[sel,,drop=FALSE]; rownames(ex)<-map$Symbol[sel]
ex <- ex[complete.cases(ex),,drop=FALSE]
cat("基因级矩阵:",nrow(ex),"基因 x",ncol(ex),"样本\n")

# ---- top 5000 变动基因 ----
v <- apply(ex,1,var); ex <- ex[order(v,decreasing=TRUE),,drop=FALSE]
ex <- ex[seq_len(min(5000,nrow(ex))),,drop=FALSE]
dat <- t(ex)  # 样本 x 基因
cat("WGCNA 输入:",nrow(dat),"样本 x",ncol(dat),"基因\n")

# ---- 软阈值选择 ----
powers <- c(1:10, seq(12,20,by=2))
sft <- pickSoftThreshold(dat, powerVector=powers, networkType="signed", verbose=0)
softPower <- sft$powerEstimate
if(is.na(softPower)) softPower <- 12
cat("选定 soft power:",softPower,"\n")

# ---- 一步网络/模块构建 ----
net <- blockwiseModules(dat, power=softPower, networkType="signed", TOMType="signed",
  minModuleSize=30, reassignThreshold=0, mergeCutHeight=0.25,
  numericLabels=TRUE, saveTOMs=FALSE, maxBlockSize=6000, verbose=0)
moduleColors <- labels2colors(net$colors)
MEs0 <- moduleEigengenes(dat, moduleColors)$eigengenes
MEs <- orderMEs(MEs0)
cat("模块数(含grey):",length(unique(moduleColors)),"\n"); print(table(moduleColors))

# ---- 模块与 SAH 表型关联 ----
trait <- data.frame(SAH=ifelse(grp=="SAH",1,0))
moduleTraitCor <- cor(MEs, trait, use="p"); moduleTraitP <- corPvalueStudent(moduleTraitCor, nrow(dat))
mt <- data.table(module=rownames(moduleTraitCor), cor_SAH=moduleTraitCor[,1], p=moduleTraitP[,1])
mt[,`:=`(p_BH=p.adjust(p,"BH"), n_genes=as.integer(table(moduleColors)[sub("ME","",module)]))]
mt <- mt[order(p)]
fwrite(mt,file.path(outdir,"wgcna_module_trait.csv"))
print(mt)

# ---- 模块-表型热图（ggplot，避免标签长度问题）----
mtdf <- data.table(module=rownames(moduleTraitCor),
                   cor=moduleTraitCor[,1], p=moduleTraitP[,1])
mtdf[,lab:=paste0(round(cor,2),"\n(p=",signif(p,2),")")]
mtdf[,module:=factor(module, levels=rev(rownames(moduleTraitCor)))]
ph <- ggplot(mtdf, aes(x="SAH", y=module, fill=cor)) +
  geom_tile(color="white") +
  geom_text(aes(label=lab), size=3) +
  scale_fill_gradient2(low="#3b4cc0", mid="white", high="#b40426", limits=c(-1,1)) +
  labs(x="", y="", fill="r") +
  theme_classic(base_size=11) + theme(axis.line=element_blank())
ggsave(file.path(outdir,"WGCNA_module_trait_heatmap.pdf"), ph, width=4.5, height=7)

# ---- 最相关模块 hub 基因（kME 与 gene significance）----
GS <- as.numeric(cor(dat, trait$SAH, use="p"))
names(GS) <- colnames(dat)
KME <- signedKME(dat, MEs, outputColumnName="kME")
print(colnames(KME))  # 诊断：确认 kME 列命名
best <- mt[module!="MEgrey"][1]$module
bestColor <- sub("ME","",best)
kme_col <- paste0("kME", bestColor)  # signedKME 输出列名为 kME<color>，无下划线
stopifnot(kme_col %in% colnames(KME))
kme_vec <- KME[[kme_col]]            # 基础 R 提取，避免 data.table NSE
names(kme_vec) <- colnames(dat)
inMod <- which(moduleColors==bestColor)
hub <- data.table(gene=colnames(dat)[inMod], module=bestColor,
                  geneSignificance=GS[inMod], kME=kme_vec[inMod])
hub <- hub[order(-abs(kME))]
fwrite(hub,file.path(outdir,"wgcna_hub_genes.csv"))
cat("\nTop hub 基因 (",bestColor,"模块, n=",nrow(hub),"):\n",sep="")
print(head(hub,15))

# ---- 软阈值诊断图 ----
sfttab <- data.frame(power=sft$fitIndices$Power,
  SFT_R2=-sign(sft$fitIndices$slope)*sft$fitIndices$SFT.R.sq,
  meanK=sft$fitIndices$mean.k.)
p <- ggplot(sfttab,aes(power,SFT_R2))+geom_point()+geom_line()+
  geom_hline(yintercept=0.8,lty=2,col="red")+
  labs(x="Soft threshold (power)",y="Scale-free topology R^2")+theme_classic()
ggsave(file.path(outdir,"WGCNA_soft_threshold.pdf"),p,width=5,height=4)
cat("\n[完成] ->",outdir,"\n")
