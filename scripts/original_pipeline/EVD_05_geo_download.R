# GSE36791 本地解析（绕过 GEOquery 下载，使用已缓存 series matrix）
library(GEOquery); library(Biobase)
outdir <- "D:/MIMIC/GEO"
f <- file.path(outdir,"GSE36791_series_matrix.txt.gz")
cat("本地文件存在:",file.exists(f)," 大小(MB):",round(file.info(f)$size/1e6,2),"\n")
eset <- getGEO(filename=f, getGPL=FALSE)
cat("dim:",dim(eset),"\n")
cat("\n== pData 列名 ==\n"); print(names(pData(eset)))
cat("\n== 分组相关字段 ==\n")
for(c in c("title","source_name_ch1","characteristics_ch1","description")){
  if(c %in% names(pData(eset))){cat("\n---",c,"---\n"); print(head(pData(eset)[[c]],12))}
}
cat("\n== fData 列名 ==\n"); print(names(fData(eset)))
cat("\n== fData 前几行 ==\n"); print(head(fData(eset)))
saveRDS(eset,file.path(outdir,"GSE36791_eset.rds"))
cat("\n[保存] ->",file.path(outdir,"GSE36791_eset.rds"),"\n")
