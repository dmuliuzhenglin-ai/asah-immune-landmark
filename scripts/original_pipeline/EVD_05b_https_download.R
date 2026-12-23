# 用 HTTPS 下载 GSE36791（绕过 FTP 超时）
outdir <- "D:/MIMIC/GEO"; dir.create(outdir,showWarnings=FALSE,recursive=TRUE)
options(timeout=1800)
urls <- c(
  sm="https://ftp.ncbi.nlm.nih.gov/geo/series/GSE36nnn/GSE36791/matrix/GSE36791_series_matrix.txt.gz",
  gpl="https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=GPL10558&targ=self&form=text&view=full"
)
dests <- c(sm=file.path(outdir,"GSE36791_series_matrix.txt.gz"),
           gpl=file.path(outdir,"GPL10558.annot.txt"))
for(k in names(urls)){
  if(!file.exists(dests[k])){
    cat("下载",k,"...\n")
    dl<-try(download.file(urls[k],dests[k],method="libcurl",mode="wb",quiet=FALSE),silent=TRUE)
    if(inherits(dl,"try-error")) cat("失败:",attr(dl,"condition")$message,"\n")
  }
  cat(k,"存在:",file.exists(dests[k]),"大小(MB):",
      if(file.exists(dests[k])) round(file.info(dests[k])$size/1e6,2) else NA,"\n")
}
