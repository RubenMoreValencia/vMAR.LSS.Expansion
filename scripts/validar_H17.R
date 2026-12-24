run <- Sys.getenv("LSS_H17_RUN")
stopifnot(nzchar(run),file.exists(file.path(run,"C_PASS.txt")))
exe <- file.path(run,"build-h17","lss_h17_eval")
data <- file.path(run,"vMAR.LSS.Expansion","data","relaciones_h17.tsv")
stopifnot(file.exists(exe),file.exists(data))
d <- read.delim(data,stringsAsFactors=FALSE,check.names=FALSE)
stopifnot(!anyDuplicated(d$id),all(tapply(d$split,d$doc,function(x) length(unique(x)))==1L))
run_eval <- function(path,seed,expect_ok=TRUE) {
  out <- tempfile(); err <- tempfile()
  on.exit(unlink(c(out,err)))
  status <- system2(exe,c(shQuote(path),as.character(seed)),stdout=out,stderr=err)
  if(!expect_ok) {stopifnot(status!=0L);return(invisible(NULL))}
  if(status!=0L) stop(paste(readLines(err,warn=FALSE),collapse="\n"))
  read.delim(out,stringsAsFactors=FALSE,check.names=FALSE)
}
validate <- function(p) {
  expected <- d[d$split!="train",]
  stopifnot(nrow(p)==3L*nrow(expected),!anyDuplicated(paste(p$id,p$method)),
    all(p$method %in% 0:2),all(is.finite(p$score)),all(p$score>=0 & p$score<=1))
  i <- match(p$id,expected$id)
  stopifnot(!anyNA(i),all(p$doc==expected$doc[i]),all(p$split==expected$split[i]),
    all(p$label==expected$label[i]),all(p$start==expected$start[i]),all(p$end==expected$end[i]))
  q <- expected[i,]
  score <- .30*q$f0+.30*q$f1+.20*q$f2+.20*q$f3
  stopifnot(all(abs(p$score[p$method==0]-score[p$method==0])<1e-12))
  reason <- ifelse(q$evidence==0,"sin_evidencia",
    ifelse(q$scope==0,"alcance_insuficiente",ifelse(q$conflict==1,"conflicto",
      ifelse(p$score>=.65,"pertinente",ifelse(p$score<=.35,"no_pertinente","zona_indeterminada")))))
  decision <- ifelse(reason=="pertinente",1L,ifelse(reason=="no_pertinente",2L,0L))
  stopifnot(all(p$reason==reason),all(p$decision==decision))
  invisible(TRUE)
}
metrics <- function(p,seed) {
  groups <- split(p[p$split=="test",],p$method[p$split=="test"])
  do.call(rbind,lapply(groups,function(g){
    tp <- sum(g$decision==1 & g$label==1); fp <- sum(g$decision==1 & g$label==0)
    fn <- sum(g$decision==2 & g$label==1); tn <- sum(g$decision==2 & g$label==0)
    ab <- sum(g$decision==0); div <- function(a,b) if(b) a/b else NA_real_
    data.frame(seed=seed,method=g$method[1],n=nrow(g),tp=tp,fp=fp,fn=fn,tn=tn,
      abstenciones=ab,cobertura=div(tp+fp+fn+tn,nrow(g)),precision=div(tp,tp+fp),
      recall_selectivo=div(tp,tp+fn),f1_selectivo=div(2*tp,2*tp+fp+fn))
  }))
}
all_metrics <- list()
for(seed in 42:44) {
  p <- run_eval(data,seed);validate(p)
  stopifnot(identical(p,run_eval(data,seed)))
  all_metrics[[as.character(seed)]] <- metrics(p,seed)
  cat("H17 semilla",seed,"contratos y repetibilidad PASS\n")
}
bad <- d;bad$doc[which(bad$split=="test")[1]] <- bad$doc[which(bad$split=="train")[1]]
tmp <- tempfile(fileext=".tsv")
write.table(bad,tmp,sep="\t",quote=FALSE,row.names=FALSE)
tryCatch(run_eval(tmp,42,FALSE),finally=unlink(tmp))
cat("H17 fuga entre documentos rechazada PASS\n")
m <- do.call(rbind,all_metrics)
write.csv(m,file.path(run,"H17_METRICAS_TEST.csv"),row.names=FALSE)
print(m)
writeLines(c("H17_R_PASS",paste("R",getRversion()),R.version$platform),file.path(run,"H17_R_PASS.txt"))
cat("LSS-H17 R PASS\n")
