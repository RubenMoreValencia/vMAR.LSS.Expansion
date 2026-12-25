validar_h24 <- function(
  base = path.expand("~/Desktop/vMAR_LSS_Proyecto"),
  proto = file.path(base,"Expedientes_LSS/H24/Proto_0.3.5_pijdVoVe"),
  mlp = file.path(base,"Expedientes_LSS/H24/MLP_4Z6mGQ8q"),
  ml = file.path(base,"Expedientes_LSS/H24/ML_jFbNOrde")
) {
  repo <- file.path(base,"vMAR.LSS.Expansion")

  stopifnot(
    file.exists(file.path(proto,"include/vmar_prototypes/prototypes.h")),
    file.exists(file.path(mlp,"include/vmar_mlp/mlp.h")),
    file.exists(file.path(ml,"include/vmar_ml/evaluation.h"))
  )

  root <- file.path(base,"Expedientes_LSS","H24")
  dir.create(root,recursive=TRUE,showWarnings=FALSE)
  out <- tempfile("R6_R_",tmpdir=root)
  dir.create(out)

  build <- tempfile("vmar-h24-r6-")
  dir.create(build)
  on.exit(unlink(build,recursive=TRUE),add=TRUE)

  ejecutar <- function(cmd,args) {
    rc <- system2(cmd,args)
    if(rc!=0L) stop("Fallo: ",cmd," codigo ",rc)
  }

  cat("\n=== H24-R6 | COMPILACION ===\n")

  ejecutar("cmake",c(
    "-S",shQuote(repo),"-B",shQuote(build),
    "-DCMAKE_BUILD_TYPE=Release",
    "-DBUILD_TESTING=ON",
    "-DLSS_H24_PROTO=ON",
    "-DLSS_H24_MLP=ON",
    "-DLSS_H24_COMBINAR=ON",
    "-DLSS_H24_ML=ON",
    "-DLSS_H24_BANCO=ON",
    shQuote(paste0("-DVMAR_ML_PREFIX=",ml)),
    shQuote(paste0("-DCMAKE_PREFIX_PATH=",proto,";",mlp))
  ))

  ejecutar("cmake",c("--build",shQuote(build),"--parallel"))
  ejecutar("ctest",c("--test-dir",shQuote(build),"--output-on-failure"))

  cli <- file.path(build,"lss_h24_banco")
  stopifnot(file.exists(cli))

  # Banco sintetico. Los perfiles se definen manualmente.
  # Las caracteristicas no proceden de un corpus real.
  perfiles <- rbind(
    c(.9,.8,.2,.2,.1,.2,.1,.1,.8,.9),
    c(.2,.9,.3,.4,.2,.2,.1,.3,.7,.8),
    c(.3,.3,.9,.3,.8,.2,.2,.1,.4,.9),
    c(.2,.3,.3,.9,.8,.3,.2,.2,.8,.7),
    c(.1,.2,.3,.3,.8,.7,.2,.3,.9,.9),
    c(.4,.5,.2,.8,.2,.8,.1,.2,.5,.8),
    c(.7,.3,.5,.7,.6,.4,.3,.5,.8,.8)
  )

  claves <- c("define","explica","compara","causa",
              "evidencia","procedimiento","evalua")
  etiquetas <- c("definicion","explicacion","comparacion",
                 "causa","evidencia","procedimiento","evaluacion")

  set.seed(20261225)
  registros <- list()
  idx <- 0L

  for(cl in 0:7) {
    for(i in seq_len(15)) {
      idx <- idx+1L
      split <- if(i<=8) 0L else if(i<=11) 1L else 2L
      id <- sprintf("s%03d",idx)

      if(cl<7) {
        f <- pmin(1,pmax(0,
          perfiles[cl+1,]+rnorm(10,0,.075)))

        # Algunas consultas omiten la palabra clave.
        texto <- if(i%%4==0) {
          paste("consulta sobre el tema",id)
        } else {
          paste(claves[cl+1],"el concepto",id)
        }
      } else {
        f <- runif(10)
        texto <- paste("consulta sin categoria",id)
      }

      # Regla C0 de referencia para este banco sintetico.
      tokens <- strsplit(texto," ",fixed=TRUE)[[1]]
      hits <- which(claves %in% tokens)
      regla <- if(length(hits)==1L) hits-1L else 7L
      score <- if(regla==7L) 0 else 1

      fila <- data.frame(
        id=id,document=paste0("d",id),
        group=paste0("g",id),
        split=split,origin=0L,label=cl,present=1023L,
        stringsAsFactors=FALSE
      )

      for(j in seq_len(10)) fila[[paste0("x",j)]] <- f[j]
      fila$rule <- regla
      fila$score <- score
      registros[[idx]] <- fila
    }
  }

  datos <- do.call(rbind,registros)
  entrada <- file.path(out,"banco_sintetico.tsv")

  write.table(datos,entrada,sep="\t",quote=FALSE,
              row.names=FALSE,col.names=FALSE,dec=".")

  # Calculo independiente de metricas en R.
  metricas_r <- function(y,p) {
    cm <- table(factor(y,levels=0:7),
                factor(p,levels=0:7))
    tp <- diag(cm)
    soporte <- rowSums(cm)
    predichos <- colSums(cm)

    precision <- ifelse(predichos>0,tp/predichos,0)
    recall <- ifelse(soporte>0,tp/soporte,0)
    f1 <- ifelse(precision+recall>0,
                 2*precision*recall/(precision+recall),0)

    list(
      cm=cm,f1=as.numeric(f1),
      macro=mean(f1[1:7]),
      coverage=mean(p!=7),
      unknown_recall=recall[8],
      loss=mean(y!=p)
    )
  }

  seeds <- c(42L,43L,44L)
  resumen <- list()
  contador <- 0L

  for(seed in seeds) {
    cat("\n=== SEMILLA",seed,"===\n")

    pf <- file.path(out,paste0("pred_",seed,".tsv"))
    mf <- file.path(out,paste0("metricas_C_",seed,".tsv"))

    ejecutar(cli,c(shQuote(entrada),shQuote(pf),
                   shQuote(mf),as.character(seed)))

    pred <- read.delim(pf,stringsAsFactors=FALSE)
    mc <- read.delim(mf,check.names=FALSE)

    stopifnot(nrow(mc)==12L)

    for(split in 1:2) {
      for(config in 0:5) {
        z <- pred[pred$split==split &
                  pred$config==config,,drop=FALSE]
        cval <- mc[mc$split==split &
                   mc$config==config,,drop=FALSE]

        esperado <- datos[datos$split==split,,drop=FALSE]

        stopifnot(
          nrow(cval)==1L,
          nrow(z)==nrow(esperado),
          !anyDuplicated(z$id),
          setequal(z$id,esperado$id)
        )

        ref <- esperado$label[match(z$id,esperado$id)]
        stopifnot(all(z$truth==ref))

        m <- metricas_r(ref,z$pred)

        cm_c <- as.numeric(unlist(
          cval[paste0("cm",0:63)],use.names=FALSE
        ))
        f1_c <- as.numeric(unlist(
          cval[paste0("f",0:7)],use.names=FALSE
        ))

        ok <- all(cm_c==as.vector(t(m$cm))) &&
          max(abs(f1_c-m$f1))<1e-10 &&
          abs(cval$macro_f1-m$macro)<1e-10 &&
          abs(cval$coverage-m$coverage)<1e-10 &&
          abs(cval$unknown_recall-m$unknown_recall)<1e-10

        contador <- contador+1L
        resumen[[contador]] <- data.frame(
          seed=seed,split=if(split==1) "validacion" else "prueba",
          config=paste0("C",config),
          macro_f1=m$macro,coverage=m$coverage,
          unknown_recall=as.numeric(m$unknown_recall),
          loss=m$loss,paridad=ok
        )
      }
    }
  }

  resultados <- do.call(rbind,resumen)

  write.csv(resultados,file.path(out,"resumen_H24_R6.csv"),
            row.names=FALSE)

  print(resultados[resultados$split=="prueba",],
        row.names=FALSE)

  cat("\nLSS-H24-R6",
      if(all(resultados$paridad)) "PASS" else "FAIL",
      "| contrastes",nrow(resultados),
      "| aprobados",sum(resultados$paridad),"\n")
  cat("Resultados",out,"\n")

  if(!all(resultados$paridad))
    stop("Existen diferencias C-R.")

  invisible(resultados)
}

resultado_h24 <- validar_h24()
